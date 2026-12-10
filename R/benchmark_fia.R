fia_states <- c("VT", "WV", "CO")
fia_types <- c("TmE", "TmD", "TrE", "TrD")
fia_boundary_zip <- "cb_2023_us_state_500k.zip"
fia_reference_zip <- "FIADB_REFERENCE.zip"
fia_inventory_tables <- c("PLOT", "PLOTGEOM", "COND", "TREE", "POP_EVAL", "POP_EVAL_TYP", "POP_EVAL_GRP",
                          "POP_ESTN_UNIT", "POP_PLOT_STRATUM_ASSGN", "POP_STRATUM")

read_fia_zip <- function(path, members, out_dir) {
  if (!file.exists(path)) stop("Missing ", path, ". Run Rscript data-raw/proc_FIA.R.")
  entries <- utils::unzip(path, list = TRUE)$Name
  files <- entries[match(members, basename(entries))]
  if (anyNA(files)) stop(path, " is missing: ", paste(members[is.na(files)], collapse = ", "))
  utils::unzip(path, files = files, exdir = out_dir, junkpaths = TRUE)
  file.path(out_dir, members)
}

fia_cell_areas <- function(data_dir, states) {
  path <- file.path(data_dir, fia_boundary_zip)
  if (!file.exists(path)) stop("Missing ", path, ". Run Rscript data-raw/proc_FIA.R.")
  states_sf <- sf::st_read(paste0("/vsizip/", normalizePath(path), "/",
                                sub("\\.zip$", ".shp", fia_boundary_zip)), quiet = TRUE) |>
    dplyr::filter(STUSPS %in% states) |>
    dplyr::transmute(state = STUSPS) |>
    sf::st_transform(4326)
  stopifnot(setequal(states_sf$state, states))
  bounds <- sf::st_bbox(states_sf)
  lon <- seq(floor(bounds[["xmin"]] * 2) / 2 + 0.25, bounds[["xmax"]] + 0.25, by = 0.5)
  lat <- seq(floor(bounds[["ymin"]] * 2) / 2 + 0.25, bounds[["ymax"]] + 0.25, by = 0.5)
  grid <- tidyr::expand_grid(lon = lon, lat = lat) |>
    dplyr::mutate(sitename = sprintf("grid_LON_%+08.3f_LAT_%+08.3f", lon, lat))
  geometry <- lapply(seq_len(nrow(grid)), function(i) {
    x <- grid$lon[i] + c(-0.25, 0.25, 0.25, -0.25, -0.25)
    y <- grid$lat[i] + c(-0.25, -0.25, 0.25, 0.25, -0.25)
    sf::st_polygon(list(cbind(x, y)))
  })
  grid <- sf::st_sf(grid, geometry = sf::st_sfc(geometry, crs = 4326)) |> sf::st_transform(5070)
  states_sf <- sf::st_make_valid(sf::st_transform(states_sf, 5070))
  states_sf$state_area_m2 <- as.numeric(sf::st_area(states_sf))
  overlap <- suppressWarnings(sf::st_intersection(grid, states_sf))
  overlap$area_m2 <- as.numeric(sf::st_area(overlap))
  dplyr::filter(sf::st_drop_geometry(overlap), area_m2 > 0)
}

fia_species_pfts <- function(ref) {
  # Pilot crosswalk for temperate US inventories. Retain unsupported leaf habits explicitly.
  evergreen_oaks <- c("agrifolia", "chrysolepis", "dumosa", "emoryi", "hypoleucoides", "ilex",
                      "oblongifolia", "rugosa", "turbinella", "virginiana", "wislizeni")
  ref |>
    dplyr::transmute(SPCD, genus = tolower(GENUS), species = tolower(SPECIES),
                     major_group = MAJOR_SPGRPCD,
                     pft = dplyr::case_when(
                       is.na(genus) | trimws(genus) == "" ~ "unmapped",
                       genus %in% c("larix", "taxodium", "metasequoia", "pseudolarix", "ginkgo",
                                    "ilex", "rhododendron", "kalmia", "mahonia", "arbutus", "chrysolepis",
                                    "lithocarpus", "notholithocarpus", "umbellularia",
                                    "eucalyptus", "persea", "olea") ~ "unmapped",
                       genus == "quercus" & (is.na(species) |
                                             species %in% c(evergreen_oaks, "spp.", "undulata")) ~ "unmapped",
                       genus == "cercocarpus" & species == "ledifolius" ~ "unmapped",
                       genus == "magnolia" & species %in% c("grandiflora", "virginiana") ~ "unmapped",
                       major_group %in% c(1, 2) ~ "TmE",
                       major_group %in% c(3, 4) ~ "TmD",
                       TRUE ~ "unmapped"
                     ))
}

fia_has_mixture <- function(pft, carbon, min_share) {
  total <- sum(carbon)
  total > 0 && sum(pft %in% fia_types & carbon >= min_share * total) >= 2L
}

read_fia_inventory <- function(data_dir, state, year, work) {
  bundle <- file.path(data_dir, paste0(state, "_CSV.zip"))
  tables <- paste0(state, "_", fia_inventory_tables)
  if (file.exists(bundle)) {
    read_fia_zip(bundle, paste0(tables, ".csv"), work)
  } else {
    for (table in tables) {
      read_fia_zip(file.path(data_dir, paste0(table, ".zip")), paste0(table, ".csv"), work)
    }
  }
  db <- rFIA::readFIA(dir = work, states = state, tables = fia_inventory_tables)
  current <- rFIA::findEVALID(db, year = year, type = "CURR")
  volume <- rFIA::findEVALID(db, year = year, type = "VOL")
  if (length(current) != 1L || length(volume) != 1L) {
    stop("Expected one statewide FIA area and one volume evaluation for ", state, " in ", year, ". Set FIA_YEAR.")
  }
  evalid <- unique(c(current, volume))
  rFIA::clipFIA(db, mostRecent = FALSE, evalid = evalid)
}

estimate_fia_inventory <- function(db, state, crosswalk, min_share) {
  # CARBON_AG is pounds per live tree. TPA_UNADJ expands it to pounds per sampled acre.
  # For condition-level classification, use the relative expanded masses within each condition.
  trees <- db$TREE |>
    dplyr::filter(STATUSCD == 1, DIA >= 1, TPA_UNADJ > 0) |>
    dplyr::semi_join(dplyr::filter(db$COND, COND_STATUS_CD == 1), by = c("PLT_CN", "CONDID"))
  valid_carbon <- is.finite(trees$CARBON_AG) & trees$CARBON_AG >= 0
  missing_carbon <- sum(!valid_carbon)
  if (!any(valid_carbon)) stop("No valid FIA CARBON_AG for live trees in ", state, ".")
  if (missing_carbon) warning("Excluded ", missing_carbon, " sampled live trees with invalid FIA CARBON_AG in ", state, ".")
  trees <- trees[valid_carbon, ]
  trees <- trees |>
    dplyr::left_join(dplyr::select(crosswalk, SPCD, pft), by = "SPCD", relationship = "many-to-one") |>
    dplyr::mutate(pft = dplyr::coalesce(pft, "unmapped"), per_acre = CARBON_AG * TPA_UNADJ)
  mixed <- trees |>
    dplyr::summarise(carbon = sum(per_acre), .by = c(PLT_CN, CONDID, pft)) |>
    dplyr::summarise(mixed = fia_has_mixture(pft, carbon, min_share), .by = c(PLT_CN, CONDID))

  conditions <- rFIA::area(db, landType = "forest", condList = TRUE) |>
    dplyr::filter(!is.na(AREA_BASIS)) |>
    dplyr::left_join(mixed, by = c("PLT_CN", "CONDID")) |>
    dplyr::mutate(MIXED_AREA = PROP_FOREST * dplyr::coalesce(mixed, FALSE))
  mixed_area <- rFIA::customPSE(db, x = conditions, xVars = MIXED_AREA,
                               y = conditions, yVars = PROP_FOREST) |>
    dplyr::transmute(state, year = YEAR, fia_forest_km2 = PROP_FOREST_TOTAL * 0.0040468564224,
                     fia_mixed_fraction = MIXED_AREA_RATIO, fia_mixed_sampling_error_pct = MIXED_AREA_RATIO_SE,
                     fia_trees_missing_carbon = missing_carbon)

  tree_list <- rFIA::tpa(db, landType = "forest", treeType = "live", treeList = TRUE) |>
    dplyr::filter(!is.na(TREE_BASIS)) |>
    dplyr::select(-AREA_BASIS) |>
    dplyr::inner_join(dplyr::select(trees, PLT_CN, SUBP, TREE, SPCD, CARBON_AG, pft),
                      by = c("PLT_CN", "SUBP", "TREE")) |>
    dplyr::mutate(AGC = CARBON_AG * TPA / 2000, ALL_AGC = AGC)
  shares <- rFIA::customPSE(db, x = tree_list, xVars = AGC, xGrpBy = pft, y = tree_list, yVars = ALL_AGC) |>
    dplyr::transmute(state, year = YEAR, pft, fia_carbon_Mg = AGC_TOTAL * 0.90718474,
                     fia_carbon_share = AGC_RATIO, fia_share_sampling_error_pct = AGC_RATIO_SE)
  if (nrow(mixed_area) != 1L || !identical(unique(shares$year), mixed_area$year)) {
    stop("Expected one FIA area and carbon evaluation year for ", state, ".")
  }
  list(shares = shares, area = mixed_area, species = dplyr::distinct(trees, SPCD, pft) |>
         dplyr::left_join(dplyr::select(crosswalk, SPCD, genus, species, major_group), by = "SPCD") |>
         dplyr::mutate(state, .before = 1))
}

summarise_fia_model <- function(model, cells, year, min_share) {
  model <- dplyr::filter(model, .data$year == .env$year, sitename %in% cells$sitename) |>
    dplyr::mutate(pft = sub("^PFT[0-9]+_", "", pft))
  if (!nrow(model)) stop("No BiomeEP data for the selected regions and year ", year, ".")
  if (any(!model$pft %in% fia_types)) stop("Model tree PFTs outside the FIA crosswalk: ",
                                         paste(setdiff(model$pft, fia_types), collapse = ", "))
  if (anyDuplicated(model[c("sitename", "land_unit", "pft")]) ||
      any(!is.finite(model$carbon) | model$carbon < 0) ||
      any(!is.finite(model$forest_fraction) | model$forest_fraction < 0 | model$forest_fraction > 1)) {
    stop("Duplicate or invalid BiomeEP FIA export rows in year ", year, ".")
  }
  plots <- dplyr::summarise(model, n_units = dplyr::n_distinct(land_unit), .by = sitename)
  if (any(plots$n_units != 2L) || !setequal(model$land_unit, c("primary", "secondary"))) {
    stop("The FIA export must contain both D2 forest land units at every grid cell.")
  }

  weighted <- model |>
    dplyr::inner_join(cells, by = c("sitename", "lon", "lat"), relationship = "many-to-many") |>
    dplyr::mutate(forest_m2 = area_m2 * forest_fraction)
  units <- weighted |>
    dplyr::summarise(mixed = fia_has_mixture(pft, carbon, min_share),
                      forest_m2 = dplyr::first(forest_m2), .by = c(state, sitename, land_unit))
  coverage <- weighted |>
    dplyr::distinct(state, sitename, area_m2, state_area_m2) |>
    dplyr::summarise(model_coverage = sum(area_m2) / dplyr::first(state_area_m2), .by = state)
  area <- units |>
    dplyr::summarise(model_forest_km2 = sum(forest_m2) / 1e6, model_mixed_fraction = sum(forest_m2 * mixed) / sum(forest_m2),
                     model_cells = dplyr::n_distinct(sitename), .by = state) |>
    dplyr::left_join(coverage, by = "state") |>
    dplyr::mutate(year)
  shares <- weighted |>
    dplyr::summarise(model_carbon_Mg = sum(carbon * forest_m2) / 1000, .by = c(state, pft)) |>
    dplyr::mutate(model_carbon_share = model_carbon_Mg / sum(model_carbon_Mg), .by = state) |>
    dplyr::mutate(year)
  list(area = area, shares = shares)
}

# FIA plots within grid cells (for the transect, analysis/02a_testrun_transect.R): live aboveground tree C per
# forest area (kg C m-2) by PFT, from the state tables of data-raw/proc_FIA.R, without the population estimation
# of rFIA: the most recent visit since year_min of each plot with forest land, trees as in estimate_fia_inventory()
# (live, at least 1 inch), ratio of the sums over the plots of a cell (C per acre of the plot / forest proportion of
# the plot). Public plot coordinates are fuzzed by up to about 1.6 km. Cells with fewer than min_plots plots are
# dropped. `cells`: sitename, label, lon, lat (cell centres on the 0.5 degree grid). NULL without FIA data.
fia_cell_observations <- function(data_dir, cells, min_plots = 20L, year_min = 2010L) {
  ref <- file.path(data_dir, fia_reference_zip)
  states <- fia_states[file.exists(file.path(data_dir, paste0(fia_states, "_TREE.zip")))]
  if (!length(states) || !file.exists(ref)) {
    message("No FIA data in ", data_dir, ". Run Rscript data-raw/proc_FIA.R to add the comparison.")
    return(NULL)
  }
  work <- tempfile("fia-cells-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE))
  crosswalk <- fia_species_pfts(readr::read_csv(read_fia_zip(ref, "REF_SPECIES.csv", work), show_col_types = FALSE))
  read <- function(state, table, cols) {
    file <- read_fia_zip(file.path(data_dir, paste0(state, "_", table, ".zip")), paste0(state, "_", table, ".csv"), work)
    on.exit(unlink(file))
    tibble::as_tibble(data.table::fread(file, select = cols, showProgress = FALSE,
                                        colClasses = list(character = intersect(c("CN", "PLT_CN"), cols))))
  }
  lb_acre <- 0.45359237 / 4046.8564224   # pounds per acre -> kg m-2
  per_state <- lapply(states, function(state) {
    plots <- read(state, "PLOT", c("CN", "INVYR", "LAT", "LON", "PLOT_STATUS_CD", "STATECD", "UNITCD", "COUNTYCD", "PLOT")) |>
      dplyr::filter(INVYR >= year_min, INVYR < 9999) |>
      dplyr::slice_max(INVYR, n = 1, by = c(STATECD, UNITCD, COUNTYCD, PLOT), with_ties = FALSE) |>
      dplyr::filter(PLOT_STATUS_CD == 1) |>   # the most recent visit has forest land
      dplyr::mutate(lon = floor(LON * 2) / 2 + 0.25, lat = floor(LAT * 2) / 2 + 0.25) |>
      dplyr::inner_join(dplyr::select(cells, sitename, label, lon, lat), by = c("lon", "lat"))
    if (!nrow(plots)) return(NULL)
    cond <- read(state, "COND", c("PLT_CN", "CONDID", "COND_STATUS_CD", "CONDPROP_UNADJ", "STDAGE")) |>
      dplyr::filter(COND_STATUS_CD == 1, PLT_CN %in% plots$CN)
    trees <- read(state, "TREE", c("PLT_CN", "CONDID", "STATUSCD", "DIA", "SPCD", "TPA_UNADJ", "CARBON_AG")) |>
      dplyr::filter(PLT_CN %in% plots$CN, STATUSCD == 1, DIA >= 1, TPA_UNADJ > 0, is.finite(CARBON_AG), CARBON_AG >= 0) |>
      dplyr::semi_join(cond, by = c("PLT_CN", "CONDID")) |>
      dplyr::left_join(dplyr::select(crosswalk, SPCD, pft), by = "SPCD") |>
      dplyr::mutate(pft = dplyr::coalesce(pft, "unmapped")) |>
      dplyr::summarise(carbon = sum(CARBON_AG * TPA_UNADJ), .by = c(PLT_CN, pft))
    forest <- cond |>
      dplyr::summarise(forest = sum(CONDPROP_UNADJ),
                       stand_age = stats::weighted.mean(dplyr::if_else(STDAGE >= 0 & STDAGE < 998, as.numeric(STDAGE), NA_real_),
                                                        CONDPROP_UNADJ, na.rm = TRUE), .by = PLT_CN) |>
      dplyr::inner_join(dplyr::select(plots, PLT_CN = CN, sitename, label, INVYR), by = "PLT_CN") |>
      dplyr::mutate(state = state)
    list(forest = forest, trees = dplyr::inner_join(trees, dplyr::select(forest, PLT_CN, sitename), by = "PLT_CN"))
  })
  forest <- dplyr::bind_rows(lapply(per_state, "[[", "forest"))
  if (!nrow(forest)) return(NULL)
  cell <- forest |>
    dplyr::summarise(state = paste(sort(unique(state)), collapse = "+"), n_plots = dplyr::n(), forest = sum(forest),
                     inv_years = paste(range(INVYR), collapse = "-"), stand_age = stats::median(stand_age, na.rm = TRUE),
                     .by = c(sitename, label)) |>
    dplyr::filter(n_plots >= min_plots)
  dplyr::bind_rows(lapply(per_state, "[[", "trees")) |>
    dplyr::summarise(carbon = sum(carbon), .by = c(sitename, pft)) |>
    dplyr::inner_join(cell, by = "sitename") |>
    dplyr::transmute(sitename, label, state, n_plots, inv_years, stand_age, pft, obs_agc = carbon / forest * lb_acre)
}
