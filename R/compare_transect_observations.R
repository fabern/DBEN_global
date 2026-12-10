# Observations at the transect cells (analysis/02a_testrun_transect.R) and their simulated counterparts:
# ORNL DAAC NPP study areas, FluxDataKit towers (weekly GPP and ET), FIA plots (live aboveground tree C by PFT), and
# the scores over all sources. The data sets are in data/validation/ (data-raw/proc_*).

annual_leafwood <- function(cohorts) {
  if (!nrow(cohorts)) return(tibble(sitename = character(), year = integer(), leafwoodC = numeric()))
  summarise(cohorts, leafwoodC = sum(density / 1e4 * (leafC + sapwoodC + heartwoodC)), .by = c(sitename, year))
}

# Weeks of the 365-day year: 7 days each, the last (52) with 8
week_of_doy <- function(doy) pmin((as.integer(doy) - 1L) %/% 7L + 1L, 52L)

# Daily tile output -> means per simulation year and week: GPP (kg C m-2 d-1), ET = transpiration + soil
# evaporation (mm d-1), LAI, fAPAR. Kept instead of the daily output of the cells with a tower.
weekly_tile <- function(daily) {
  daily |>
    mutate(week = week_of_doy(doy)) |>
    summarise(GPP = mean(GPP), ET = mean(Transp + Evap), Transp = mean(Transp), LAI = mean(LAI), fAPAR = mean(fAPAR),
              .by = c(year, week))
}

compare_transect_npp <- function(path, sites, model, res) {
  # Study areas can have several distinct field records within one grid cell.
  npp <- readr::read_csv(path, show_col_types = FALSE, na = c("", "NA", "nr", "NR"),
                         col_types = readr::cols(site_id = readr::col_character(),
                                                 start_date = readr::col_character(),
                                                 end_date = readr::col_character())) |>
    mutate(record = row_number()) |>
    rename(site_lat = lat, site_lon = long, any_of(c(site_biome = "biome")))   # `biome` is also a column of the cells
  npp <- npp |>
    select(-any_of(setdiff(names(sites), c("site_lat", "site_lon")))) |>
    cross_join(sites) |>
    filter(startsWith(toupper(trimws(site_id)), npp_id),
           abs(site_lon - lon) <= 0.30, abs(site_lat - lat) <= 0.30) |>
    mutate(study_start = suppressWarnings(as.integer(substr(start_date, 1L, 4L))),
           study_end = suppressWarnings(as.integer(substr(end_date, 1L, 4L))))
  unmatched <- setdiff(sites$label, npp$label)
  if (length(unmatched)) message("No ORNL NPP records matched: ", paste(unmatched, collapse = ", "))
  if (!nrow(npp)) return(NULL)

  # Aboveground stock at its annual peak: wood and the maximum leaf C of the year (leafC_max). The end-of-year
  # stock has no leaves of grasses and deciduous trees, whereas the grassland and tundra records are peak biomass.
  cohorts <- res |>
    filter(sitename %in% npp$sitename) |>
    select(sitename, output_annual_cohorts) |>
    tidyr::unnest(output_annual_cohorts)
  stocks <- if (nrow(cohorts)) {
    summarise(cohorts, agb_peak = sum(density / 1e4 * (leafC_max + sapwoodC + heartwoodC)), .by = c(sitename, year))
  } else tibble(sitename = character(), year = integer(), agb_peak = numeric())
  stocks <- rename(stocks, sim_year = year)
  means <- model |>
    filter(sitename %in% npp$sitename) |>
    left_join(stocks, by = c("sitename", "sim_year")) |>
    mutate(agb_peak = coalesce(agb_peak, 0)) |>
    inner_join(select(npp, sitename, record, study_start, study_end),
               by = join_by(sitename, year >= study_start, year <= study_end)) |>
    summarise(model_first_year = min(year), model_last_year = max(year), n_years = n(),
              sim_npp_kg_c_m2_yr = mean(NPP), sim_agb_peak_kg_c_m2 = mean(agb_peak), .by = record)

  # Source observations are in g dry matter m-2 (yr-1). Both NPP components are needed for a total.
  npp |>
    left_join(means, by = "record") |>
    mutate(across(c(agb_gm2, bgb_gm2, anpp_gm2yr, bnpp_gm2yr),
                  \(x) if_else(x >= 0, x, NA_real_)),
           n_years = coalesce(n_years, 0L), carbon_fraction = 0.47,
           obs_npp_kg_c_m2_yr = (anpp_gm2yr + bnpp_gm2yr) * carbon_fraction / 1000,
           obs_agb_kg_c_m2 = agb_gm2 * carbon_fraction / 1000) |>
    select(label, biome, sitename, site_id, site_name, site_lon, site_lat, species, vegetation,
           any_of(c("plot_mgmt", "mgmt_hist", "reference")), study_start, study_end,
           model_first_year, model_last_year, n_years, carbon_fraction, agb_gm2, bgb_gm2, anpp_gm2yr, bnpp_gm2yr,
           obs_npp_kg_c_m2_yr, sim_npp_kg_c_m2_yr, obs_agb_kg_c_m2, sim_agb_peak_kg_c_m2)
}

# Weekly GPP and ET of the FluxDataKit towers and of their grid cells (output_weekly_tile of the run).
# `sites`: cells with fdk_id; several towers can share a cell. Returns the weekly pairs and a summary per tower
# and variable, or NULL.
compare_transect_fdk <- function(files, sites, res, firstyeartrend, min_days = 5L) {
  if (!"output_weekly_tile" %in% names(res)) {
    message("No weekly output in this run (it predates the FluxDataKit comparison): no comparison with the towers.")
    return(NULL)
  }
  info <- readr::read_csv(files[["info"]], show_col_types = FALSE) |>
    transmute(fdk_id = sitename, tower_lon = lon, tower_lat = lat, igbp_land_use)
  windows <- readr::read_csv(files[["windows"]], show_col_types = FALSE) |>
    select(fdk_id = sitename, year_start_gpp, year_end_gpp, year_start_le, year_end_le)
  sites <- inner_join(sites, info, by = "fdk_id")
  outside <- with(sites, floor(tower_lon * 2) / 2 + 0.25 != lon | floor(tower_lat * 2) / 2 + 0.25 != lat)
  if (any(outside)) message("FluxDataKit towers outside their cell (not compared): ", paste(sites$fdk_id[outside], collapse = ", "))
  sites <- sites[!outside, ]
  if (!nrow(sites)) return(NULL)

  # The FDK evaluation uses separate good-year windows for GPP and LE. Weeks need min_days valid days.
  # GPP in g C m-2 d-1, LE in W m-2 (daily mean), converted with 2.45 MJ per kg of water.
  obs <- readRDS(files[["drivers"]]) |>
    transmute(fdk_id = sitename, forcing) |>
    semi_join(sites, by = "fdk_id") |>
    tidyr::unnest(forcing) |>
    filter(!is.na(date), format(date, "%m-%d") != "02-29") |>
    mutate(year = as.integer(format(date, "%Y")), doy = as.integer(format(date, "%j")),
           leap = (year %% 4L == 0L & year %% 100L != 0L) | year %% 400L == 0L,
           week = week_of_doy(doy - (leap & doy > 60L))) |>
    inner_join(windows, by = "fdk_id") |>
    mutate(GPP = if_else(is.finite(gpp) & gpp > -9990 & between(year, year_start_gpp, year_end_gpp), gpp / 1000, NA_real_),
           ET = if_else(is.finite(le) & le > -9990 & between(year, year_start_le, year_end_le), le * 86400 / 2.45e6, NA_real_)) |>
    select(fdk_id, year, week, GPP, ET) |>
    tidyr::pivot_longer(c(GPP, ET), names_to = "variable", values_to = "obs") |>
    filter(!is.na(obs)) |>
    summarise(obs = mean(obs), n_days = n(), .by = c(fdk_id, variable, year, week)) |>
    filter(n_days >= min_days)
  sim <- res |>
    filter(sitename %in% sites$sitename, lengths(output_weekly_tile) > 0) |>
    select(sitename, output_weekly_tile) |>
    tidyr::unnest(output_weekly_tile) |>
    mutate(year = as.integer(firstyeartrend) + dense_rank(year) - 1L, .by = sitename) |>
    select(sitename, year, week, GPP, ET) |>
    tidyr::pivot_longer(c(GPP, ET), names_to = "variable", values_to = "sim")
  weekly <- obs |>
    inner_join(select(sites, sitename, label, fdk_id, igbp_land_use), by = "fdk_id") |>
    inner_join(sim, by = c("sitename", "year", "week", "variable")) |>
    mutate(unit = if_else(variable == "GPP", "kg C m-2 d-1", "mm d-1")) |>
    select(label, sitename, fdk_id, igbp_land_use, variable, unit, year, week, n_days, obs, sim) |>
    arrange(label, fdk_id, variable, year, week)
  if (!nrow(weekly)) return(NULL)

  r <- \(x, y) if (length(x) > 2 && sd(x) > 0 && sd(y) > 0) cor(x, y) else NA_real_
  season <- weekly |>   # mean seasonal cycle
    summarise(obs = mean(obs), sim = mean(sim), .by = c(fdk_id, variable, week)) |>
    summarise(r_season = r(obs, sim), .by = c(fdk_id, variable))
  summary <- weekly |>   # annual totals from the matched weeks
    summarise(years = n_distinct(year), weeks = n(), r_weekly = r(obs, sim), obs = 365 * mean(obs), sim = 365 * mean(sim),
              .by = c(label, sitename, fdk_id, igbp_land_use, variable)) |>
    left_join(season, by = c("fdk_id", "variable")) |>
    mutate(unit = if_else(variable == "GPP", "kg C m-2 yr-1", "mm yr-1")) |>
    select(label, sitename, fdk_id, igbp_land_use, variable, unit, years, weeks, obs, sim, r_weekly, r_season)
  list(weekly = weekly, summary = summary)
}

# FIA plots in the transect cells and the simulated trees: live aboveground tree C (kg C m-2 of forest) by PFT.
# Model: mean of the last 10 years, trees of at least 2.54 cm DBH, maximum leaf C of the year and 80% of the wood
# (as R/export_biomee_fia.R). The simulation is D1 (no land use, old stands); FIA samples all forest land.
compare_transect_fia <- function(data_dir, cells, res, params_species) {
  obs <- fia_cell_observations(data_dir, cells)
  if (!NROW(obs)) return(NULL)
  trees <- which(params_species$lifeform != 0)
  sim <- res |>
    filter(sitename %in% obs$sitename) |>
    select(sitename, output_annual_cohorts) |>
    tidyr::unnest(output_annual_cohorts)
  sim <- if (nrow(sim)) {
    sim |>
      filter(year > max(year) - 10, PFT %in% trees, DBH >= 2.54) |>
      summarise(sim_agc = sum(density / 1e4 * (0.8 * (sapwoodC + heartwoodC) + leafC_max)) / 10, .by = c(sitename, PFT)) |>
      transmute(sitename, pft = sub("^PFT[0-9]+_", "", params_species$species[PFT]), sim_agc)
  } else tibble(sitename = character(), pft = character(), sim_agc = numeric())
  tidyr::expand_grid(distinct(obs, sitename, label, state, n_plots, inv_years, stand_age), pft = union(obs$pft, sim$pft)) |>
    left_join(select(obs, sitename, pft, obs_agc), by = c("sitename", "pft")) |>
    left_join(sim, by = c("sitename", "pft")) |>
    mutate(obs_agc = coalesce(obs_agc, 0), sim_agc = coalesce(sim_agc, 0)) |>
    mutate(obs_share = obs_agc / sum(obs_agc), sim_share = if (sum(sim_agc) > 0) sim_agc / sum(sim_agc) else 0,
           .by = sitename) |>
    arrange(match(sitename, cells$sitename), pft)
}

# All comparisons of the transect with observations. Writes the tables of the sources that are available to
# out_dir and returns them (NULL: no data): npp, fdk (weekly, summary), fia.
compare_transect_observations <- function(res, drivers, cells, npp_sites, fdk_sites, out_dir) {
  dir_val <- here::here("data", "validation")
  npp_path <- file.path(dir_val, "NPP_Multi_Biome", "npp_sites.csv")
  fdk_files <- setNames(file.path(dir_val, "FluxDataKit", c("fdk_site_info.csv", "fdk_site_fullyearsequence.csv",
                                                           "rsofun_driver_data_v3.4.2.rds")), c("info", "windows", "drivers"))
  fia_dir <- Sys.getenv("FIA_DATA_DIR", file.path(dir_val, "FIA"))
  has_npp <- file.exists(npp_path)
  has_fdk <- all(file.exists(fdk_files))
  if (!has_npp) message("No ORNL NPP data. Run Rscript data-raw/proc_NPP_Multi_Biome.R to add the comparison.")
  if (!has_fdk) message("No FluxDataKit data. Run bash data-raw/proc_FluxDataKit.sh to add the comparison.")

  meta <- get_biomee_site_meta(drivers)
  params <- attr(res, "provenance")$params_biomee
  if (!is.null(params$params_siml)) {
    meta$spinupyears <- params$params_siml$spinupyears
    meta$firstyeartrend <- params$params_siml$firstyeartrend
  }
  years <- unique(as.integer(format(drivers$forcing[[1L]]$date, "%Y")))
  model <- res |>
    select(sitename, output_annual_tile) |>
    tidyr::unnest(output_annual_tile) |>
    mutate(sim_year = year) |>
    to_calendar_years(meta, years)
  npp <- if (has_npp) compare_transect_npp(npp_path, inner_join(cells, npp_sites, by = "label"), model, res)
  fdk <- if (has_fdk) compare_transect_fdk(fdk_files, inner_join(cells, fdk_sites, by = "label"), res, meta$firstyeartrend[1])
  fia <- compare_transect_fia(fia_dir, cells, res, params$params_species %||% drivers$params_species[[1L]])
  output <- list(npp_comparison.csv = npp, fdk_comparison.csv = fdk$summary, fdk_weekly.csv = fdk$weekly,
                 fia_comparison.csv = fia)
  for (name in names(output)) {
    if (NROW(output[[name]])) {
      readr::write_csv(mutate(output[[name]], across(where(is.double), \(x) signif(x, 5))), file.path(out_dir, name))
    }
  }
  list(npp = npp, fdk = fdk, fia = fia)
}

# Scores of a table of comparisons (source, variable, biome_group, obs, sim, scored): mean |ln(sim/obs)|, with
# each value capped at ln(10) (a bare cell where vegetation was observed counts as a factor of 10).
obs_error <- function(sim, obs) pmin(abs(log(pmax(sim, 0) / obs)), log(10))
obs_scores <- function(tab, by) {
  tab |>
    filter(scored, is.finite(obs), obs > 0, is.finite(sim)) |>
    summarise(n = n(), score = mean(obs_error(sim, obs)), `median sim/obs` = median(sim / obs), .by = all_of(by))
}
