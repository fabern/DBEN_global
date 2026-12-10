# Test run on a transect of 25 cells across the biomes, to check a setup before a global run of step 02:
# simulation D1 with the parameters of R/params_biomeEP.R (as step 02: set_params_biomee(), FLDCAP per cell from
# the whc of Stocker et al. 2023) and the rsofun of renv.lock, and the D-BEN postprocessing of step 02.
# The cells (`transect_cells` below) are those of the transect test of the rsofun branch DBEN_global_biogeography
# (analysis/DBEN_global_transect/transect_cells.csv), 7 of them moved to the cells of ForC sites. The simulation is
# compared with the observed stocks and fluxes of mature forests near the cells in the database ForC v4.0
# (data-raw/proc_ForC.sh; without it, no comparison).
#
# The runs are numbered for the parameter tweaking log in R/params_biomeEP.R: each run gets the next run ID
# <NNN>_<commit> (from 001_<commit>; <commit>: git commit of this project, "-dirty" with uncommitted changes, which
# the run saves in git_diff.patch; the numbers are claimed in data/outputs_biomeEP/transect/.run_ids/).
#
# Usage, from the project root (renv), inside srun or with sbatch analysis/02a_testrun_transect.sh:
#   Rscript analysis/02a_testrun_transect.R [--ref <run>] [--summary-only <run>]
#   --ref <run>     compare with this earlier run (its res.rds) in the tables and figures; default: the previous
#                   run (the completed run with the highest number below that of this run); "none": no comparison
#   --summary-only <run>  only redo the tables and figures of this run (from its res.rds)
#   <run>: a run ID ("003_feb0eea"), its number ("3" or "003"), or the label of an older, unnumbered run
# Environment: SLURM_CPUS_PER_TASK (cells in parallel; default 1), DIR_DRIVERS (D1 driver bands of step 01;
#   default data/drivers_biomeEP/D1). The cells are read once from the bands and cached in
#   data/outputs_biomeEP/transect/drivers_transect_D1.rds (read again when a band file is newer).
# Outputs in data/outputs_biomeEP/transect/<run ID>/:
#   summary.txt        the tables printed by this script: climate and soil, simulated state and fluxes (mean of
#                      the last 10 years), comparison with --ref and with ForC, NaN check of the D-BEN outputs
#   forc_comparison.csv  per cell and variable: simulated (and --ref) and observed (ForC: median, range, records,
#                      sites, nearest km)
#   forc.png           per variable and cell: simulated, and the median and range of the ForC records
#   summary_cells.csv  per cell: climate 1991-2020 of the forcing, simulated state and fluxes (mean of the last 10 years)
#   summary_pfts.csv   per cell and PFT: plant C (mean of the last 10 years)
#   transect.png       per cell: plant C by PFT, GPP, soil C and NBP (--ref: totals of the reference as points)
#   timeseries.png     per cell: plant C and soil C of the whole run, spin-up included (--ref: the reference in grey)
#   res.rds            rsofun output (without daily output), with the provenance of the run (attribute)
#   git_diff.patch     the uncommitted changes of this project (git diff HEAD), if any

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(rsofun)
})
source(here::here("R/params_biomeEP.R"))                      # set_params_biomee(), biomee_provenance()
source(here::here("R/lapply_pinned.R"))                       # lapply_pinned(): parallel, workers pinned to CPUs
source(here::here("R/postprocess_output_for_AI4PEX_DBEN.R"))  # D-BEN outputs, as in step 02

# Settings ----
args <- commandArgs(trailingOnly = TRUE)
opts <- c(ref = NA_character_, "summary-only" = NA_character_)
while (length(args) > 0) {
  if (length(args) < 2 || !sub("^--", "", args[1]) %in% names(opts)) {
    stop("usage: Rscript analysis/02a_testrun_transect.R [--ref <run>] [--summary-only <run>]")
  }
  opts[[sub("^--", "", args[1])]] <- args[2]
  args <- args[-(1:2)]
}
summary_only <- !is.na(opts[["summary-only"]])
ncores  <- max(as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", 1)), 1)
dir_drivers <- Sys.getenv("DIR_DRIVERS", here::here("data", "drivers_biomeEP", "D1"))
dir_base    <- here::here("data", "outputs_biomeEP", "transect")
file_cache  <- file.path(dir_base, "drivers_transect_D1.rds")
dir.create(dir_base, recursive = TRUE, showWarnings = FALSE)

# Run IDs ----
run_number <- \(run) suppressWarnings(as.integer(sub("^([0-9]{3})_.*$", "\\1", run)))   # NA: unnumbered run
runs_done  <- \() {   # completed runs (with res.rds)
  r <- list.dirs(dir_base, full.names = FALSE, recursive = FALSE)
  r[file.exists(file.path(dir_base, r, "res.rds"))]
}
find_run <- \(x) {    # run ID, its number or the label of an older run -> its folder in dir_base
  r <- runs_done()
  r <- if (grepl("^[0-9]+$", x)) r[run_number(r) %in% as.integer(x)] else r[r == x]
  if (length(r) != 1) stop("no completed run '", x, "' in ", dir_base)
  r
}
if (summary_only) {
  label <- find_run(opts[["summary-only"]])
} else {
  # the next number, claimed atomically (dir.create) in .run_ids, also against runs started at the same time
  dir_ids <- file.path(dir_base, ".run_ids")
  dir.create(dir_ids, showWarnings = FALSE)
  n <- max(0L, run_number(list.dirs(dir_base, full.names = FALSE, recursive = FALSE)),
           as.integer(list.files(dir_ids, pattern = "^[0-9]{3}$")), na.rm = TRUE)
  repeat {
    n <- n + 1L
    if (dir.create(file.path(dir_ids, sprintf("%03d", n)), showWarnings = FALSE)) break
  }
  git   <- system2("git", c("-C", here::here(), "describe", "--always", "--dirty", "--abbrev=7", "--exclude", "'*'"),
                   stdout = TRUE)
  label <- sprintf("%03d_%s", n, git)
}
dir_out <- file.path(dir_base, label)
dir.create(dir_out, showWarnings = FALSE)
if (!summary_only && endsWith(label, "-dirty")) {
  system2("git", c("-C", here::here(), "diff", "HEAD"), stdout = file.path(dir_out, "git_diff.patch"))
}
ref <- opts[["ref"]]
if (is.na(ref)) {      # default: the previous run
  prev <- Filter(\(r) isTRUE(run_number(r) < run_number(label)), runs_done())
  ref  <- if (length(prev) > 0) prev[which.max(run_number(prev))] else NA_character_
} else {
  ref <- if (ref == "none") NA_character_ else find_run(ref)
}

# Moved to the cell of a ForC site (mature forest data within forc_radius_km, see "ForC" below; before: the cell of
# the rsofun branch): Congo (23.75, 0.25), Borneo (114.25, 0.75), Miombo (28.25, -13.25), N_Australia
# (132.25, -14.25), SE_China (113.25, 26.25), E_USA (-84.25, 38.25), Canada_boreal (-105.25, 55.25). Kept: the
# cells with ForC data nearby, the cells of the D-BEN sites (Bern, BIA, FIN, BCI: sites_ref of step 02) and the cells
# without forest (ForC has no data there).
transect_cells <- tibble::tribble(
  ~label,           ~biome,                  ~lon,    ~lat,
  "Amazon",         "tropical rainforest",   -60.25,  -3.25,   # ForC: Manaus, ZF2/K34 (Cuieiras), km 64
  "Congo",          "tropical rainforest",    28.75,   1.25,   # ForC: Ituri (Lenda, Edoro)
  "Borneo",         "tropical rainforest",   114.25,   4.25,   # ForC: Lambir
  "BCI",            "tropical moist forest", -79.75,   9.25,   # ForC: Barro Colorado Island
  "Cerrado",        "savanna",               -47.75, -15.75,   # ForC: none (no savanna sites nearby)
  "Miombo",         "savanna",                27.75, -11.25,   # ForC: Lubumbashi (miombo woodland)
  "N_Australia",    "savanna",               131.25, -12.25,   # ForC: Howard Springs
  "Sahel",          "dry savanna",             2.25,  13.25,
  "Sahara",         "desert",                  5.25,  25.25,
  "Atacama",        "desert",                -70.25, -24.25,
  "C_Australia",    "desert",                133.75, -23.75,
  "Gobi",           "semi-desert",           105.25,  42.25,
  "Kazakh_steppe",  "steppe",                 70.25,  50.25,
  "Kansas",         "grassland",             -98.25,  38.75,
  "Spain",          "mediterranean",          -3.75,  40.25,
  "California",     "mediterranean",        -120.25,  37.25,
  "SE_China",       "subtropical forest",    112.75,  23.25,   # ForC: Dinghushan
  "E_USA",          "temperate forest",      -83.25,  35.75,   # ForC: Great Smoky Mountains (old-growth cove forests)
  "Bern",           "temperate forest",        7.75,  46.75,   # ForC: Laegern, Vordemwald, Beatenberg
  "BIA",            "temperate forest",       23.75,  52.75,   # ForC: none (Bialowieza is not in ForC)
  "FIN",            "boreal forest",          23.25,  62.25,   # ForC: Hyytiala, 75 km (aboveground biomass only)
  "Canada_boreal",  "boreal forest",        -105.25,  53.75,   # ForC: Prince Albert (BOREAS SSA)
  "Yakutia",        "boreal forest",         129.75,  62.25,   # ForC: Neleger, Kenkeme (larch)
  "Canada_tundra",  "tundra",               -100.25,  67.75,
  "Taymyr",         "tundra",                100.25,  72.25) |>
  mutate(sitename = sprintf("grid_LON_%+08.3f_LAT_%+08.3f", lon, lat))
species <- params_biomee$params_species$species

# Drivers of the transect cells (cached) ----
files_band <- file.path(dir_drivers, sprintf("drivers_biomeEP_D1_LON_%+08.3f.rds", sort(unique(transect_cells$lon))))
cache_ok   <- file.exists(file_cache) &&
  setequal(readRDS(file_cache)$sitename, transect_cells$sitename) &&
  all(file.mtime(files_band[file.exists(files_band)]) < file.mtime(file_cache))
if (!cache_ok) {
  if (!all(file.exists(files_band))) {
    stop("missing driver bands (run step 01, or set DIR_DRIVERS): ", paste(files_band[!file.exists(files_band)], collapse = " "))
  }
  message("reading the transect cells from ", length(files_band), " driver bands in ", dir_drivers)
  drivers_cells <- bind_rows(lapply(files_band, \(f) {
    band <- readRDS(f)
    cl   <- transect_cells$sitename[sprintf("drivers_biomeEP_D1_LON_%+08.3f.rds", transect_cells$lon) == basename(f)]
    if (!all(cl %in% band$sitename)) stop("cells not in ", basename(f), ": ", paste(setdiff(cl, band$sitename), collapse = " "))
    select(filter(band, sitename %in% cl), sitename, site_info, forcing)
  }))
  dir.create(dir_base, recursive = TRUE, showWarnings = FALSE)
  saveRDS(drivers_cells, file_cache)
}
drivers <- readRDS(file_cache)
drivers <- set_params_biomee(drivers[match(transect_cells$sitename, drivers$sitename), ])   # as step 02

# climate 1991-2020 of the forcing: annual mean, coldest and warmest month, GDD5, precipitation, VPD
climate <- drivers |>
  select(sitename, forcing) |>
  unnest(forcing) |>
  filter(date >= as.Date("1991-01-01"), date <= as.Date("2020-12-31")) |>
  mutate(year = as.integer(format(date, "%Y")), month = as.integer(format(date, "%m"))) |>
  group_by(sitename, year, month) |>
  summarise(gdd5 = sum(pmax(temp - 5, 0)), temp = mean(temp), prec = sum(rain) * 86400, vpd = mean(vpd),
            .groups = "drop") |>
  group_by(sitename, year) |>
  summarise(MAT = mean(temp), Tc = min(temp), Tw = max(temp), GDD5 = sum(gdd5), MAP = sum(prec), VPD = mean(vpd),
            .groups = "drop") |>
  group_by(sitename) |>
  summarise(across(c(MAT, Tc, Tw, GDD5, MAP, VPD), mean)) |>
  left_join(tibble(sitename = drivers$sitename,
                   whc = purrr::map_dbl(drivers$params_tile, "FLDCAP") * params_soil_whc$depth_mm),
            by = "sitename")

# ForC: observed stocks and fluxes of mature forests near the cells ----
# ForC v4.0 (data-raw/proc_ForC.sh), ForC_simplified.csv: records of stands that are mature (stand.age "999":
# primary/old-growth/mature/intact, or >= 100 years), unmanaged (managed 0) and undisturbed (disturbed 0: no
# disturbance since the establishment of the oldest cohort beyond grazing and low-severity natural events), within
# forc_radius_km of the cell centre. Mg C ha-1 (yr-1) converted to kg C m-2 (yr-1). `model`: the simulated variable
# it is compared with (mean of the last 10 years).
file_forc      <- here::here("data", "ForC", "ForC_simplified.csv")
forc_radius_km <- 100
forc_vars <- tibble::tribble(
  ~var,      ~pattern,         ~model,      ~note,
  "GPP",     "^GPP$",          "GPP",       "",
  "NPP",     "^NPP_[0-5]$",    "NPP",       "ForC NPP_0 to NPP_5: with different components",
  "Rh",      "^R_het_soil$",   "Rh",        "ForC: soil heterotrophic respiration",
  "AGB",     "^biomass_ag$",   "leafwoodC", "aboveground biomass; model: leaves and wood (BiomeE has no separate coarse roots)",
  "biomass", "^biomass$",      "plantC",    "total biomass; model: plant C",
  "soilC",   "^soil$",         "soilC",     "ForC: soil organic C, to different depths")
gc_km <- \(lon1, lat1, lon2, lat2) {   # great-circle distance (km)
  r <- pi / 180
  6371 * acos(pmin(1, sin(lat1 * r) * sin(lat2 * r) + cos(lat1 * r) * cos(lat2 * r) * cos((lon2 - lon1) * r)))
}
forc_var_of <- \(variable.name) {   # ForC variable name -> forc_vars$var (NA: not compared)
  u <- unique(variable.name)
  v <- vapply(u, \(x) c(forc_vars$var[vapply(forc_vars$pattern, grepl, logical(1), x = x)], NA_character_)[1], character(1))
  unname(v[match(variable.name, u)])
}
forc <- if (file.exists(file_forc)) {
  readr::read_csv(file_forc, show_col_types = FALSE, guess_max = 1e5) |>
    mutate(var = forc_var_of(variable.name)) |>
    filter(!is.na(var), managed == 0, disturbed == 0,
           stand.age == "999" | suppressWarnings(as.numeric(stand.age)) >= 100) |>
    cross_join(select(transect_cells, sitename, label, cell_lon = lon, cell_lat = lat)) |>
    mutate(km = gc_km(cell_lon, cell_lat, lon, lat), value = mean / 10) |>
    filter(km <= forc_radius_km)
} else {
  message("no ForC data (", file_forc, "): run data-raw/proc_ForC.sh for the comparison with observations")
  NULL
}

# Run ----
if (summary_only) {
  res <- readRDS(file.path(dir_out, "res.rds"))
} else {
  message(sprintf("transect '%s': %i cells on %i cores, rsofun %s", label, nrow(drivers), ncores,
                  substr(biomee_provenance()$rsofun, 1, 7)))
  t0  <- Sys.time()
  res <- lapply_pinned(seq_len(nrow(drivers)), \(i) {
    t <- system.time(r <- runread_biomee_f(drivers = drivers[i, ], makecheck = TRUE))[["elapsed"]]
    r <- unnest_wider(r, data, simplify = FALSE)
    r$output_daily_tile <- NULL
    r$elapsed_s <- t
    r
  }, ncores = ncores)
  failed <- vapply(res, \(r) inherits(r, "try-error") || is.null(r), logical(1))
  if (any(failed)) stop("failed cells: ", paste(drivers$sitename[failed], collapse = " "), "\n",
                        if (inherits(res[failed][[1]], "try-error")) res[failed][[1]])
  res <- bind_rows(res)
  attr(res, "provenance") <- biomee_provenance()
  saveRDS(res, file.path(dir_out, "res.rds"))
  message(sprintf("%i cells in %.1f min", nrow(res), as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}

# Summaries: mean of the last 10 years ----
summarise_run <- function(res) {
  last10 <- \(df) filter(df, year > max(year) - 10)
  cohorts <- res |> select(sitename, output_annual_cohorts) |> unnest(output_annual_cohorts)
  # leaves and wood (kg C m-2): the counterpart of the aboveground biomass of ForC
  leafwood <- summarise(cohorts, leafwoodC = sum(density / 1e4 * (leafC + sapwoodC + heartwoodC)), .by = c(sitename, year))
  tile <- res |>
    select(sitename, output_annual_tile) |>
    unnest(output_annual_tile) |>
    left_join(leafwood, by = c("sitename", "year")) |>
    mutate(leafwoodC = coalesce(leafwoodC, 0)) |>
    group_by(sitename) |>
    last10() |>
    summarise(GPP = mean(GPP), NPP = mean(NPP), Rh = mean(Rh), NBP = mean(NPP - Rh), plantC = mean(plantC),
              leafwoodC = mean(leafwoodC), soilC = mean(soilC), LAI = mean(LAI), Transp = mean(Transp),
              Evap = mean(Evap), Runoff = mean(Runoff), .groups = "drop")
  max_cohorts <- cohorts |> count(sitename, year) |> group_by(sitename) |> summarise(max_cohorts = max(n))
  # PFT names of this run (PFT: index in its params_species; a --ref run may have had other PFTs)
  species <- attr(res, "provenance")$params_biomee$params_species$species %||% species
  pfts <- cohorts |>
    group_by(sitename) |>
    last10() |>
    ungroup() |>
    mutate(pft = species[PFT], C = density / 1e4 * (NSC + seedC + leafC + rootC + sapwoodC + heartwoodC)) |>
    group_by(sitename, pft) |>
    summarise(plantC = sum(C) / 10, .groups = "drop") |>
    complete(sitename = transect_cells$sitename, pft = species, fill = list(plantC = 0)) |>
    arrange(match(sitename, transect_cells$sitename), match(pft, species))
  dominant <- pfts |>
    group_by(sitename) |>
    summarise(dominant = if (sum(plantC) > 0) {
      o <- order(-plantC)[1:2]
      paste(sprintf("%s %.0f%%", sub("^PFT([0-9])_(.*)$", "\\2\\1", pft[o]), 100 * plantC[o] / sum(plantC))[plantC[o] > 0],
            collapse = ", ")
    } else "-", .groups = "drop")
  cells <- transect_cells |>
    left_join(tile, by = "sitename") |>
    left_join(dominant, by = "sitename") |>
    left_join(max_cohorts, by = "sitename") |>
    left_join(select(res, sitename, any_of("elapsed_s")), by = "sitename")
  list(cells = cells, pfts = pfts)
}
s <- summarise_run(res)
s$cells <- left_join(s$cells, climate, by = "sitename")
write.csv(mutate(select(s$cells, -sitename), across(where(is.numeric), \(x) signif(x, 4))),
          file.path(dir_out, "summary_cells.csv"), row.names = FALSE)
write.csv(mutate(left_join(s$pfts, select(transect_cells, sitename, label), by = "sitename"),
                 plantC = signif(plantC, 4)), file.path(dir_out, "summary_pfts.csv"), row.names = FALSE)
if (!is.na(ref)) {
  res_ref <- readRDS(file.path(dir_base, ref, "res.rds"))
  s_ref   <- summarise_run(res_ref)
}

# Comparison with ForC: per cell, the ForC sites; per cell and variable, simulated and observed
if (!is.null(forc)) {
  sim_of <- \(cells, sitename, model) purrr::map2_dbl(sitename, model, \(st, m) cells[[m]][match(st, cells$sitename)])
  forc_sites <- forc |>
    summarise(n_sites = n_distinct(sites.sitename), km = min(km), forc_MAT = median(mat, na.rm = TRUE),
              forc_MAP = median(map, na.rm = TRUE),
              sites = paste(head(names(sort(table(sites.sitename), decreasing = TRUE)), 3), collapse = "; "),
              .by = sitename) |>
    right_join(select(s$cells, sitename, label, MAT, MAP), by = "sitename") |>
    arrange(match(sitename, transect_cells$sitename)) |>
    relocate(label, MAT, MAP, .after = sitename)
  forc_cmp <- forc |>
    summarise(obs = median(value), obs_min = min(value), obs_max = max(value), n = n(),
              n_sites = n_distinct(sites.sitename), km = min(km), .by = c(sitename, label, var)) |>
    left_join(select(forc_vars, var, model), by = "var") |>
    mutate(sim = sim_of(s$cells, sitename, model),
           sim_ref = if (!is.na(ref)) sim_of(s_ref$cells, sitename, model) else NA_real_) |>
    arrange(match(sitename, transect_cells$sitename), match(var, forc_vars$var))
  write.csv(mutate(select(forc_cmp, -sitename), across(where(is.numeric), \(x) signif(x, 4))),
            file.path(dir_out, "forc_comparison.csv"), row.names = FALSE)
  # separated by "," or ";", except inside [...] (e.g. "[Cook-Patton database citation, in ForC format]")
  forc_citations <- sort(unique(trimws(unlist(strsplit(forc$required.citations, "[,;](?![^\\[]*\\])", perl = TRUE)))))
}

# D-BEN outputs of step 02, from the D1 output (forest = all of the cell): NaN check
dben <- suppressWarnings(postprocess_output_for_AI4PEX_DBEN(res, drivers))
dben_vars  <- c(dben$POOLS, dben$FLUXES)   # one table per variable, its values in the column of its name
dben_check <- bind_rows(lapply(names(dben_vars), \(nm) {
  v <- dben_vars[[nm]][[nm]]
  tibble(variable = nm, n = length(v), n_nan = sum(is.na(v)), min = suppressWarnings(min(v, na.rm = TRUE)),
         max = suppressWarnings(max(v, na.rm = TRUE)))
}))

# Tables (to the console and summary.txt) ----
fmt <- function(df, digits) {   # numbers rounded to `digits` decimals per column (named vector), as text
  for (nm in intersect(names(digits), names(df))) df[[nm]] <- formatC(df[[nm]], format = "f", digits = digits[[nm]])
  as.data.frame(df)
}
provenance <- attr(res, "provenance")
options(width = 250)
sink(file.path(dir_out, "summary.txt"), split = TRUE)
cat(sprintf("Transect '%s': D1, %i cells; rsofun %s, DBEN_global %s\n", label, nrow(res),
            substr(provenance$rsofun %||% "?", 1, 7), provenance$git %||% "?"))
pb <- provenance$params_biomee %||% params_biomee   # parameters of the run (with --summary-only: not of the file)
p  <- pb$params_species
cat(sprintf("P-model: kphio %s, kphio_par_a %s, kphio_par_b %s, beta %s, kc_jmax %s; water: soilm_thetastar %s mm, soilm_betao %s\n",
            p$kphio[1], p$kphio_par_a[1], p$kphio_par_b[1], p$beta[1], p$kc_jmax[1], p$soilm_thetastar[1], p$soilm_betao[1]))
pt <- pb$params_tile
cat(sprintf("Soil: K1 %s, K2 %s, K_nitrogen %s, MLmixRatio %s, etaN %s\n", pt$K1, pt$K2, pt$K_nitrogen, pt$MLmixRatio, pt$etaN))

cat("\nClimate 1991-2020 (forcing) and soil: MAT, Tc, Tw (coldest, warmest month) deg C, GDD5, MAP mm yr-1, VPD Pa,",
    "\nwhc mm (FLDCAP * 2000 mm)\n")
print(fmt(select(s$cells, label, biome, lat, lon, MAT, Tc, Tw, GDD5, MAP, VPD, whc),
          c(lat = 2, lon = 2, MAT = 1, Tc = 1, Tw = 1, GDD5 = 0, MAP = 0, VPD = 0, whc = 0)), row.names = FALSE)

cat("\nSimulated, mean of the last 10 years: GPP, NPP, Rh, NBP (NPP - Rh) kg C m-2 yr-1; plant C, soil C kg C m-2;",
    "\nLAI; Transp, Evap, Runoff mm yr-1; dominant PFTs (share of plant C); most cohorts in a year; run time s\n")
print(fmt(select(s$cells, label, GPP, NPP, Rh, NBP, plantC, soilC, LAI, Transp, Evap, Runoff, dominant, max_cohorts,
                 any_of("elapsed_s")),
          c(GPP = 2, NPP = 2, Rh = 2, NBP = 3, plantC = 1, soilC = 1, LAI = 2, Transp = 0, Evap = 0, Runoff = 0,
            elapsed_s = 0)), row.names = FALSE)
# cells whose rsofun output turns NaN (spin-up included): first simulation year and the variables NaN in it
for (k in seq_len(nrow(res))) {
  a <- res$output_annual_tile[[k]][, c("GPP", "NPP", "Rauto", "Rh", "plantC", "NSC", "soilC", "Transp")]
  bad <- which(rowSums(is.na(a)) > 0)
  if (length(bad) > 0) {
    cat(sprintf("NOTE: NaN in the rsofun output of %s from simulation year %i (%s)\n",
                transect_cells$label[match(res$sitename[k], transect_cells$sitename)],
                res$output_annual_tile[[k]]$year[bad[1]], paste(names(a)[is.na(unlist(a[bad[1], ]))], collapse = ", ")))
  }
}

if (!is.na(ref)) {
  cat(sprintf("\nComparison with '%s' (rsofun %s, DBEN_global %s): reference -> this run, mean of the last 10 years\n",
              ref, substr(attr(res_ref, "provenance")$rsofun %||% "?", 1, 7), attr(res_ref, "provenance")$git %||% "?"))
  arrow <- \(a, b, d) sprintf("%s -> %s", formatC(a, format = "f", digits = d), formatC(b, format = "f", digits = d))
  rel   <- \(a, b) ifelse(abs(a) > 1e-6, sprintf("%+.0f%%", 100 * (b / a - 1)), ifelse(abs(b) > 1e-6, "new", "-"))
  cmp <- s$cells |>
    select(sitename, label, GPP, plantC, soilC, NBP, LAI, dominant) |>
    left_join(select(s_ref$cells, sitename, GPP_r = GPP, plantC_r = plantC, soilC_r = soilC, NBP_r = NBP, LAI_r = LAI,
                     dominant_r = dominant), by = "sitename") |>
    transmute(label, dGPP = rel(GPP_r, GPP), dplantC = rel(plantC_r, plantC), GPP = arrow(GPP_r, GPP, 2),
              plantC = arrow(plantC_r, plantC, 1), soilC = arrow(soilC_r, soilC, 1), NBP = arrow(NBP_r, NBP, 3),
              LAI = arrow(LAI_r, LAI, 2), dominant = paste(dominant_r, "->", dominant)) |>
    relocate(dGPP, .after = GPP) |>
    relocate(dplantC, .after = plantC)
  print(as.data.frame(cmp), row.names = FALSE, right = FALSE)
  moved <- setdiff(transect_cells$sitename, res_ref$sitename)
  if (length(moved) > 0) cat(sprintf("NOTE: cells not in '%s' (it ran other cells): %s\n", ref,
                                     paste(transect_cells$label[match(moved, transect_cells$sitename)], collapse = ", ")))
}

if (!is.null(forc)) {
  cat(sprintf(paste0("\nObservations: ForC v4.0 (https://doi.org/10.5281/zenodo.13647060), stands that are mature (old-growth or",
                     " >= 100 years),\nunmanaged and undisturbed, within %i km of the cell centre: number of sites, nearest",
                     " (km), their median MAT (deg C)\nand MAP (mm yr-1) next to those of the forcing, sites with the most records\n"),
              as.integer(forc_radius_km)))
  print(fmt(transmute(forc_sites, label, MAT, MAP, n_sites = coalesce(n_sites, 0L), km, forc_MAT, forc_MAP,
                      sites = coalesce(sites, "-")),
            c(MAT = 1, MAP = 0, km = 0, forc_MAT = 1, forc_MAP = 0)), row.names = FALSE, right = FALSE)
  cat(sprintf("\nSimulated (mean of the last 10 years%s) and observed (ForC: median, range, records, sites), kg C m-2 (yr-1)\n",
              if (!is.na(ref)) paste0("; '", ref, "' -> this run") else ""))
  f2 <- \(x) formatC(x, format = "f", digits = 2)
  print(as.data.frame(transmute(forc_cmp, label, variable = var,
                                simulated = if (!is.na(ref)) paste(f2(sim_ref), "->", f2(sim)) else f2(sim),
                                ForC = f2(obs), range = paste0("[", f2(obs_min), ", ", f2(obs_max), "]"),
                                records = n, sites = n_sites, `sim/obs` = f2(sim / obs))),
        row.names = FALSE, right = FALSE)
  cat(paste0("  ", forc_vars$var, ": ", forc_vars$note)[forc_vars$note != ""], sep = "\n")
  cat(strwrap(paste("Cite (ForC data use policy) the ForC version and the required.citations of these records:",
                    paste(forc_citations, collapse = ", ")), width = 120, prefix = "  ", initial = ""), sep = "\n")
}

cat("\nD-BEN outputs (postprocessing of step 02, all years and cells): values, NaN/NA, range (height: NA for absent PFTs)\n")
print(mutate(as.data.frame(dben_check), across(c(min, max), \(x) formatC(x, format = "g", digits = 4))), row.names = FALSE)
nan_vars <- setdiff(dben_check$variable[dben_check$n_nan > 0], "height")
if (length(nan_vars) > 0) cat("NOTE: NaN/NA in", paste(nan_vars, collapse = ", "), "\n")
sink()

# Figures ----
pft_palette <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
pft_colors  <- stats::setNames(pft_palette[seq_along(species)], species)
cell_levels <- rev(paste0(transect_cells$label, " (", transect_cells$biome, ")"))
cell_name   <- \(sitename) factor(paste0(transect_cells$label, " (", transect_cells$biome, ")")[match(sitename, transect_cells$sitename)],
                                  levels = cell_levels)
title <- paste0("Transect '", label, "'", if (!is.na(ref)) paste0(" (points: '", ref, "')"),
                ", mean of the last 10 years; rsofun ", substr(provenance$rsofun %||% "?", 1, 7),
                ", DBEN_global ", provenance$git %||% "?")
bar_panel <- function(var, xlab, fill = "grey45") {
  d <- mutate(s$cells, cell = cell_name(sitename))
  g <- ggplot(d, aes(x = .data[[var]], y = cell)) + geom_col(fill = fill) + geom_vline(xintercept = 0, linewidth = 0.2) +
    labs(x = xlab, y = NULL) + theme_bw() + theme(axis.text.y = element_blank())
  if (!is.na(ref)) g <- g + geom_point(data = mutate(s_ref$cells, cell = cell_name(sitename)), shape = 1, size = 1.8)
  g
}
p_c <- s$pfts |>
  filter(plantC > 0) |>
  mutate(cell = cell_name(sitename), pft = factor(pft, levels = species)) |>
  ggplot(aes(x = plantC, y = cell, fill = pft)) +
  geom_col(color = "white", linewidth = 0.2) +
  scale_fill_manual(values = pft_colors, drop = FALSE) +
  scale_y_discrete(drop = FALSE) +
  labs(x = "plant C (kg C m-2)", y = NULL, fill = "PFT") +
  theme_bw()
if (!is.na(ref)) p_c <- p_c + geom_point(data = mutate(s_ref$cells, cell = cell_name(sitename)), aes(x = plantC, y = cell),
                                         inherit.aes = FALSE, shape = 1, size = 1.8)
p <- patchwork::wrap_plots(p_c, bar_panel("GPP", "GPP (kg C m-2 yr-1)"), bar_panel("soilC", "soil C (kg C m-2)", "#8c6d31"),
                           bar_panel("NBP", "NBP (kg C m-2 yr-1)", "#3b7d3b"),
                           nrow = 1, widths = c(3, 1, 1, 1), guides = "collect") +
  patchwork::plot_annotation(title = title)
ggsave(file.path(dir_out, "transect.png"), p, width = 4000, height = 2000, units = "px")

series <- function(res, run) {
  res |>
    filter(sitename %in% transect_cells$sitename) |>   # a reference may have run other cells
    select(sitename, output_annual_tile) |>
    unnest(output_annual_tile) |>
    select(sitename, year, `plant C` = plantC, `soil C` = soilC) |>
    pivot_longer(c(`plant C`, `soil C`), names_to = "pool", values_to = "C") |>
    mutate(run = run)
}
ts <- bind_rows(series(res, label), if (!is.na(ref)) series(res_ref, ref)) |>
  mutate(cell = factor(transect_cells$label[match(sitename, transect_cells$sitename)], levels = transect_cells$label),
         run = factor(run, levels = c(label, if (!is.na(ref)) ref)))
p_ts <- ggplot(ts, aes(x = year, y = C, color = pool, linetype = run, alpha = run)) +
  geom_line(linewidth = 0.3) +
  geom_vline(xintercept = params_biomee$params_siml$spinupyears, linewidth = 0.2, linetype = 3) +
  facet_wrap(~cell, scales = "free_y", ncol = 5) +
  scale_color_manual(values = c(`plant C` = "#008a17", `soil C` = "#8c6d31")) +
  scale_linetype_manual(values = stats::setNames(c("solid", "dashed")[seq_along(levels(ts$run))], levels(ts$run))) +
  scale_alpha_manual(values = stats::setNames(c(1, 0.5)[seq_along(levels(ts$run))], levels(ts$run))) +
  labs(x = "simulation year (dotted: end of the spin-up)", y = "kg C m-2", color = NULL, linetype = NULL, alpha = NULL,
       title = paste0("Transect '", label, "'", if (!is.na(ref)) paste0(" (dashed: '", ref, "')"), "; rsofun ",
                      substr(provenance$rsofun %||% "?", 1, 7), ", DBEN_global ", provenance$git %||% "?")) +
  theme_bw() + theme(legend.position = "bottom")
ggsave(file.path(dir_out, "timeseries.png"), p_ts, width = 3600, height = 3000, units = "px")

# simulated and observed (ForC), per variable and cell: the range of the ForC records (bar) and their median (tick),
# the simulated value (point; --ref: circle)
if (!is.null(forc) && nrow(forc_cmp) > 0) {
  var_label <- c(GPP = "GPP (kg C m-2 yr-1)", NPP = "NPP (kg C m-2 yr-1)", Rh = "Rh (kg C m-2 yr-1)",
                 AGB = "aboveground biomass (kg C m-2)", biomass = "biomass (kg C m-2)", soilC = "soil C (kg C m-2)")
  d_forc <- mutate(forc_cmp, panel = factor(var_label[var], levels = var_label),
                   cell = factor(label, levels = rev(transect_cells$label)))
  series_lab <- c(obs = "ForC: median (bar: range)", sim = paste0("simulated: '", label, "'"),
                  ref = if (!is.na(ref)) paste0("simulated: '", ref, "'"))
  pts <- bind_rows(transmute(d_forc, panel, cell, value = obs, series = series_lab[["obs"]]),
                   transmute(d_forc, panel, cell, value = sim, series = series_lab[["sim"]]),
                   if (!is.na(ref)) transmute(d_forc, panel, cell, value = sim_ref, series = series_lab[["ref"]])) |>
    filter(!is.na(value)) |>
    mutate(series = factor(series, levels = series_lab))
  p_forc <- ggplot(pts, aes(x = value, y = cell)) +
    geom_linerange(data = d_forc, aes(xmin = obs_min, xmax = obs_max, y = cell), inherit.aes = FALSE,
                   linewidth = 1.8, color = "grey82") +
    geom_point(aes(shape = series, color = series, size = series)) +
    scale_shape_manual(values = stats::setNames(c(124, 16, 1)[seq_along(series_lab)], series_lab)) +
    scale_color_manual(values = stats::setNames(c("grey35", "grey5", "grey40")[seq_along(series_lab)], series_lab)) +
    scale_size_manual(values = stats::setNames(c(4, 2.2, 2.4)[seq_along(series_lab)], series_lab)) +
    expand_limits(x = 0) +
    facet_wrap(~panel, scales = "free", ncol = 3) +
    labs(x = NULL, y = NULL, shape = NULL, color = NULL, size = NULL,
         title = sprintf("Transect '%s' and ForC v4.0: mature, unmanaged, undisturbed stands within %i km", label,
                         as.integer(forc_radius_km)),
         subtitle = paste0("simulated: mean of the last 10 years; rsofun ", substr(provenance$rsofun %||% "?", 1, 7),
                           ", DBEN_global ", provenance$git %||% "?"),
         caption = paste("Simulated aboveground biomass: leaves and wood (BiomeE has no separate coarse roots).",
                         "ForC NPP: with different components; ForC soil C: to different depths.")) +
    theme_bw() + theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
                       legend.position = "bottom")
  ggsave(file.path(dir_out, "forc.png"), p_forc, width = 3200, height = 2000, units = "px")
}
message("outputs in ", dir_out)
if (!summary_only) message("run ", label, if (!is.na(ref)) paste0(" (compared with ", ref, ")"),
                           ": add an entry to the parameter tweaking log in R/params_biomeEP.R")
