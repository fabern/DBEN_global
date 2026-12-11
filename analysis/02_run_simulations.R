# This script runs the BiomeEP for the prepared input drivers for each gridcell and derives the D-BEN outputs
# Output of this script is similar to `error <- grsofun_run(par, settings)` but using GCB2026 data
#
# Usage:  Rscript analysis/02_run_simulations.R <sim> <lon_min> <lon_max>
#         (analysis/02_run_simulations.sh runs one SLURM array task per longitude chunk, see analysis/main.sh)
# <sim>:  D1       mature forest, natural vegetation (the drivers of step 01)
#         D1D3     D1 and D3 in one run: land unit (LU) "primary" is D1; on 1 Jan 1950 half of it is clear-cut
#                  and regrows from seedlings in LU "regrowth": D3 (until 1949 the forest that is cut, = D1).
#                  Writes the D-BEN outputs of D1 and of D3 (D1 identical to the run D1)
#         D2       land-use change of LUH2-GCB2026 from 1700 (needs data-raw/proc_luh2_DBEN.sh): forest = LUs
#                  primary and secondary forest, per unit forest area; forest_frac = their fraction of the land
#         D2_<year>  D2 with land-use change from <year> (1700-1901) instead, e.g. D2_1901: spin-up with the
#                  forcing of D1 (CO2 of 1901-1920) and the LU fractions of 1900
#         D1D3 and D2 use the land-use (LULUC) capabilities of BiomeEP; their drivers are derived per band from
#         the D1 drivers of step 01 (R/prepare_BiomeEP_drivers_LULUC.R) and not stored.
# Runs all driver bands data/drivers_biomeEP/D1/drivers_biomeEP_D1_LON_*.rds with band centre in
# [lon_min, lon_max] (the cells of a band in parallel, on SLURM_CPUS_PER_TASK cores, one worker pinned to each
# CPU of the job: R/lapply_pinned.R) and writes per band, for each D-BEN simulation <out> of the run
# (D1: D1; D1D3: D1 and D3; D2, D2_<year>: the same), in folders named by the git commit of this project
# (R/run_name.R; e.g. data/outputs_biomeEP/D1_bee0961/)
#   data/outputs_biomeEP/<out>_<commit>/DBEN-output_biomeEP_<out>_LON_*.rds  D-BEN outputs (netCDF: step 03)
#   data/outputs_biomeEP/<out>_<commit>/plots/<out>_<sitename>_plot*.png     plots, only with SAVE_RAW=1
#   data/outputs_biomeEP/<sim>_<commit>/results_biomeEP_<sim>_LON_*.rds      raw rsofun output, only with SAVE_RAW=1
#                                                                   (D1D3, D2: per LU, as runread_biomee_f() returns it)
# A run of all cells needs a clean working tree (commit first): the folder name is the commit that ran. Do not
# commit while a run is queued: RUN_COMMIT (set by analysis/main.sh at submission) must equal the commit.
# The parameters come from R/params_biomeEP.R (the driver files hold only forcing and location; parameters that
# older driver files still hold are replaced). Each D-BEN output file records them, with the rsofun and git
# commits (attribute "provenance", biomee_provenance()).
# Bands whose D-BEN outputs ran with the current parameter values, whc file and rsofun (their provenance; comments
# in R/params_biomeEP.R, such as its parameter tweaking log, do not count) and are newer than their other inputs
# (drivers, whc file; D2: also LUH2, CO2) are skipped, so failed array tasks can simply be resubmitted.
#
# Environment variables:
#   SAVE_RAW=1   also store the raw rsofun output, with the daily output (~5 MB per cell, ~350 GB globally), and plot
#                the cells in PLOT_SITES. Without it, BiomeE runs without daily output (R/params_biomeEP.R)
#   SAVE_FIA=1   for D2, also export annual live aboveground tree C and fractions by forest land unit for the FIA
#                benchmark (analysis/05_benchmark_fia.R)
#   PLOT_SITES   cells to plot (with SAVE_RAW=1): comma-separated sitenames, or "all"; default: the cells in SITES,
#                without SITES the reference cells (sites_ref below: Bern and the D-BEN sites FIN, BIA, BCI)
#   SITES        run only these cells (comma-separated sitenames), e.g. to test; only the bands that contain them
#                are read. Their outputs go to data/outputs_biomeEP/<out>_<commit>/test/, so they never replace a
#                complete band (step 03 ignores them); also with uncommitted changes (<commit>-dirty, with
#                git_diff.patch)
#   RUN_COMMIT   commit of the run (analysis/main.sh sets it at submission): stop if the project is at another one
#   OVERWRITE=1  also rerun bands that are up to date
#   PIN_WORKERS=0  run the cells with parallel::mclapply() instead (workers not pinned to CPUs), e.g. to compare
#
# Interactively (without arguments, e.g. in RStudio) it runs the test case: D1, only the reference cells
# (Bern, FIN, BIA, BCI), with raw output and plots in data/outputs_biomeEP/D1_<commit>/test/. Redo the plots without
# rerunning: see ?plot_biomeEP_cell (example in R/plot_BiomeEP_output.R).


# NOTE: if on RStudio Server on UBELIX renv does not load the correct environment, manually run: renv::load()
library(tidyverse)
library(rsofun)
source(here::here("R/postprocess_output_for_AI4PEX_DBEN.R")) # This is the output postprocessing function
source(here::here("R/prepare_BiomeEP_drivers_LULUC.R"))      # drivers of D1D3 and D2, from the D1 drivers
source(here::here("R/postprocess_output_LULUC.R"))           # D-BEN forest of a run with several LUs
source(here::here("R/plot_BiomeEP_output.R"))                # plot_biomeEP_cell()
source(here::here("R/lapply_pinned.R"))                      # lapply_pinned(): parallel, workers pinned to CPUs
source(here::here("R/params_biomeEP.R"))                      # set_params_biomee(): all parameters
source(here::here("R/run_name.R"))                            # git_commit(), run_name(): output folders <sim>_<commit>

# Settings ----
args_cli <- commandArgs(trailingOnly = TRUE)   # <sim> <lon_min> <lon_max>; none: test case
stopifnot(length(args_cli) %in% c(0, 3))
test_case <- length(args_cli) == 0
split_sites <- function(x) if (x == "") character(0) else trimws(strsplit(x, ",")[[1]])
# reference cells (test case, plots): Bern and the cells of the three D-BEN phase 1 sites, as in geco-bern/DBEN
# (analysis/00_DBEN_forcing.R): FIN (boreal, Finland), BIA (temperate, Bialowieza), BCI (tropical, Barro Colorado)
sites_ref <- c(Bern = "grid_LON_+007.750_LAT_+046.750", FIN = "grid_LON_+023.250_LAT_+062.250",
               BIA  = "grid_LON_+023.750_LAT_+052.750", BCI = "grid_LON_-079.750_LAT_+009.250")

settings <- list(
  sim       = if (test_case) "D1" else args_cli[1],
  lon_range = if (test_case) c(-180, 180) else as.numeric(args_cli[2:3]),  # test case: the bands of sites_ref
  sites     = split_sites(Sys.getenv("SITES", if (test_case) paste(sites_ref, collapse = ",") else "")),
  save_raw  = Sys.getenv("SAVE_RAW", if (test_case) "1" else "0") == "1",
  overwrite = Sys.getenv("OVERWRITE", "0") == "1",
  ncores    = max(as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", 1)), 1),
  pin_workers = Sys.getenv("PIN_WORKERS", "1") == "1",
  dir_drivers = here::here("data", "drivers_biomeEP", "D1"),   # all simulations start from the D1 drivers of step 01
  dir_outputs = here::here("data", "outputs_biomeEP"),
  # D1D3
  year_clearcut = 1950,
  # D2
  file_luh2_states = here::here("data", "luh2_DBEN", "LUH2_DBEN_states_0.5deg_1699-2025.nc"),
  file_luh2_trans  = here::here("data", "luh2_DBEN", "LUH2_DBEN_transitions_0.5deg_1699-2024.nc"),
  file_co2 = "/storage/capacity/occr_geco/data_2/archive_restricted/GCB2026_inputs/CO2field/global_co2_ann_1700_2025.txt"
)
if (!grepl("^(D1|D1D3|D2|D2_[0-9]{4})$", settings$sim)) {
  stop("unknown simulation '", settings$sim, "': D1, D1D3 (D1 and D3 in one run; D3 comes from it), D2, ",
       "or D2_<year> (D2 with land-use change from <year>, e.g. D2_1901)")
}
settings$sim_type   <- sub("_[0-9]{4}$", "", settings$sim)                       # D1, D1D3 or D2
settings$luluc      <- settings$sim_type != "D1"                                   # several LUs
settings$save_fia   <- Sys.getenv("SAVE_FIA", "0") == "1"
if (settings$save_fia) {
  if (settings$sim_type != "D2") stop("SAVE_FIA=1 requires a D2 simulation with forest land fractions.")
  source(here::here("R/export_biomee_fia.R"))
}
settings$year_start <- switch(settings$sim_type, D2 = if (settings$sim == "D2") 1700L else as.integer(sub("^D2_", "", settings$sim)),
                              NA_integer_)                                    # D2: first year with land-use change
if (settings$sim_type == "D2") stopifnot(settings$year_start >= 1700, settings$year_start <= 1901)
# D-BEN simulations written by this run: their output name and their forest (see luluc_forest_output())
settings$forests <- switch(settings$sim_type, D1 = c(D1 = "D1"), D1D3 = c(D1 = "D1", D3 = "D3"),
                           D2 = stats::setNames("D2", settings$sim))
settings$plot_sites <- split_sites(Sys.getenv("PLOT_SITES", paste(if (length(settings$sites) > 0) settings$sites else
                                                                    sites_ref, collapse = ",")))
# the run is named by the git commit of this project (R/run_name.R): outputs in data/outputs_biomeEP/<out>_<commit>/
settings$commit <- git_commit()
if (nzchar(Sys.getenv("RUN_COMMIT")) && Sys.getenv("RUN_COMMIT") != settings$commit) {
  stop("the project is at commit ", settings$commit, ", but the run was submitted at ", Sys.getenv("RUN_COMMIT"),
       " (RUN_COMMIT): do not commit or edit while a run is queued; submit the run again")
}
if (endsWith(settings$commit, "-dirty") && length(settings$sites) == 0) {
  stop("uncommitted changes (git status): commit them first, the outputs of a run are named by its commit ",
       "(or run some cells with SITES)")
}
settings$dirs_out   <- file.path(settings$dir_outputs, run_name(names(settings$forests), settings$commit))  # D-BEN outputs, plots
settings$dir_raw    <- file.path(settings$dir_outputs, run_name(settings$sim, settings$commit))             # raw rsofun output
if (length(settings$sites) > 0) {   # runs of selected cells: never replace complete bands, always rerun
  settings$dirs_out  <- file.path(settings$dirs_out, "test")
  settings$dir_raw   <- file.path(settings$dir_raw, "test")
  settings$overwrite <- TRUE
}
settings$dir_fia <- file.path(settings$dirs_out, "fia")
for (d in c(settings$dirs_out, if (settings$save_raw) settings$dir_raw, if (settings$save_fia) settings$dir_fia)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}
if (endsWith(settings$commit, "-dirty")) {   # test cells with uncommitted changes: keep the changes with the outputs
  for (d in settings$dirs_out) system2("git", c("-C", here::here(), "diff", "HEAD"), stdout = file.path(d, "git_diff.patch"))
}

files_drivers <- list.files(settings$dir_drivers, full.names = TRUE, pattern = "^drivers_biomeEP_D1_LON_.*\\.rds$")
# no drivers at all (in contrast to a chunk without land): fail here, not only in step 03
if (length(files_drivers) == 0) {
  stop("no driver files drivers_biomeEP_D1_LON_*.rds in ", settings$dir_drivers,
       ": run step 01 first (analysis/01_prepare_drivers.sh, or bash analysis/main.sh ", settings$sim, ")")
}
lon_of_file   <- as.numeric(sub(".*_LON_([-+0-9.]+)\\.rds$", "\\1", basename(files_drivers)))
keep          <- lon_of_file >= settings$lon_range[1] & lon_of_file <= settings$lon_range[2]
files_drivers <- files_drivers[keep]; lon_of_file <- lon_of_file[keep]
# runs of selected cells: only the bands that contain them (sitename grid_LON_<lon>_LAT_<lat>; other names: all)
lon_of_sites <- suppressWarnings(as.numeric(sub("^grid_LON_([-+0-9.]+)_LAT_.*$", "\\1", settings$sites)))
if (length(settings$sites) > 0 && !anyNA(lon_of_sites)) {
  keep          <- round(lon_of_file, 3) %in% round(lon_of_sites, 3)
  files_drivers <- files_drivers[keep]; lon_of_file <- lon_of_file[keep]
}
# inputs besides the drivers (a band is rerun when one of them is newer than its outputs)
inputs_extra <- if (settings$sim_type == "D2") c(settings$file_luh2_states, settings$file_luh2_trans, settings$file_co2) else character(0)
if (!all(file.exists(inputs_extra))) {
  stop("missing LUH2 or CO2 input, run data-raw/proc_luh2_DBEN.sh: ", paste(inputs_extra[!file.exists(inputs_extra)], collapse = " "))
}
if (settings$sim_type == "D2") df_co2 <- utils::read.table(settings$file_co2, col.names = c("year", "co2"))
if (!file.exists(params_soil_whc$file)) stop("missing soil water capacity (FLDCAP), run data-raw/proc_whc_stocker.sh: ", params_soil_whc$file)
inputs_extra <- c(params_soil_whc$file, inputs_extra)
provenance   <- biomee_provenance()   # parameters, rsofun and git commits: stored with every output file
# outputs that ran with the current parameter values, whc file and rsofun (as checked by step 03)
same_run <- \(p) identical(p$params_biomee, provenance$params_biomee) && identical(p$soil_whc, provenance$soil_whc) &&
  identical(p$forcing, provenance$forcing) &&
  identical(p$rsofun, provenance$rsofun)
message(sprintf("%s: %i driver bands between %g and %g deg E, %i cores%s%s, outputs to %s",
                settings$sim, length(files_drivers), settings$lon_range[1], settings$lon_range[2], settings$ncores,
                if (settings$pin_workers) "" else " (workers not pinned)",
                if (length(settings$sites) > 0) paste0(", only cells ", paste(settings$sites, collapse = " ")) else "",
                paste(settings$dirs_out, collapse = " ")))


# Run BiomeE per band ----
# drivers of the band for the simulation: D1 as built by step 01, D1D3 and D2 derived from them
drivers_for_sim <- function(drivers_D1, lon) {
  switch(settings$sim_type,
    D1   = drivers_D1,
    D1D3 = build_drivers_D1D3(drivers_D1, year_clearcut = settings$year_clearcut),
    D2   = {
      luh2 <- read_luh2_band(settings$file_luh2_states, settings$file_luh2_trans, lon = lon,
                             year0 = settings$year_start - 1)
      d2  <- build_drivers_D2(drivers_D1, luh2, df_co2, year_start = settings$year_start)
      chk <- attr(d2, "luh2_check")
      if (nrow(chk) > 0) message(sprintf("  forest fractions %i: max |simulated - LUH2| primary %.2g, secondary %.2g",
                                         max(luh2$years_states), max(abs(chk$primary_sim - chk$primary_luh2)),
                                         max(abs(chk$secondary_sim - chk$secondary_luh2))))
      d2
    })
}

# one gridcell: the D-BEN forest(s) of the run (one tibble each, as the output of runread_biomee_f() for one LU:
# sitename, output_daily_tile, output_annual_tile, output_annual_cohorts) and, with SAVE_RAW=1 and several LUs,
# the raw output. The D-BEN outputs do not need the daily output: it is kept only with SAVE_RAW=1 (raw output,
# plots), so that a band of ~300 cells fits in memory also if params_siml$do_daily_diagnostics is TRUE
run_cell <- function(drivers_cell) {
  res <- runread_biomee_f(drivers = drivers_cell, makecheck = TRUE)
  if (!settings$luluc) {
    forest <- unnest_wider(res, data, simplify = FALSE)
    if (!settings$save_raw) forest$output_daily_tile <- NULL
    return(list(forests = list(D1 = forest), raw = NULL))
  }
  raw <- if (settings$save_raw) res
  for (lu in setdiff(names(res), c("sitename", "aggregated"))) {   # LUs: drop daily output and restart state
    res[[lu]] <- purrr::map(res[[lu]], \(o) {
      if (!settings$save_raw) o$output_daily_tile <- NULL
      o[setdiff(names(o), c("restart_init_cohort", "restart_init_soil"))]
    })
  }
  forests <- lapply(settings$forests, \(forest) luluc_forest_output(res, drivers_cell, forest = forest,
                                                                     year_clearcut = settings$year_clearcut))
  list(forests = forests, raw = raw, fia = if (settings$save_fia) export_biomee_fia(res, drivers_cell))
}

sites_run <- character(0)
for (b in seq_along(files_drivers)) {
  file_drivers <- files_drivers[b]
  LON       <- sub("^drivers_biomeEP_D1", "", basename(file_drivers))      # e.g. _LON_+007.750.rds
  files_out <- file.path(settings$dirs_out, paste0("DBEN-output_biomeEP_", names(settings$forests), LON))
  file_raw  <- file.path(settings$dir_raw, paste0("results_biomeEP_", settings$sim, LON))
  file_fia  <- file.path(settings$dir_fia, paste0("FIA_biomeEP_", settings$sim, LON))
  required_outputs <- c(files_out, if (settings$save_fia) file_fia)
  t_inputs  <- max(file.mtime(c(file_drivers, inputs_extra)))
  if (!settings$overwrite && all(file.exists(required_outputs)) && all(file.mtime(required_outputs) > t_inputs) &&
      all(vapply(required_outputs, \(f) same_run(attr(readRDS(f), "provenance")), logical(1)))) {
    message("skipped (up to date): ", paste(basename(files_out), collapse = ", "))
    next
  }
  t_start <- Sys.time()
  drivers_band <- readRDS(file_drivers)
  if (length(settings$sites) > 0) {
    drivers_band <- filter(drivers_band, sitename %in% settings$sites)
    if (nrow(drivers_band) == 0) next
  }
  drivers_band <- set_params_biomee(drivers_band)   # parameters of R/params_biomeEP.R
  # daily output for the raw output and the plots (SAVE_RAW=1)
  if (settings$save_raw) drivers_band$params_siml <- purrr::map(drivers_band$params_siml,
                                                                \(p) dplyr::mutate(p, do_daily_diagnostics = TRUE))
  drivers_band <- drivers_for_sim(drivers_band, lon = lon_of_file[b])
  if (nrow(drivers_band) == 0) next      # D2: no cell with LUH2 data
  t_read <- Sys.time()

  # one forked worker per cell, at most ncores at a time, each pinned to its own CPU of the job
  # (with mclapply(), the kernel could crowd all workers onto a few CPUs, see R/lapply_pinned.R)
  res_cells <- if (settings$pin_workers) {
    lapply_pinned(seq_len(nrow(drivers_band)), \(i) run_cell(drivers_band[i, ]), ncores = settings$ncores)
  } else {
    parallel::mclapply(seq_len(nrow(drivers_band)), \(i) run_cell(drivers_band[i, ]),
                       mc.cores = settings$ncores, mc.preschedule = FALSE)
  }
  failed <- purrr::map_lgl(res_cells, \(x) is.null(x) || inherits(x, "try-error"))
  if (any(failed)) {
    first_failed <- res_cells[[which(failed)[1]]]
    stop(sprintf("%s: %i of %i cells failed, e.g. %s: %s", basename(file_drivers), sum(failed), length(failed),
                 drivers_band$sitename[which(failed)[1]],
                 if (is.null(first_failed)) "no result (worker killed, out of memory?)" else as.character(first_failed)))
  }
  t_cells <- Sys.time()

  # write to a temporary file first, so that an interrupted task leaves no truncated output
  if (settings$save_fia) {
    fia <- dplyr::bind_rows(purrr::map(res_cells, "fia"))
    attr(fia, "provenance") <- provenance
    tmp_fia <- tempfile(".fia-", tmpdir = settings$dir_fia)
    saveRDS(fia, tmp_fia)
    if (!file.rename(tmp_fia, file_fia)) stop("Could not write ", file_fia)
  }
  if (settings$save_raw) {
    res_raw <- if (settings$luluc) dplyr::bind_rows(purrr::map(res_cells, "raw")) else
      dplyr::bind_rows(purrr::map(res_cells, \(r) r$forests$D1))
    saveRDS(res_raw, paste0(file_raw, ".tmp")); file.rename(paste0(file_raw, ".tmp"), file_raw)
    rm(res_raw)
  }
  for (k in seq_along(settings$forests)) {
    name <- names(settings$forests)[k]
    res_forest <- dplyr::bind_rows(purrr::map(res_cells, \(r) r$forests[[name]]))
    # Derive D-BEN outputs for all gridcells of the band
    # (list of POOLS and FLUXES, one tibble per D-BEN variable, see R/postprocess_output_for_AI4PEX_DBEN.R)
    out_DBEN <- postprocess_output_for_AI4PEX_DBEN(res_forest, drivers_band)
    if (settings$luluc) out_DBEN <- set_comments_luluc(out_DBEN, settings$forests[[k]], settings$year_clearcut,
                                                       settings$year_start)
    attr(out_DBEN, "provenance") <- provenance
    saveRDS(out_DBEN, paste0(files_out[k], ".tmp")); file.rename(paste0(files_out[k], ".tmp"), files_out[k])

    # Plot selected cells (needs the full daily output, i.e. SAVE_RAW=1)
    if (settings$save_raw) {
      sites_plot <- if (identical(settings$plot_sites, "all")) res_forest$sitename else
        intersect(settings$plot_sites, res_forest$sitename)
      for (site in sites_plot) {
        plot_biomeEP_cell(
          res_cell     = filter(res_forest, sitename == site),
          drivers_cell = drivers_band[match(site, drivers_band$sitename), ],
          out_DBEN     = out_DBEN,
          dir_plots    = file.path(settings$dirs_out[k], "plots"),
          prefix       = name,
          label        = if (site %in% sites_ref) names(sites_ref)[match(site, sites_ref)] else "")
      }
    }
  }
  rm(res_cells, res_forest, out_DBEN)

  sites_run <- c(sites_run, drivers_band$sitename)
  secs <- \(t0, t1) as.numeric(difftime(t1, t0, units = "secs"))
  message(sprintf("%s: %i cells in %.1f min (read %.0f s, cells %.1f min = %.1f cells/min, postprocess+write %.0f s)",
                  paste(basename(files_out), collapse = ", "), nrow(drivers_band), secs(t_start, Sys.time()) / 60,
                  secs(t_start, t_read), secs(t_read, t_cells) / 60, nrow(drivers_band) / (secs(t_read, t_cells) / 60),
                  secs(t_cells, Sys.time())))
  rm(drivers_band)   # free this band's memory before the next band is read
  invisible(gc())
}

if (length(settings$sites) > 0 && !all(settings$sites %in% sites_run)) {
  warning("SITES not found in the driver bands between ", settings$lon_range[1], " and ", settings$lon_range[2],
          " deg E", if (settings$sim_type == "D2") " (or without LUH2 data)", ": ",
          paste(setdiff(settings$sites, sites_run), collapse = " "))
}
# -------------------------------------- -
