# This script runs the BiomeEP for the prepared input drivers for each gridcell and derives the D-BEN outputs
# Output of this script is similar to `error <- grsofun_run(par, settings)` but using GCB2026 data
#
# Usage:  Rscript analysis/02_run_simulations.R <sim> <lon_min> <lon_max>
#         (analysis/02_run_simulations.sh runs one SLURM array task per longitude chunk, see analysis/main.sh)
# Runs all driver bands data/drivers_biomeEP/<sim>/drivers_biomeEP_<sim>_LON_*.rds with band centre in
# [lon_min, lon_max] (the cells of a band in parallel, on SLURM_CPUS_PER_TASK cores, one worker pinned to each
# CPU of the job: R/lapply_pinned.R) and writes per band
#   data/outputs_biomeEP/<sim>/DBEN-output_biomeEP_<sim>_LON_*.rds  D-BEN outputs (merged to netCDF in step 03)
#   data/outputs_biomeEP/<sim>/results_biomeEP_<sim>_LON_*.rds      raw rsofun output, only with SAVE_RAW=1
#   data/outputs_biomeEP/<sim>/plots/<sim>_<sitename>_plot*.png     plots (plot_biomeEP_cell()), only with SAVE_RAW=1
# Bands whose D-BEN output is newer than their drivers are skipped, so failed array tasks can simply be resubmitted.
#
# Environment variables:
#   SAVE_RAW=1   also store the raw rsofun output (~5 MB per cell, ~350 GB globally) and plot the cells in PLOT_SITES
#   PLOT_SITES   cells to plot (with SAVE_RAW=1): comma-separated sitenames, or "all"; default: the cells in SITES
#   SITES        run only these cells (comma-separated sitenames), e.g. to test. Their outputs go to
#                data/outputs_biomeEP/<sim>/test/, so they never replace a complete band (step 03 ignores them)
#   OVERWRITE=1  also rerun bands that are up to date
#   PIN_WORKERS=0  run the cells with parallel::mclapply() instead (workers not pinned to CPUs), e.g. to compare
#
# Interactively (without arguments, e.g. in RStudio) it runs the test case: D1, only the Bern cell, with raw
# output and plots in data/outputs_biomeEP/D1/test/. Redo the plots without rerunning: see ?plot_biomeEP_cell
# (example in R/plot_BiomeEP_output.R).


# NOTE: if on RStudio Server on UBELIX renv does not load the correct environment, manually run: renv::load()
library(tidyverse)
library(rsofun)
source(here::here("R/postprocess_output_for_AI4PEX_DBEN.R")) # This is the output postprocessing function
source(here::here("R/plot_BiomeEP_output.R"))                # plot_biomeEP_cell()
source(here::here("R/lapply_pinned.R"))                      # lapply_pinned(): parallel, workers pinned to CPUs

# Settings ----
args_cli <- commandArgs(trailingOnly = TRUE)   # <sim> <lon_min> <lon_max>; none: test case
stopifnot(length(args_cli) %in% c(0, 3))
test_case <- length(args_cli) == 0
split_sites <- function(x) if (x == "") character(0) else trimws(strsplit(x, ",")[[1]])

settings <- list(
  sim       = if (test_case) "D1" else args_cli[1],
  lon_range = if (test_case) c(7.7, 7.8) else as.numeric(args_cli[2:3]),         # test case: band of Bern
  sites     = split_sites(Sys.getenv("SITES", if (test_case) "grid_LON_+007.750_LAT_+046.750" else "")),
  save_raw  = Sys.getenv("SAVE_RAW", if (test_case) "1" else "0") == "1",
  overwrite = Sys.getenv("OVERWRITE", "0") == "1",
  ncores    = max(as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", 1)), 1),
  pin_workers = Sys.getenv("PIN_WORKERS", "1") == "1"
)
settings$plot_sites  <- split_sites(Sys.getenv("PLOT_SITES", paste(settings$sites, collapse = ",")))
settings$dir_drivers <- here::here("data", "drivers_biomeEP", settings$sim)
settings$dir_out     <- here::here("data", "outputs_biomeEP", settings$sim)
if (length(settings$sites) > 0) {   # runs of selected cells: never replace complete bands, always rerun
  settings$dir_out   <- file.path(settings$dir_out, "test")
  settings$overwrite <- TRUE
}
dir.create(settings$dir_out, recursive = TRUE, showWarnings = FALSE)

files_drivers <- list.files(settings$dir_drivers, full.names = TRUE,
                            pattern = paste0("^drivers_biomeEP_", settings$sim, "_LON_.*\\.rds$"))
# no drivers at all for this simulation (in contrast to a chunk without land): fail here, not only in step 03
if (length(files_drivers) == 0) {
  stop("no driver files drivers_biomeEP_", settings$sim, "_LON_*.rds in ", settings$dir_drivers,
       ": run step 01 first (analysis/01_prepare_drivers.sh, or bash analysis/main.sh ", settings$sim, ")")
}
lon_of_file   <-as.numeric(sub(".*_LON_([-+0-9.]+)\\.rds$", "\\1", basename(files_drivers)))
files_drivers <- files_drivers[lon_of_file >= settings$lon_range[1] & lon_of_file <= settings$lon_range[2]]
message(sprintf("%s: %i driver bands between %g and %g deg E, %i cores%s%s, outputs to %s",
                settings$sim, length(files_drivers), settings$lon_range[1], settings$lon_range[2], settings$ncores,
                if (settings$pin_workers) "" else " (workers not pinned)",
                if (length(settings$sites) > 0) paste0(", only cells ", paste(settings$sites, collapse = " ")) else "",
                settings$dir_out))


# Run BiomeE per band ----
# one gridcell; unless the raw output is stored, keep of the daily output only what the
# postprocessing uses (annual maximum of leafC), so that a band of ~300 cells fits in memory
run_cell <- function(drivers_cell) {
  res <- runread_biomee_f(drivers = drivers_cell, makecheck = TRUE) |>
    unnest_wider(data, simplify = FALSE)
  if (!settings$save_raw && "output_daily_tile" %in% names(res)) {
    res$output_daily_tile <- purrr::map(res$output_daily_tile, \(daily) daily[, c("year", "leafC")])
  }
  res
}

sites_run <- character(0)
for (file_drivers in files_drivers) {
  file_out <- file.path(settings$dir_out, sub("^drivers_", "DBEN-output_", basename(file_drivers)))
  file_raw <- file.path(settings$dir_out, sub("^drivers_", "results_",     basename(file_drivers)))
  if (!settings$overwrite && file.exists(file_out) && file.mtime(file_out) > file.mtime(file_drivers)) {
    message("skipped (up to date): ", basename(file_out))
    next
  }
  t_start <- Sys.time()
  drivers_band <- readRDS(file_drivers)
  if (length(settings$sites) > 0) {
    drivers_band <- filter(drivers_band, sitename %in% settings$sites)
    if (nrow(drivers_band) == 0) next
  }

  t_read <- Sys.time()

  # one forked worker per cell, at most ncores at a time, each pinned to its own CPU of the job
  # (with mclapply(), the kernel could crowd all workers onto a few CPUs, see R/lapply_pinned.R)
  res_cells <- if (settings$pin_workers) {
    lapply_pinned(seq_len(nrow(drivers_band)), \(i) run_cell(drivers_band[i, ]), ncores = settings$ncores)
  } else {
    parallel::mclapply(seq_len(nrow(drivers_band)), \(i) run_cell(drivers_band[i, ]),
                       mc.cores = settings$ncores, mc.preschedule = FALSE)
  }
  t_cells <- Sys.time()
  failed <- purrr::map_lgl(res_cells, \(x) is.null(x) || inherits(x, "try-error"))
  if (any(failed)) {
    first_failed <- res_cells[[which(failed)[1]]]
    stop(sprintf("%s: %i of %i cells failed, e.g. %s: %s", basename(file_drivers), sum(failed), length(failed),
                 drivers_band$sitename[which(failed)[1]],
                 if (is.null(first_failed)) "no result (worker killed, out of memory?)" else as.character(first_failed)))
  }
  res_biomee <- dplyr::bind_rows(res_cells)
  rm(res_cells)

  # Derive D-BEN outputs for all gridcells of the band
  # (list of POOLS and FLUXES, one tibble per D-BEN variable, see R/postprocess_output_for_AI4PEX_DBEN.R)
  out_DBEN <- postprocess_output_for_AI4PEX_DBEN(res_biomee, drivers_band)

  # write to a temporary file first, so that an interrupted task leaves no truncated output
  if (settings$save_raw) {
    saveRDS(res_biomee, paste0(file_raw, ".tmp")); file.rename(paste0(file_raw, ".tmp"), file_raw)
  }
  saveRDS(out_DBEN, paste0(file_out, ".tmp")); file.rename(paste0(file_out, ".tmp"), file_out)

  # Plot selected cells (needs the full daily output, i.e. SAVE_RAW=1)
  if (settings$save_raw) {
    sites_plot <- if (identical(settings$plot_sites, "all")) res_biomee$sitename else
      intersect(settings$plot_sites, res_biomee$sitename)
    for (site in sites_plot) {
      plot_biomeEP_cell(
        res_cell    = filter(res_biomee, sitename == site),
        out_DBEN    = out_DBEN,
        spinupyears = drivers_band$params_siml[[match(site, drivers_band$sitename)]]$spinupyears,
        dir_plots   = file.path(settings$dir_out, "plots"),
        prefix      = settings$sim)
    }
  }

  sites_run <- c(sites_run, drivers_band$sitename)
  secs <- \(t0, t1) as.numeric(difftime(t1, t0, units = "secs"))
  message(sprintf("%s: %i cells in %.1f min (read %.0f s, cells %.1f min = %.1f cells/min, postprocess+write %.0f s)",
                  basename(file_out), nrow(drivers_band), secs(t_start, Sys.time()) / 60, secs(t_start, t_read),
                  secs(t_read, t_cells) / 60, nrow(drivers_band) / (secs(t_read, t_cells) / 60), secs(t_cells, Sys.time())))
  rm(drivers_band, res_biomee, out_DBEN)   # free this band's memory before the next band is read
  invisible(gc())
}

if (length(settings$sites) > 0 && !all(settings$sites %in% sites_run)) {
  warning("SITES not found in the driver bands between ", settings$lon_range[1], " and ", settings$lon_range[2],
          " deg E: ", paste(setdiff(settings$sites, sites_run), collapse = " "))
}
# -------------------------------------- -
