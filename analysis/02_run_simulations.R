# This script runs the BiomeEP for the prepared input drivers
# for each gridcell
# Output of this script is similar to `error <- grsofun_run(par, settings)` but using GCB2026 data
#
# Batch mode (analysis/02_run_simulations.sh, one SLURM array task per longitude chunk, see analysis/main.sh):
#   Rscript analysis/02_run_simulations.R <sim> <lon_min> <lon_max>
# runs all driver bands data/drivers_biomeEP/<sim>/drivers_biomeEP_<sim>_LON_*.rds with band centre in
# [lon_min, lon_max] (the cells of a band in parallel, on SLURM_CPUS_PER_TASK cores) and writes per band
#   data/outputs_biomeEP/<sim>/DBEN-output_biomeEP_<sim>_LON_*.rds  (D-BEN outputs, merged to netCDF in step 03)
#   data/outputs_biomeEP/<sim>/results_biomeEP_<sim>_LON_*.rds      (raw rsofun output, only with SAVE_RAW=1)
# Bands whose D-BEN output is newer than their drivers are skipped (OVERWRITE=1 reruns them), so failed
# array tasks can simply be resubmitted.
# Without arguments (interactively) it runs and plots the test case further below.


# NOTE: if on RStudio Server on UBELIX renv does not load the correct environment, manually run: renv::load()
library(tidyverse)
library(rsofun)
source(here::here("R/postprocess_output_for_AI4PEX_DBEN.R")) # This is the output postprocessing function

args_cli <- commandArgs(trailingOnly = TRUE)   # optional: <sim> <lon_min> <lon_max>
stopifnot(length(args_cli) %in% c(0, 3))

# Batch mode: run all bands of a longitude range ----
if (length(args_cli) == 3) {
  settings <- list(
    sim         = args_cli[1],
    lon_range   = as.numeric(args_cli[2:3]),
    dir_drivers = here::here("data", "drivers_biomeEP", args_cli[1]),
    dir_out     = here::here("data", "outputs_biomeEP", args_cli[1]),
    overwrite   = Sys.getenv("OVERWRITE", "0") == "1",
    save_raw    = Sys.getenv("SAVE_RAW", "0") == "1",  # raw output is ~5 MB per cell (~300 GB globally)
    ncores      = max(as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", 1)), 1)
  )
  dir.create(settings$dir_out, recursive = TRUE, showWarnings = FALSE)

  files_drivers <- list.files(settings$dir_drivers, full.names = TRUE,
                              pattern = paste0("^drivers_biomeEP_", settings$sim, "_LON_.*\\.rds$"))
  lon_of_file   <- as.numeric(sub(".*_LON_([-+0-9.]+)\\.rds$", "\\1", basename(files_drivers)))
  files_drivers <- files_drivers[lon_of_file >= settings$lon_range[1] & lon_of_file <= settings$lon_range[2]]
  message(sprintf("%s: %i driver bands between %g and %g deg E, %i cores",
                  settings$sim, length(files_drivers), settings$lon_range[1], settings$lon_range[2], settings$ncores))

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

  for (file_drivers in files_drivers) {
    file_out <- file.path(settings$dir_out, sub("^drivers_", "DBEN-output_", basename(file_drivers)))
    file_raw <- file.path(settings$dir_out, sub("^drivers_", "results_",     basename(file_drivers)))
    if (!settings$overwrite && file.exists(file_out) && file.mtime(file_out) > file.mtime(file_drivers)) {
      message("skipped (up to date): ", basename(file_out))
      next
    }
    t_start <- Sys.time()
    drivers_band <- readRDS(file_drivers)

    res_cells <- parallel::mclapply(seq_len(nrow(drivers_band)), \(i) run_cell(drivers_band[i, ]),
                                    mc.cores = settings$ncores, mc.preschedule = FALSE)
    failed <- purrr::map_lgl(res_cells, \(x) is.null(x) || inherits(x, "try-error"))
    if (any(failed)) {
      first_failed <- res_cells[[which(failed)[1]]]
      stop(sprintf("%s: %i of %i cells failed, e.g. %s: %s", basename(file_drivers), sum(failed), length(failed),
                   drivers_band$sitename[which(failed)[1]],
                   if (is.null(first_failed)) "no result (worker killed, out of memory?)" else as.character(first_failed)))
    }
    res_biomee <- dplyr::bind_rows(res_cells)
    rm(res_cells)

    # write to a temporary file first, so that an interrupted task leaves no truncated output
    if (settings$save_raw) {
      saveRDS(res_biomee, paste0(file_raw, ".tmp")); file.rename(paste0(file_raw, ".tmp"), file_raw)
    }
    out_DBEN <- postprocess_output_for_AI4PEX_DBEN(res_biomee, drivers_band)
    saveRDS(out_DBEN, paste0(file_out, ".tmp")); file.rename(paste0(file_out, ".tmp"), file_out)

    message(sprintf("%s: %i cells in %.1f min", basename(file_out), nrow(drivers_band),
                    as.numeric(difftime(Sys.time(), t_start, units = "mins"))))
    rm(drivers_band, res_biomee, out_DBEN); invisible(gc())
  }
  quit(save = "no", status = 0)
}

# Interactive test case: run BiomeE ----
drivers_path <- file.path("data/drivers_biomeEP/D1/drivers_biomeEP_D1_LON_+007.750.rds")
out_path     <- file.path("data/outputs_biomeEP/D1/")
raw_output_RDS   <- file.path(out_path, gsub("drivers","results",basename(drivers_path)))
DBEN_output_RDS  <- file.path(out_path, gsub("drivers","DBEN-output",basename(drivers_path)))

out_path <- file.path("data/outputs_biomeEP/D1/")
dir.create(out_path, recursive = TRUE, showWarnings = FALSE)

# drivers_path <- file.path("pgm-out-2026-12-04__tpwp_", "drivers_biomeEP_CRUonly.RDS")
# out_path <- file.path(dirname(drivers_path), "02_run_simulations"); dir.create(out_path, showWarnings = FALSE)


drivers_biomeEP <- readRDS(drivers_path)


# TEST CASE:
# Bern: 46.961148490577216, 7.408135256389391
drivers_biomeEP <- drivers_biomeEP |> 
  filter(sitename == "grid_LON_+007.750_LAT_+046.750")

drivers_biomeEP$params_tile[[1]]$f_initialBSW <- 0.2 # TODO: temporary fix until drivers are re-generated
# TODO: later run: sbatch analysis/01_prepare_drivers.sh

if (FALSE) {
  res_biomee_PRECURSOR <- runread_biomee_f(drivers = drivers_biomeEP, makecheck = TRUE)
  res_biomee <- res_biomee_PRECURSOR |> unnest_wider(data, simplify = FALSE)
  rm(res_biomee_PRECURSOR)
  saveRDS(res_biomee, raw_output_RDS)
} else {
  res_biomee <- readRDS(raw_output_RDS)
}

# Derive D-BEN outputs for all gridcells of the band ----
# (list of POOLS and FLUXES, one tibble per D-BEN variable, see R/postprocess_output_for_AI4PEX_DBEN.R)
# The per-band files are merged into one NetCDF per variable in step 03 (see README.md).
out_DBEN <- postprocess_output_for_AI4PEX_DBEN(res_biomee, drivers_biomeEP)
saveRDS(out_DBEN, DBEN_output_RDS)

# Plot BiomeE outputs ----
site_iter <- 1
# for (site_iter in seq_along(res_biomee$sitename)){
  
  curr_site_res <- res_biomee[site_iter,]
  curr_site_drv <- drivers_biomeEP[site_iter,]
  
  site_iter_name <- res_biomee$sitename[site_iter]
  print(site_iter_name)
  
  # plot spinup
  spinup_date <- lubridate::make_date(year = curr_site_drv$params_siml[[1]]$spinupyears)
  plot1_annual <- curr_site_res$output_annual_tile[[1]] |> tibble() |>
    mutate(date = lubridate::make_date(year = year)) |>             # TODO: homogenize Transp to Trsp, ...
    select(date, year, CAI, LAI, Density, DBH, DBH12, NPP, GPP, Rh, Transp, Evap, plantC) |>
    tidyr::pivot_longer(!c(date, year)) |>
    ggplot(aes(x = date, y=value, color = name)) +
    geom_line() + facet_grid(name~., scales = "free_y") + theme_bw() 
  plot0_spinup <- plot1_annual + 
    geom_vline(xintercept = spinup_date, color = "red", linetype="dashed") +
      annotate(geom="text", x = spinup_date, y=Inf, label="spinup", angle = 90, hjust=1,vjust=-0.2,color = "red")
  
  # plot annual output
  plot1_sim <- plot1_annual + lims(x = c(spinup_date, NA))
  
  # plot daily output
  plot2_daily <- curr_site_res$output_daily_tile[[1]] |> tibble() |>
    mutate(date = lubridate::make_date(year = year) + lubridate::days(doy - 1)) |>
    select(date, year, doy, Tk, Prcp, SoilWater, Transp, Evap, Runoff, LAI, GPP, NSC, leafC, rootC, sapwoodC, heartwoodC, fastSOM, slowSOM) |>
    tidyr::pivot_longer(!c(date, year, doy)) |>
    ggplot(aes(x = date, y=value, color = name)) +
    geom_line() + facet_grid(name~., scales = "free_y") + theme_bw()
  
  
  # store plots
  ggsave(
    plot0_spinup, width = 3200, height = 2400, units = "px",
    filename = file.path(
      out_path, 
      paste0(basename(raw_output_RDS),"_",site_iter,"_",site_iter_name,"_plot0_spinup.png")))
  
  ggsave(
    plot1_sim, width = 3200, height = 2400, units = "px",
    filename = file.path(
      out_path, 
      paste0(basename(raw_output_RDS),"_",site_iter,"_",site_iter_name,"_plot1_ann_sim.png")))
  
  ggsave(
    plot2_daily, width = 3200, height = 2400, units = "px",
    filename = file.path(
      out_path, 
      paste0(basename(raw_output_RDS),"_",site_iter,"_",site_iter_name,"_plot2_daily_sim.png")))
  

  
  # Plot D-BEN outputs of this gridcell ----
  out_DBEN_site <- purrr::map(out_DBEN, \(vars) purrr::map(vars, \(df) filter(df, sitename == site_iter_name)))

  # plot the crucial (priority 3) size-class outputs, averaged over 1996-2025
  plot3_DBEN_size <- c(out_DBEN_site$POOLS[c("nstem_size", "cwood_size")],
                       out_DBEN_site$FLUXES[c("WBgrowth_size", "cmort", "stemmort")]) |>
    purrr::imap(\(df, name) df |>
                  filter(year >= 1996) |>
                  group_by(sizeclass) |>
                  summarise(value = mean(.data[[name]])) |>
                  mutate(name = paste0(name, "\n(", attr(df, "units"), ")"))) |>
    bind_rows() |>
    ggplot(aes(x = sizeclass, y = value)) +
    geom_col() + facet_grid(name ~ ., scales = "free_y") + theme_bw() +
    theme(axis.text.x = element_text(angle = 90)) + labs(x = "DBH size class (cm)", y = "mean 1996-2025")

  # plot time series of the outputs by PFT
  plot3_DBEN_pft <- out_DBEN_site$FLUXES[c("gpp", "BAgrowth", "WBgrowth")] |>
    purrr::imap(\(df, name) df |>
                  select(year, pft, value = all_of(name)) |>
                  mutate(name = paste0(name, "\n(", attr(df, "units"), ")"))) |>
    bind_rows() |>
    ggplot(aes(x = year, y = value, color = as.factor(pft))) +
    geom_line() + facet_grid(name ~ ., scales = "free_y") + theme_bw() +
    labs(x = "year", y = NULL, color = "PFT")

  # time series on top of the size-class distributions
  plot3_DBEN <- patchwork::wrap_plots(plot3_DBEN_pft, plot3_DBEN_size, ncol = 1, heights = c(3, 5))

  ggsave(
    plot3_DBEN, width = 2400, height = 3600, units = "px",
    filename = file.path(
      out_path,
      paste0(basename(raw_output_RDS),"_",site_iter,"_",site_iter_name,"_plot3_DBEN_size.png")))
# }
# -------------------------------------- -
  
  
