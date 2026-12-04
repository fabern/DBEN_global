# This script runs the BiomeEP for the prepared input drivers
# for each gridcell
# Output of this script is similar to `error <- grsofun_run(par, settings)` but using GCB2026 data


# NOTE: if on RStudio Server on UBELIX renv does not load the correct environment, manually run: renv::load()
library(tidyverse)
library(rsofun)
source(here::here("R/prepare_BiomeEP_output.R")) # This is the output postprocessing function

# Run BiomeE ----
drivers_path <- file.path("pgm-out-2026-12-04__tpwp_", "drivers_biomee_CRUonly.RDS")
out_dir <- dirname(drivers_path)
out_dir02 <- file.path(out_dir, "02_run_simulations"); dir.create(out_dir02, showWarnings = FALSE)

drivers_biomee <- readRDS(drivers_path)

if (FALSE) {
  res_biomee_PRECURSOR <- runread_biomee_f(drivers = drivers_biomee, makecheck = TRUE)
  res_biomee <- res_biomee_PRECURSOR |> unnest_wider(data, simplify = FALSE)
  saveRDS(res_biomee, "res_biomee.RDS")
} else {
  res_biomee <- readRDS("res_biomee.RDS")
}

# Plot BiomeE outputs ----
# site_iter <- 1
for (site_iter in seq_along(res_biomee$sitename)){
  site_iter_name <- res_biomee$sitename[site_iter]
  print(site_iter_name)

  plot1_biomee <- res_biomee$output_daily_tile[[site_iter]] |> tibble() |>
    mutate(date = lubridate::make_date(year = year) + lubridate::days(doy - 1)) |>
    select(date, year, doy, Tk, Prcp, SoilWater, Transp, Evap, Runoff, LAI, GPP, NSC, leafC, rootC, sapwoodC, heartwoodC, fastSOM, slowSOM) |>
    tidyr::pivot_longer(!c(date, year, doy)) |>
    ggplot(aes(x = date, y=value, color = name)) +
    geom_line() + facet_grid(name~., scales = "free_y") + theme_bw()
  plot2_biomee <- res_biomee$output_annual_tile[[site_iter]] |> tibble() |>
    mutate(date = lubridate::make_date(year = year)) |>             # TODO: homogenize Transp to Trsp, ...
    select(date, year, CAI, LAI, Density, DBH, DBH12, NPP, GPP, Rh, Transp, Evap, plantC) |>
    tidyr::pivot_longer(!c(date, year)) |>
    ggplot(aes(x = date, y=value, color = name)) +
    geom_line() + facet_grid(name~., scales = "free_y") + theme_bw()
  ggsave(
    plot1_biomee,width = 3200, height = 2400, units = "px",
    filename = file.path(
      out_dir02, 
      paste0("DBEN_CRU_biomee_drivers_result1_DBENsites_",site_iter,"_",site_iter_name,".png")))
  ggsave(
    plot2_biomee,width = 3200, height = 2400, units = "px",
    filename = file.path(
      out_dir02, 
      paste0("DBEN_CRU_biomee_drivers_result2_DBENsites_",site_iter,"_",site_iter_name,".png")))
  
  # Derive BiomeE outputs ----
  
}
# -------------------------------------- -
