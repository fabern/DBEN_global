# Build rsofun BiomeEP drivers from the daily GCB2026 CRUJRA forcing, organised by longitude
# band like grsofun (https://github.com/geco-bern/grsofun):
#   Stage A  tidy_crujra_daily()          ~ grsofun::grsofun_tidy()
#            yearly netCDF (data-raw/proc_crujra_daily.sh) -> one RDS per longitude band:
#            <dir_out_tidy_climate>/crujra_daily_LON_+007.250.rds
#            tibble(lon, lat, data = list(tibble(datetime, temp, tmax, rain, patm, ppfd, wind, vpd)))
#   Stage B  build_drivers_biomee_byLON() ~ first half of grsofun::grsofun_run_byLON()
#            -> per DBEN simulation (D1, D2, D3) one RDS per longitude band with one row per
#               land gridcell, in the format of rsofun::biomee_p_model_drivers:
#            <dir_out_drivers>/D1/drivers_biomeEP_D1_LON_+007.250.rds   (see get_filnam_drivers())
#   Stage C  (analysis/02_run_simulations.R) runs rsofun::runread_biomee_f() per band file.
# Stage A is shared by all simulations; Stage B is run once per simulation.
# See README.md, section "Plan: daily BiomeEP forcing from GCB2026 CRUJRA".


#' Stage A: tidy the daily CRUJRA forcing into one RDS file per longitude band
#'
#' @param settings list with dir_in_crujra_daily, dir_out_tidy_climate, overwrite, ncores_max
#' @param ... passed to map2tidy::map2tidy(), e.g. filter_lon_between_degrees = c(7.2, 7.3)
#' @return data.frame from map2tidy with the written files and a status message per band
tidy_crujra_daily <- function(settings, ...){
  files <- list.files(settings$dir_in_crujra_daily,
                      pattern = "^crujra_daily\\.[0-9]{4}\\.nc$", full.names = TRUE)
  stopifnot(length(files) > 0)
  dir.create(settings$dir_out_tidy_climate, recursive = TRUE, showWarnings = FALSE)

  map2tidy::map2tidy(
    nclist     = files,
    varnam     = c("temp", "tmax", "rain", "patm", "ppfd", "wind", "vpd"),
    lonnam     = "lon",
    latnam     = "lat",
    timenam    = "time",
    do_chunks  = TRUE,                     # one output file per longitude band
    outdir     = settings$dir_out_tidy_climate,
    fileprefix = "crujra_daily",
    overwrite  = settings$overwrite,
    ncores     = settings$ncores_max,
    ...
  )
}


#' All longitude-band suffixes of the 0.5 deg grid, e.g. "_LON_+007.250"
get_LON_strings <- function(settings){
  df_lon_index <- map2tidy::get_df_lon_index(settings$grid)
  map2tidy::get_file_suffix(ilon = df_lon_index$lon_index, df_lon_index = df_lon_index)
}


#' Path of the drivers file of one simulation and one longitude band
#'
#' @param settings list with dir_out_drivers
#' @param sim DBEN simulation id, e.g. "D1"
#' @param LON_string band suffix as produced by map2tidy, e.g. "_LON_+007.250"
#' @return e.g. "<dir_out_drivers>/D1/drivers_biomeEP_D1_LON_+007.250.rds"
get_filnam_drivers <- function(settings, sim, LON_string){
  file.path(settings$dir_out_drivers, sim, paste0("drivers_biomeEP_", sim, LON_string, ".rds"))
}


#' Stage B: build the rsofun BiomeEP drivers of one simulation for all land cells of one
#' longitude band
#'
#' @param LON_string band suffix as produced by map2tidy, e.g. "_LON_+007.250"
#' @param sim DBEN simulation id ("D1", "D2", "D3"), used in the output path
#' @param settings list with dir_out_tidy_climate, file_in_co2,
#'                 dir_out_drivers, overwrite
#' @param drivers_sim named list of the tibbles of this simulation, shared by all cells:
#'                 params_siml, params_tile, params_species, init_cohort, init_soil
#' @param cells optional tibble(lon, lat) restricting the band to these gridcells
#'              (e.g. the benchmark cells); NULL keeps all land cells
#' @return path of the written drivers file (NA if the band has no land cells)
build_drivers_biomee_byLON <- function(LON_string, sim, settings, drivers_sim, cells = NULL){

  filnam_out <- get_filnam_drivers(settings, sim, LON_string)
  if (!settings$overwrite && file.exists(filnam_out)) return(filnam_out)
  dir.create(dirname(filnam_out), recursive = TRUE, showWarnings = FALSE)

  # climate (land cells only: map2tidy drops the cells that are missing in CRUJRA)
  filnam_clim <- file.path(settings$dir_out_tidy_climate, paste0("crujra_daily", LON_string, ".rds"))
  if (!file.exists(filnam_clim)) stop("File does not exist: ", filnam_clim)
  df <- readr::read_rds(filnam_clim)
  if (!is.null(cells)) df <- dplyr::semi_join(df, cells, by = c("lon", "lat"))
  if (nrow(df) == 0) return(NA_character_)

  # elevation: rsofun requires site_info$elv, but BiomeE only stores it and never uses it
  # (air pressure comes from the forcing column patm). Tested with rsofun 722d0c5: elv = NA
  # gives output identical to the real elevation.
  df <- dplyr::mutate(df, elv = NA_real_)

  # annual global CO2 (ppm), joined by year
  df_co2 <- utils::read.table(settings$file_in_co2, col.names = c("year", "co2"))
  #TODO: are we cropping CO2 at year 1900 or are we using older CO2?
  
  # TODO: D2: add the LUH2 land-use forcing per gridcell (and D3: clearcut in 1950) here,
  #       depending on `sim` and on extra elements of drivers_sim.

  df |>
    dplyr::mutate(
      sitename = paste0("grid", LON_string, sprintf("_LAT_%+08.3f", lat)),
      forcing  = purrr::map(data, \(d) d |>
        dplyr::mutate(date = as.Date(substr(datetime, 1, 10)),   # time of day is irrelevant
                      year = as.integer(format(date, "%Y"))) |>
        dplyr::arrange(date) |>
        dplyr::left_join(df_co2, by = "year") |>
        dplyr::transmute(date, hod = 11.5, temp, tmax, rain, vpd, ppfd, patm, wind, co2)),
      site_info = purrr::pmap(list(lon, lat, elv), \(lon, lat, elv) dplyr::tibble(lon, lat, elv))
    ) |>
    dplyr::mutate(
      params_siml    = list(dplyr::as_tibble(drivers_sim$params_siml)),
      params_tile    = list(dplyr::as_tibble(drivers_sim$params_tile)),
      params_species = list(dplyr::as_tibble(drivers_sim$params_species)),
      init_cohort    = list(dplyr::as_tibble(drivers_sim$init_cohort)),
      init_soil      = list(dplyr::as_tibble(drivers_sim$init_soil))
    ) |>
    dplyr::select(sitename, site_info, params_siml, params_tile, params_species,
                  init_cohort, init_soil, forcing) |>
    readr::write_rds(filnam_out, compress = "xz")

  filnam_out
}
