# This script reads in the downloaded forcing (GCB2026) and derives
# for each gridcell an input driver
# Structure follows grsofun (https://github.com/geco-bern/grsofun), organised by longitude band:
#   Stage A (Task 0.1): tidy_crujra_daily()          ~ grsofun::grsofun_tidy()
#   Stage B (Task 0.3): build_drivers_biomee_byLON() ~ first half of grsofun::grsofun_run_byLON()
#   output: <dir_out_drivers>/<sim>/drivers_biomeEP_<sim>_LON_+007.250.rds, one row per land gridcell,
#           for each DBEN simulation <sim> in settings$simulations (D1): sitename, site_info and forcing only.
#           Step 02 (analysis/02_run_simulations.R) adds the parameters (R/params_biomeEP.R) and derives the
#           drivers of D2 and D3 from those of D1 (R/prepare_BiomeEP_drivers_LULUC.R)
# Functions are in R/prepare_BiomeEP_drivers.R; inputs come from data-raw/proc_crujra_daily.sh
# Run on UBELIX as SLURM array over longitude chunks: sbatch analysis/01_prepare_drivers.sh
# or for a longitude range:                          Rscript analysis/01_prepare_drivers.R 7.2 7.3
 
# Simulation D1. Mature forest.
# •	Spin-up your model to equilibrium in 1900 following the most appropriate method for your model. 
#     (FABIAN: recycle climate mean and variability from the early decades of the 20th century (i.e. 1901-1920).)
# •	Simulate 1901-2025.
# •	Simulate natural vegetation only i.e. your best estimate of what a mature forest is at each grid 
#   cell (also in terms of PFT-composition). This includes deciding by yourselves on how disturbances 
#   are represented (but please report). Consider that the benchmarking observations for this 
#   simulation do not include the impacts of stand-replacing disturbances.
# •	No land mask required. Simulations can either be on pre-industrial forest area or over all land 
#   area (i.e. potential natural vegetation).

# Simulation D2. Best representation of current forest
# •	Spin-up your model to equilibrium in 1900 following the most appropriate method for your model. 
# •	Simulate 1901-2025.
# •	Force land-use change with LUH2, as provided by TRENDY. You may apply land-use change prior to 
#   1901 if you deem this appropriate for your model.
# •	Make your own decisions how best to implement the LUH2 forcing to give your best estimate of 
#   the impact of land-use change and management (including forest harvest if applicable in your 
#   model). We do not mandate how you should include these aspects as this is very model specific. 
#   Consider that the benchmarking observations for this simulation include the impacts of 
#   disturbance and management legacies, as well as harvest on the forests.

# Simulation D3. Regrowth
# •	Spin-up your model to 1950 following the most appropriate method for your model. 
# •	In 1950 kill all trees and allow the forest to regrow from bare ground for 75 years up to 2025.
# •	You may choose whether to apply natural vegetation or the vegetation mix currently found at that 
#   location on the globe, depending on your preference for benchmarking. The observations likely 
#   reflect the vegetation mix currently found at the location.
# •	Regrowth should be undisturbed. I.e. no harvesting and no major disturbances that would reset 
#   the stand age to zero (if that is relevant in your model).

# Simulation D4. Best representation of current forest with initialisation.
# •	This simulation is entirely OPTIONAL.
# •	Carry out simulation D2 but with an additional initialisation step to better represent the actual
#   structure of the real forest.
# •	Initialisation may take the form of forcing the model to hit forest height products (e.g. 
#   GEDI/ICESAT2), initialising forest stand age, or other process as suitable for your model.


          # TODO: discuss CO2 during spinup
          #    real, parameter :: CO2_Hist(CO2Yrs) = & ! CO2 concentration 1700~2024, ppm
                  # https://github.com/wengensheng/BiomeESS/blob/c62a7599c520bd2554c24799dd13b9e3ad0fd0b0/src/datatypes.F90#L93    
                  # ! 1,     2,     3,     4,     5,     6,     7,     8,     9,     10
                  # (/276.59,276.62,276.65,276.67,276.70,276.72,276.75,276.78,276.80,276.83,  &
                  #     276.86,276.89,276.92,276.95,276.98,277.02,277.05,277.09,277.13,277.17,  &
                  #     277.21,277.25,277.30,277.35,277.40,277.45,277.50,277.54,277.58,277.62,  &
                  #     277.64,277.66,277.66,277.65,277.63,277.59,277.54,277.49,277.42,277.35,  &
                  #     277.28,277.22,277.15,277.09,277.03,276.98,276.93,276.89,276.85,276.81,  &
                  #     276.78,276.74,276.71,276.68,276.65,276.63,276.61,276.59,276.58,276.58,  &
                  #     276.58,276.60,276.62,276.66,276.70,276.76,276.83,276.91,276.99,277.09,  &
                  #     277.19,277.29,277.40,277.51,277.63,277.73,277.86,277.98,278.11,278.24,  &
                  #     278.39,278.54,278.72,278.90,279.10,279.30,279.52,279.74,279.97,280.20,  &
                  #     280.44,280.67,280.90,281.13,281.35,281.57,281.78,281.98,282.18,282.37,  &
                  #     282.54,282.71,282.86,283.01,283.14,283.27,283.38,283.49,283.57,283.65,  &
                  #     283.71,283.76,283.79,283.81,283.81,283.80,283.77,283.73,283.69,283.64,  &
                  #     283.60,283.55,283.51,283.48,283.46,283.46,283.47,283.50,283.53,283.58,  &
                  #     283.64,283.70,283.76,283.84,283.92,284.01,284.11,284.23,284.37,284.53,  &
                  #     284.71,284.92,285.14,285.36,285.58,285.79,285.98,286.14,286.28,286.39,  &
                  #     286.46,286.51,286.52,286.52,286.49,286.46,286.44,286.41,286.40,286.40,  &
                  #     286.42,286.45,286.51,286.59,286.71,286.85,287.02,287.21,287.42,287.64,  &
                  #     287.87,288.11,288.34,288.56,288.77,288.97,289.16,289.35,289.56,289.77,  &
                  #     290.00,290.25,290.51,290.80,291.13,291.48,291.86,292.25,292.65,293.05,  &
                  #     293.46,293.86,294.25,294.62,294.98,295.31,295.60,295.86,296.11,296.34,  &
                  #     296.57,296.80,297.04,297.29,297.57,297.87,298.17,298.49,298.82,299.15,  &
                  #     299.49,299.84,300.20,300.58,300.97,301.36,301.76,302.16,302.55,302.92,  &
                  #     303.28,303.63,303.97,304.32,304.66,305.01,305.37,305.73,306.10,306.47,  &
                  #     306.84,307.21,307.58,307.96,308.32,308.69,309.04,309.38,309.70,310.01,  &
                  #     310.27,310.50,310.68,310.82,310.93,311.03,311.12,311.24,311.36,311.52,  &
                  #     311.71,311.92,312.16,312.44,312.75,313.10,313.48,313.93,314.69,315.47,  &
                  #     316.38,317.09,317.88,318.40,319.00,319.40,320.71,321.50,322.35,323.90,  &
                  #     324.94,325.55,326.67,328.87,329.36,330.25,331.13,332.73,334.58,335.81,  &
                  #     337.80,339.31,340.54,342.11,343.64,345.15,346.43,348.25,350.45,352.08,  &
                  #     353.27,354.56,355.50,356.27,357.78,359.71,361.39,362.70,365.44,367.26,  &
                  #     368.42,370.02,372.15,374.62,376.33,378.45,380.51,382.53,384.42,386.05,  &
                  #     388.23,390.03,392.13,394.88,396.94,399.24,402.52,404.71,406.94,409.63,  &
                  #     414.21,416.41,418.53,421.08,424.61/)
          
          # TODO: discuss neglect of N deposition with BENI (currently not)
          # TODO: discuss use of no disturbances. 
          # TODO: discuss potential for LUC (Simulation 2) now available in BiomeEP
          # TODO: discuss activation soil feedback??

          # TODO: discuss with BENI: different PFT (and their parameters)
          # TODO: next steps: improve PFT definitions for global simulation: 
          #         what categories do we need? 
          #         can we use something from: wengensheng/BiomESS/src/model_utils.F90
          #         https://github.com/wengensheng/BiomeESS/blob/89b3c227da15a758c9d82c1a418d7393eaa66f19/src/model_utils.F90#L295
          #         That specifies for: ! Eight PFTs: 0: C4G, 1: C3G, 2: TrE, 3: TrD, 4: TmE, 5: TmD, 6: Nfx, 7: DeS
          #                             ! Weng, 09/06/2025
          #                               PFTnames = ['C4 grass',\
          #                                           'C3 grass',\
          #                                           'Tropical evergreen',\
          #                                           'Tropical deciduous',\
          #                                           'Temperate evergreen',\
          #                                           'Cold deciduous',\
          #                                           'Nitrogen fixers',\
          #                                           'Desert shrubs']
          
          # TODO: next steps: improve initialization of initial cohorts



# library(renv)
# renv::install("geco-bern/rsofun@09309804599fae04f43dd4a6d9d6c6e616123054")   # branch DBEN_global_with_bioclimatic_limits (renv.lock)
rm(list=ls())

library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(here)
library(tictoc)

library(dbplyr)
library(ggplot2)
library(DBI)

library(rsofun)
library(map2tidy)

source(here::here("R/prepare_BiomeEP_drivers.R"))

# Settings (paths and grid), same role as `settings` in grsofun
args_cli <- commandArgs(trailingOnly = TRUE)   # optional: <lon_min> <lon_max>
stopifnot(length(args_cli) %in% c(0, 2))
dir_gcb <-"/storage/capacity/occr_geco/data_2/archive_restricted/GCB2026_inputs"
settings <- list(
  # v2: with vpd_day (data-raw/proc_crujra_daily.sh); the first version (crujra3_daily_BiomeEP_for_DBEN) has no vpd_day
  dir_in_crujra_daily  = file.path(dir_gcb, "crujra3_daily_BiomeEP_for_DBEN_v2"),        # crujra_daily.<year>.nc
  dir_out_tidy_climate = file.path(dir_gcb, "crujra3_daily_BiomeEP_for_DBEN_v2", "tidy"), # crujra_daily_LON_*.rds
  file_in_co2          = file.path(dir_gcb, "CO2field", "global_co2_ann_1700_2025.txt"),
  dir_out_drivers      = here::here("data", "drivers_biomeEP"),     # <sim>/drivers_biomeEP_<sim>_LON_*.rds (gitignored, ~60 GB globally per simulation)
  simulations          = c("D1"),    # DBEN simulations to build drivers for (D2 and D3 are derived from D1 in step 02)
  grid = list(lon_start = -179.75, dlon = 0.5, len_ilon = 720,
              lat_start = -89.75,  dlat = 0.5, len_ilat = 360),
  # longitudes to process (inclusive): from the command line (analysis/01_prepare_drivers.sh
  # splits c(-180, 180) into one chunk per SLURM array task), else the prototype band (Bern)
  lon_range  = if (length(args_cli) == 2) as.numeric(args_cli) else c(7.2, 7.3),
  overwrite  = TRUE,
  ncores_max = max(as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", 2)) - 1, 1)
)


# Task 0: Create BiomeE driver -------------------------------------
## Task 0.1: Stage A: tidy daily CRUJRA forcing by longitude band ----
# Reads data-raw/proc_crujra_daily.sh output (crujra_daily.<year>.nc, 1901-2025, already in rsofun
# units) and writes one RDS per longitude band:
#   tibble(lon, lat, data = list(tibble(datetime, temp, tmax, rain, patm, ppfd, wind, vpd, vpd_day)))
# Existing band files are kept unless settings$overwrite.
# Retried: map2tidy's worker R sessions (multidplyr/callr) time out after 15 s when many array
# tasks start at once on the same node. Band files already written are skipped on retry.
for (attempt in 1:3) {
  res_tidy <- tryCatch(
    tidy_crujra_daily(settings, filter_lon_between_degrees = settings$lon_range),
    error = \(e) e)
  if (!inherits(res_tidy, "error")) break
  message("Stage A attempt ", attempt, " failed: ", conditionMessage(res_tidy))
  if (attempt == 3) stop(res_tidy)
  Sys.sleep(runif(1, 60, 180))   # random wait, so that failed tasks do not restart together
}



## -------------------------------------- -

## Task 0.2: Define other inputs for BiomeE driver ----

# Define default model parameters, soil data, etc., [assume them to be common across all 9 sites]:

# # an example of a Biomee driver objects is given by:
# df_example_driver <- readRDS("data/DBEN_CRU_biomee_drivers_data_PROFOUNDsites.rds") |>
#   select(sitename, forcing, site_info, params_siml, params_tile, params_species, init_cohort, init_soil)
# # or by:
# rsofun::biomee_p_model_drivers


### Task 0.2.1: site_info ----
# site_info (lon, lat, elv) is built per gridcell in Stage B (Task 0.3).
# The benchmark data are on the same 0.5 deg cell centres; use them to optionally restrict the
# drivers to benchmark cells (cells = NULL keeps all land cells of a band).
# df_benchmark <- readr::read_csv("data-raw/email_2026-04-01_18h05/Benchmarking_data/TreeMort_D1_3_V1.csv")
# df_benchmark |> group_by(Lat,Lon, country) |> summarise(n())
# cells_benchmark <- df_benchmark |> distinct(lon = Lon, lat = Lat)

### Task 0.2.2-0.2.6: params_siml, params_tile, params_species, init_cohort, init_soil ----
# All parameters and the initial state are defined in R/params_biomeEP.R. They are not stored in the driver
# files: step 02 adds them (set_params_biomee()), so changing them needs no rebuild here.
## -------------------------------------- -



## Task 0.3: Stage B: build rsofun drivers per simulation and longitude band ----
# Per simulation one RDS per band (get_filnam_drivers():
# <dir_out_drivers>/D1/drivers_biomeEP_D1_LON_+007.250.rds), one row per land gridcell, with the columns of
# rsofun::biomee_p_model_drivers that depend on the gridcell:
#   sitename (grid_LON_+007.250_LAT_+046.750), site_info (lon, lat, elv),
#   forcing (date, hod, temp, tmax, rain, vpd, vpd_day, ppfd, patm, wind, co2)
# The parameters (params_siml, params_tile, params_species, init_cohort, init_soil) are added in step 02 from
# R/params_biomeEP.R: rebuild the drivers only after changing the forcing.

LON_strings <- get_LON_strings(settings)
lon_of_band <- as.numeric(sub("_LON_", "", LON_strings))
LON_strings <- LON_strings[lon_of_band >= settings$lon_range[1] & lon_of_band <= settings$lon_range[2]]

files_drivers <- lapply(setNames(nm = settings$simulations), \(sim)
  parallel::mclapply(
    LON_strings,
    \(LON) build_drivers_biomee_byLON(LON, sim, settings, cells = NULL), # or cells = cells_benchmark
    mc.cores = settings$ncores_max) |>
    unlist())

# e.g. inspect one band of D1, with the parameters of step 02:
# source(here::here("R/params_biomeEP.R")); drivers_biomee <- set_params_biomee(readr::read_rds(files_drivers$D1[1]))
        
# TODO: if we extract a forcing period that is shorter than the recycle period,
#       we get no error from biomee, but get NA as output. #TODO: make issue out of this

# From documentation: ?rsofun::biomee_gs_leuning_drivers:
# ppfd                   -    Photosynthetic photon flux density (mol s-1 m-2)
# tair                   -    Air temperature (deg C)
# vpd                    -    Vapor pressure deficit (Pa)
# rain                   -    Precipitation (kgH2O m-2 s-1 == mm s-1)
# wind                   -    Wind velocity (m s-1)
# pair                   -    Atmospheric pressure (pa)
# co2                    -    CO2 atmospheric concentration (ppm)
## -------------------------------------- -
        
        
