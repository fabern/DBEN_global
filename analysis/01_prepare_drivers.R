# This script reads in the downloaded forcing (GCB2026) and derives
# for each gridcell an input driver
# Structure follows grsofun (https://github.com/geco-bern/grsofun), organised by longitude band:
#   Stage A (Task 0.1): tidy_crujra_daily()          ~ grsofun::grsofun_tidy()
#   Stage B (Task 0.3): build_drivers_biomee_byLON() ~ first half of grsofun::grsofun_run_byLON()
#   output: <dir_out_drivers>/<sim>/drivers_biomeEP_<sim>_LON_+007.250.rds, one row per land gridcell,
#           for each DBEN simulation <sim> in settings$simulations (D1). The drivers of D2 and D3 are derived
#           from those of D1 in step 02 (analysis/02_run_simulations.R, R/prepare_BiomeEP_drivers_LULUC.R)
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
# renv::install("geco-bern/rsofun@722d0c5babe7a46943af0f00fe28334725851eef")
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
  dir_in_crujra_daily  = file.path(dir_gcb, "crujra3_daily_BiomeEP_for_DBEN"),        # crujra_daily.<year>.nc
  dir_out_tidy_climate = file.path(dir_gcb, "crujra3_daily_BiomeEP_for_DBEN", "tidy"), # crujra_daily_LON_*.rds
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
#   tibble(lon, lat, data = list(tibble(datetime, temp, tmax, rain, patm, ppfd, wind, vpd)))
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

### Task 0.2.2: params_siml ----
# Simulation-specific (spin-up and simulated period): one object per simulation, see Task 0.3.
# D1: spin-up recycling 1901-1920, then transient 1901-2025.
params_siml_D1 <- list(                                        # From documentation: ?rsofun::biomee_gs_leuning_drivers:
  spinupyears           = 1901,                                # spinupyears            -    Number of spin-up years. Set to 0 for no spinup.
  recycle               = 20,                                  # recycle                -    Number of first N years of forcing data.frame that are recycled for spin-up.
  firstyeartrend        = 1901,                                # firstyeartrend         -    Year of first transient year (AD) (optional). Is only used to set years in output data frames. Defaults to 0 if not provided.
  nyeartrend            = 125,                                 # nyeartrend             -    Number of transient years (optional). Determines the length of simulation output after spin-up. Defaults to number of years contained in the forcing data. (If longer than forcing data, last year of forcing is repeated until the end (spin-down).)
  steps_per_day         = 1,                                   # steps_per_day          -    Time resolution of the forcing (day-1).
  do_U_shaped_mortality = TRUE,                                # do_U_shaped_mortality  -    Flag indicating whether U-shaped mortality is used.
  # update_annualLAImax   = TRUE,                                # update_annualLAImax    -    Flag indicating whether updating LAImax according to mineral N in soil.
  do_closedN_run        = TRUE,                                # do_closedN_run         -    Flag indicating whether doing N closed runs to recover N balance enforcing 0.2 kg N m-2 in the inorganic N pool.
  method_photosynth     = "pmodel", #"gs_leuning", # "pmodel"  # code_method_photosynth -    String specifying the method of photosynthesis used in the model, either "pmodel" or "gs_leuning".document()
  method_mortality      = "dbh",                               # code_method_mortality  -    String indicating the type of mortality in the model. One of the following: "dbh" is size-dependent mortality, "const_selfthin" is constant self thinning (in development), "cstarvation" is carbon starvation, and "growthrate" is growth rate dependent mortality.
  do_daily_diagnostics  = TRUE)                                # code_do_daily_diagnostics - Whether to output daily diagnostics ('output_daily_tile'). Default: True.
# D2, D3: derived from the D1 drivers in step 02 (R/prepare_BiomeEP_drivers_LULUC.R: D3 as clear-cut of half of
#         the forest on 1 Jan 1950 in the run D1D3; D2 with the LUH2 land-use change, from 1700 or D2_<year>)

# Task 0.2.X: params_soil: actually not needed for BiomeE, only for pmodel
# paramssoil <- tribble(~layer, ~fsand, ~fclay, ~forg, ~fgravel,
#                           "top",   0.4,    0.3,    0.1,   0.1,
#                           "bottom",0.4,    0.3,    0.1,   0.1)

### Task 0.2.3: params_tile ----
# paramstile    <- rsofun::biomee_gs_leuning_drivers$params_tile[[1]]    # TODO: define this for PROFOUND
paramstile    <- tibble( # From documentation: ?rsofun::biomee_gs_leuning_drivers:
  site           = c("generic"),
  soiltype       = c(NA),   # NOTE: ***unused***: Integer indicating the type of soil: Sand = 1, LoamySand = 2, SandyLoam = 3, SiltLoam = 4, FrittedClay = 5, Loam = 6, Clay = 7.
  FLDCAP         = c(1.0),  # NOTE: ***unused*** with pmodel (just FLDCAP must be larger than WILTPT) # FLDCAP         - Field capacity (vol/vol). Water remaining in a soil after it has been thoroughly saturated and allowed to drain freely.
  WILTPT         = c(0.0),  # NOTE: ***unused*** with pmodel (just FLDCAP must be larger than WILTPT) # WILTPT         - Wilting point (vol/vol). Water content of a soil at which plants wilt and fail to recover.}
  K1             = c(NA),   # NOTE: ***unused***: Fast soil C decomposition rate (year\eqn{^{-1}}).
  K2             = c(NA),   # NOTE: ***unused***: Slow soil C decomposition rate (year\eqn{^{-1}}).
  K_nitrogen     = c(NA),   # NOTE: ***unused***: Mineral Nitrogen turnover rate (year\eqn{^{-1}}).
  MLmixRatio     = c(NA),   # NOTE: ***unused***: Ratio of C and N returned to litters from microbes.
  etaN           = c(NA),   # NOTE: ***unused***: N loss rate through runoff (organic and mineral) (year\eqn{^{-1}}).
  LMAmin         = c(0.014), # TODO: hardcoded Selected as 50% of LMA (in kg C) # LMAmin         - Minimum LMA, leaf mass per unit area, kg C m\eqn{^{-2}}.
  # TODO: ***why are the following parameters per tile and not per species?:
  #          LMAmin, fsc_fine, fsc_wood, GR_factor, l_fract, retransN, f_initialBSW, f_N_add, tf_base
  fsc_fine       = c(1),    # NOTE: ***unused*** (with do_closedN_run = TRUE, fsc_fine has no effect on vegetation) # fsc_fine       - Fraction of fast turnover carbon in fine biomass.
  fsc_wood       = c(0),    # NOTE: ***unused*** (with do_closedN_run = TRUE, fsc_wood has no effect on vegetation) # fsc_wood       - Fraction of fast turnover carbon in wood biomass.
  GR_factor      = c(NA),   # NOTE: ***unused***: # GR_factor      - Growth respiration factor.
  l_fract        = c(0),    # NOTE: neglect retranslocated C (NOTE: or could we calibrate it?)              # l_fract        - Fraction of the carbon retained after leaf drop.
  retransN       = c(0),    # NOTE: neglect retranslocated N should not matter since N is assumed abundant. # retransN       - Retranslocation coefficient of nitrogen.
  f_initialBSW   = c(0.2),  # NOTE: rsofun default (data-raw/generate_biomee_drivers.R); must not be NA: NA gives NaN sapwood C for all recruited seedlings (alternatively could be set by get_fSW_canopy_layer() from calibration project) # f_initialBSW   - Coefficient for setting up initial sapwood of saplings.
  f_N_add        = c(0.02), # NOTE: ***unused*** should not matter since N is assumed abundant.             # f_N_add        - Re-fill of N for sapwood.
  tf_base        = c(1))    # tf_base - Calibratable scalar for respiration, used to increase LUE levels. (Multiplies all respiration rates: leaf, sapwood, roots (base and Nfix))

### Task 0.2.4: params_species ----
# PFTs of the D-BEN Phase 1 site simulations with BiomeE (https://github.com/geco-bern/DBEN, commit ec02eb8,
# analysis/01_DBEN_biomee_{FIN,BIA,BCI}.R), named by the PFT types of BiomeESS (TmE, TmD, TrE, TrD, C3G, C4G)
# and numbered by their D-BEN PFT (the C4 grass, PFT8 at BCI, is renumbered to 9):
#   PFT2_TmE  Picea abies, shade-tolerant needleleaf evergreen             (D-BEN FIN)
#   PFT3_TmD  Betula pendula, shade-intolerant broadleaf deciduous         (D-BEN BIA)
#   PFT4_TmD  Carpinus betulus/Tilia cordata, shade-tolerant deciduous     (D-BEN BIA)
#   PFT5_TrE  tropical broadleaf evergreen, shade-intolerant               (D-BEN BCI)
#   PFT6_TrE  tropical broadleaf evergreen, shade-tolerant                 (D-BEN BCI)
#   PFT7_TrD  tropical broadleaf deciduous                                 (D-BEN BCI)
#   PFT8_C3G  C3 grass                                                     (D-BEN BIA)
#   PFT9_C4G  C4 grass                                                     (D-BEN BCI)
# All PFTs are initialised in every gridcell (Task 0.2.5) and compete. Scalars apply to all PFTs.
# Differences to the D-BEN runs (older rsofun):
#   - tk_crit, tk_crit_on: D-BEN's tc_crit, tc_crit_on (deg C) converted to K. (D-BEN compared the deg C values
#     with temperatures in K, so its deciduous PFTs never shed their leaves.)
#   - LAI_light: D-BEN's lAImax. (D-BEN overwrote lAImax every year with LAI_light = 3.5 for all PFTs;
#     rsofun 722d0c5 ignores lAImax.)
#   - mortrate_d_c: D-BEN's value per PFT. D-BEN used it only for grasses; its canopy trees died at
#     par_mort * DBH^1.5 with one value per site (BCI 0.105, BIA 0.15, FIN 0.11). In rsofun 722d0c5 mortrate_d_c
#     takes the place of par_mort, so the trees here die more slowly than in D-BEN.
#   - pt = 1 (C4) has no effect with method_photosynth = "pmodel" (rsofun 722d0c5 runs the P-model with c4 = .false.).
#   - kept from the previous DBEN_global setup: the P-model parameters (kphio, kphio_par_a, kphio_par_b, beta,
#     rd_to_vcmax, kc_jmax; D-BEN's rsofun hard-coded its own), A_mort, B_mort, and parameters that are unused (NA).
paramsspecies <- tibble( # From documentation: ?rsofun::biomee_gs_leuning_drivers and ?rsofun::biomee_p_model_drivers:
  #                 TmE     TmD     TmD     TrE     TrE     TrD     C3G     C4G
  species       = c("PFT2_TmE", "PFT3_TmD", "PFT4_TmD", "PFT5_TrE", "PFT6_TrE", "PFT7_TrD", "PFT8_C3G", "PFT9_C4G"), # NOTE: ensure this ordering is kept everywhere

  # Plant type:
  lifeform      = c(1,      1,      1,      1,      1,      1,      0,      0),     # lifeform:  Integer set to 0 for grasses and 1 for trees.
  phenotype     = c(1,      0,      0,      1,      1,      0,      0,      0),     # phenotype: Integer set to 0 for deciduous and 1 for evergreen.
  pt            = c(0,      0,      0,      0,      0,      0,      0,      1),     # pt:        Integer indicating the type of plant according to photosynthesis: 0 for C3; 1 for C4 (NOTE: no effect with pmodel)
  # Root parameters
  alpha_FR      = 1.2,                 # alpha_FR:  Fine root turnover rate (year\eqn{^{-1}}).
  rho_FR        = 200,                 # rho_FR:    Material density of fine roots (kg C m\eqn{^{-3}}).
  root_r        = 2.9E-4,              # root_r:    Radius of the fine roots, in m.
  root_zeta     = NA,                  # NOTE: ***unused in pmodel*** root_zeta: e-folding parameter of root vertical distribution, in m.
  Kw_root       = NA,                  # NOTE: ***unused in pmodel*** Kw_root:   Fine root water conductivity (mol m\eqn{^{-2}} s\eqn{^{-1}} MPa\eqn{^{-1}}).
  leaf_size     = NA,                  # NOTE: ***unused*** leaf_size: Characteristic leaf size.
  # Photosynthesis parameters
  Vmax          = NA,                  # NOTE: ***unused*** Vmax:          Max RuBisCo rate, in mol m\eqn{^{-2}} s\eqn{^{-1}}. # Table 1: 10.5194/gmd-15-8153-2022
  Vannual       = NA,                  # NOTE: ***unused*** Vannual       # Vannual:       Annual productivity per unit area at full sun (kg C m\eqn{^{-2}} year\eqn{^{-2}}).
  wet_leaf_dreg = NA,                  # NOTE: ***unused in pmodel*** wet_leaf_dreg: Wet leaf photosynthesis down-regulation.
  m_cond        = NA,                  # NOTE: ***unused in pmodel*** m_cond:        Factor of stomatal conductance.
  alpha_phot    = 0.06,                # NOTE: ***unused in pmodel***     # alpha_phot:    Photosynthesis efficiency.
  gamma_L       = NA,                  # NOTE: ***unused*** gamma_L:       Leaf respiration coefficient, in year\eqn{^{-1}}.
  gamma_LN      = 70.5,                # NOTE: ***unused in pmodel*** gamma_LN:      Leaf respiration coefficient per unit N.
  gamma_SW      = 0.08,                # gamma_SW:      Sapwood respiration rate, in kg C m\eqn{^{-2}} year\eqn{^{-1}}.
  gamma_FR      = 12.0,                # gamma_FR:      Fine root respiration rate, kg C kg C\eqn{^{-1}} year\eqn{^{-1}}.
  #                 TmE     TmD     TmD     TrE     TrE     TrD     C3G     C4G
  tk_crit       = c(NA,     15,     15,     NA,     NA,     15,     12,     12) + 273.15, # NOTE ***unused*** if evergreen tc_crit:       Critical temperature triggerng offset of phenology, in Kelvin.
  tk_crit_on    = c(NA,     12,     12,     NA,     NA,     12,     10,     10) + 273.15, # NOTE ***unused*** if evergreen tc_crit_on:    Critical temperature triggerng onset of phenology, in Kelvin.
  gdd_crit      = c(NA,     120,    120,    NA,     NA,     120,    80,     80),    # NOTE ***unused*** if evergreen gdd_crit:      Critical value of GDD5 for turning ON growth season.
  betaON        = NA,                  # NOTE: ***unused*** betaON  # betaON:        Critical soil moisture for phenology onset.
  betaOFF       = NA,                  # NOTE: ***unused*** betaOFF # betaOFF:       Critical soil moisture for phenology offset.
  # Allometry parameters (D-BEN: the same for all PFTs)
  alphaHT       = 36,                  # alphaHT: Coefficient for allometry (height = alphaHT * DBH_m ** thetaHT), in m m\eqn{^{-thetaHT}}.
  thetaHT       = 0.5,                 # thetaHT: Coefficient for allometry (height = alphaHT * DBH_m ** thetaHT), in m m\eqn{^{-thetaHT}}.
  alphaCA       = 150,                 # alphaCA: Coefficient for allometry (projected crown area = pi * (alphaCA * DBH_m) ** thetaCA), in m\eqn{^{2/thetaCA-1}}.
  thetaCA       = 1.5,                 # thetaCA: Coefficient for allometry (projected crown area = pi * (alphaCA * DBH_m) ** thetaCA), unitless.
  alphaBM       = NA,                  # NOTE: ***unused*** alphaBM      # alphaBM: Coefficient for allometry (biomass = alphaBM * DBH ** thetaBM), in kg C m\eqn{^{-thetaBM}}.
  thetaBM       = 2.5,                 # NOTE: = 2 + thetaHT    # thetaBM: Coefficient for allometry (biomass = alphaBM * DBH ** thetaBM), unitless.
  # Reproduction parameters
  #                 TmE     TmD     TmD     TrE     TrE     TrD     C3G     C4G
  seedlingsize  = c(0.05,   0.05,   0.05,   0.05,   0.05,   0.05,   0.01,   0.02),  # seedlingsize Initial size of seedlings, in kg C per individual.
  maturalage    = c(5,      5,      5,      5,      5,      5,      0,      0),     # maturalage  Age at which trees can reproduce (years).
  v_seed        = c(0.1,    0.1,    0.1,    0.1,    0.1,    0.1,    0.1,    0.3),   # v_seed      Fraction of G_SF to G_F.
  # Mortality parameters
  mortrate_d_c  = c(0.01,   0.03,   0.02,   0.04,   0.02,   0.02,   0.05,   0.20),  # mortrate_d_c: Canopy tree mortality rate of class DBH==1m (year\eqn{^{-1}}). Other classes are scaled with DBH^1.5. Grasses: canopy mortality rate. (see NOTE above)
  mortrate_d_u  = 0.075,               # mortrate_d_u: Understory tree mortality rate (year\eqn{^{-1}}).
  A_mort        = 9.0,                 # (using BiomeEP default of 9.0)          # (A+0.5)*mortrate_d_u = mortality of smallest saplings.                       # A coefficient in understory mortality rate correction, year-1 (deathrate = mortrate_d_u * (1+A*exp(B*DBH))/(1+exp(B*DBH)))
  B_mort        = -60,                 # (using BiomeEP default of -60.0)        # (B*DBH) produces slope and position of decrease of understory mortality      # B coefficient in understory mortality rate correction, m-1 (deathrate = mortrate_d_u * (1+A*exp(B*DBH))/(1+exp(B*DBH)))
  # Leaf parameters
  #                 TmE     TmD     TmD     TrE     TrE     TrD     C3G     C4G
  LMA           = c(0.14,   0.025,  0.025,  0.14,   0.14,   0.025,  0.025,  0.025), # Leaf mass per unit area (kg C m\eqn{^{-2}}).
      # TODO: improvement could use PFT: tribble(# Table 1: 10.5194/gmd-15-8153-2022)
      # TODO: improvement could use PFT:   ~species,                                 ~lifeform, ~phenotype, ~pt, ~LMA,   ~Lmax0(LAI_light), rho_wood, alpha_HT, T0c,       beta0D,
      # TODO: improvement could use PFT:   "Tropical evergreen broadleaf",            1,          1,         0,   0.07,   4.8,              360,      30,       273 +  15, 0,
      # TODO: improvement could use PFT:   "Temperate/boreal evergreen needleleaf",   1,          1,         0,   0.14,   4.8,              300,      30,       273 + -80, 0,
      # TODO: improvement could use PFT:   "Temperate/boreal deciduous broadleaf",    1,          0,         0,   0.025,  4.5,              350,      30,       273 +  15, 0,
      # TODO: improvement could use PFT:   "Tropical drought deciduous broadleaf",    1,          0,         0,   0.03,   4.5,              250,      30,       273 +  15, 0.2,
      # TODO: improvement could use PFT:   "Boreal deciduous needleleaf",             1,          0,         0,   0.03,   4.0,              300,      30,       273 +  15, 0.0,
      # TODO: improvement could use PFT:   "Cold shrub",                              1,          0,         0,   0.025,  3.0,              360,      20,       273 +  15, 0.1,
      # TODO: improvement could use PFT:   "Arid shrub",                              1,          0,         0,   0.03,   3.0,              360,      20,       273 +  15, 0.1,
      # TODO: improvement could use PFT:   "C3 grass",                                0,          0,         0,   0.025,  2.5,              90,       10,       273 +  5,  0.2,
      # TODO: improvement could use PFT:   "C4 grass",                                0,          0,         1,   0.025)  2.5,              90,       10,       273 +  5,  0.2,
  leafLS        = NA,                  # NOTE: ***unused*** leafLS:
  LNbase        = c(0.5,    0.8,    0.7,    0.8,    0.6,    0.7,    1.0,    0.7) * 1E-3, # LNbase:   Basal leaf N per unit area, in kg N m\eqn{^{-2}}.
  CNleafsupport = 80,                  # CNleafsupport: TODO
  rho_wood      = c(300,    320,    350,    300,    300,    350,    120,    120),   # rho_wood: Wood density, in kg C m\eqn{^{-3}}.
  taperfactor   = 0.75,                # taperfactor:
  lAImax        = NA,                  # NOTE: ***unused*** lAImax:        Maximum crown LAI (leaf area index). (D-BEN's lAImax is in LAI_light)
  tauNSC        = 3,                   # calibrate. tauNSC
  fNSNmax       = 5,                   # fNSmax:        Multiplier for NSNmax as sum of potential bl and br.
  phiCSA        = 0.25E-4,             # phiCSA:        Ratio of sapwood area to leaf area.
  # C/N ratios for plant pools
  CNleaf0       = NA,                  # NOTE: ***unused*** CNleaf0:           TODO
  CNsw0         = 350,                 # CNsw0:             TODO
  CNwood0       = 350,                 # CNwood0:           TODO
  CNroot0       = 40,                  # CNroot0:           TODO
  CNseed0       = 20,                  # CNseed0:           TODO
  Nfixrate0     = 0,                   # Nfixrate0:         Reference N fixation rate (kg N kg C\eqn{^{-1}} root).
  NfixCost0     = 0,                   # # NOTE: ***decativated if Nfixrate0 == 0 *** NfixCost0:         Carbon cost of N fixation (kg C kg N\eqn{^{-1}}).
  internal_gap_frac = 0.1,             # internal_gap_frac: TODO
  # calibratable params
  #                 TmE     TmD     TmD     TrE     TrE     TrD     C3G     C4G
  phiRL         = 3.5,                 # phiRL:     Ratio of fine root to leaf area.
  LAI_light     = c(3.5,    3.2,    3.2,    3.8,    4.0,    3.5,    2.0,    2.5),   # LAI_light: Maximum LAI limited by light. (D-BEN's lAImax, see NOTE above)
  kphio         = 0.08,                # Paredes et al., 2025   # kphio:     Quantum yield efficiency \eqn{\varphi_0}, in mol mol\eqn{^{-1}}. (D-BEN: 0.05 without temperature dependence, i.e. kphio_par_a = 0)
  beta          = 187.5,               # Paredes et al., 2025   # beta :     ...
  rd_to_vcmax   = 0.014,               # Aitken et al., 2015    # rd_to_vcmax:     ...
  kc_jmax       = 0.58,                # Paredes et al., 2025   # kc_jmax:     ...
  kphio_par_a   = -0.001,              # Paredes et al., 2025   # kphio_par_a:     ...
  kphio_par_b   = 27.5,                # Paredes et al., 2025   # kphio_par_b:     ...
)
### Task 0.2.5: init_cohort ----
# initcohort    <- rsofun::biomee_gs_leuning_drivers$init_cohort[[1]]    # TODO: define this for PROFOUND
# one initial cohort of each PFT (scalars apply to all of them)
initcohort    <- tibble(                                       # From documentation: ?rsofun::biomee_gs_leuning_drivers:
  # init_n_cohorts = 1, # TODO remove this later
  init_cohort_species = seq_len(nrow(paramsspecies)), # init_cohort_species - Index of a species described in param_species.
  init_cohort_nindivs = 0.05,          # init_cohort_nindivs - Initial individual density, in individuals per m\eqn{^{2}}.
  init_cohort_bl      = 0,             # init_cohort_bl      - Initial biomass of leaf, in kg C per individual.
  init_cohort_br      = 0,             # init_cohort_br      - Initial biomass of fine root, in kg C per individual.
  init_cohort_bsw     = 0.05,          # init_cohort_bsw     - Initial biomass of sapwood, in kg C per individual.
  init_cohort_bHW     = 0,             # init_cohort_bHW     - Initial biomass of heartwood, in kg C per individual.
  init_cohort_seedC   = 0,             # init_cohort_seedC   - Initial biomass of seed, in kg C per individual.
  init_cohort_nsc     = 0.05)          # init_cohort_nsc     - Initial non-structural biomass, in kg C per individual.

### Task 0.2.6: init_soil ----
initsoil      <- tibble(                                       # From documentation: ?rsofun::biomee_gs_leuning_drivers:
  init_fast_soil_C = 0.01,                                     # init_fast_soil_C - Initial fast soil carbon, in kg C m\eqn{^{-2}}.
  init_slow_soil_C = 0.001,                                    # init_slow_soil_C - Initial slow soil carbon, in kg C m\eqn{^{-2}}.
  init_Nmineral    = 0.015,                                    # init_Nmineral    - Mineral nitrogen pool, in kg N m\eqn{^{-2}}.
  N_input          = 8e-04)                                    # N_input          - Annual nitrogen input to soil N pool, in kg N m\eqn{^{-2}} year\eqn{^{-1}}.
## -------------------------------------- -



## Task 0.3: Stage B: build rsofun drivers per simulation and longitude band ----
# Per simulation one RDS per band (get_filnam_drivers():
# <dir_out_drivers>/D1/drivers_biomeEP_D1_LON_+007.250.rds), one row per land gridcell, in the
# format of rsofun::biomee_p_model_drivers:
#   sitename (grid_LON_+007.250_LAT_+046.750), site_info (lon, lat, elv), params_siml,
#   params_tile, params_species, init_cohort, init_soil,
#   forcing (date, hod, temp, tmax, rain, vpd, ppfd, patm, wind, co2)
# NOTE: the parameters are stored in every driver file: rebuild (settings$overwrite = TRUE)
#       after changing them.
drivers_common <- list(   # shared by all simulations, unless a simulation overrides them below
  params_tile    = filter(paramstile, site=="generic") |> select(-"site"),
  params_species = paramsspecies,
  init_cohort    = initcohort,
  init_soil      = initsoil)

drivers_by_sim <- list(
  # D1: Mature forest. Natural vegetation, no land-use change.
  D1 = c(drivers_common, list(params_siml = params_siml_D1))
  # D2, D3: derived from the D1 drivers in step 02 (see above)
)
stopifnot(all(settings$simulations %in% names(drivers_by_sim)))

LON_strings <- get_LON_strings(settings)
lon_of_band <- as.numeric(sub("_LON_", "", LON_strings))
LON_strings <- LON_strings[lon_of_band >= settings$lon_range[1] & lon_of_band <= settings$lon_range[2]]

files_drivers <- lapply(setNames(nm = settings$simulations), \(sim)
  parallel::mclapply(
    LON_strings,
    \(LON) build_drivers_biomee_byLON(LON, sim, settings, drivers_by_sim[[sim]], cells = NULL), # or cells = cells_benchmark
    mc.cores = settings$ncores_max) |>
    unlist())

# e.g. inspect one band of D1:
# drivers_biomee <- readr::read_rds(files_drivers$D1[1])
rm(initcohort, initsoil, params_siml_D1, paramstile, drivers_common, drivers_by_sim)
        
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
        
        
