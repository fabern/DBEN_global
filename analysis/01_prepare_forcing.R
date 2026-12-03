

# 
# 

# •	Spin up based on the TRENDY protocol with the provided Climate, CO2, and N deposition. 
#   o	TRENDY protocol: 
#     	1700 CO2 concentration (276.59ppm) 
#     	recycle climate mean and variability from the early decades of the 20th century (i.e. 1901-1920). 
# •	Transient simulations 1701-1900 (continue recycling spin up climate like in TRENDY, use CO2 transient records, N dep. if needed)
# •	Transient simulation 1901-2024 Simulate transient climate and CO2 and N dep.
# •	Simulate natural vegetation only i.e. your best estimate of what a mature forest is at each gridcell (also in terms of PFT-composition). This includes deciding by yourselves on how disturbances are represented (but please report). No land mask required.



# TODO: discuss data access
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
# TODO: discuss elevation data (INGESTR?)

# TODO: discuss fapar with BENI
# TODO: discuss wind with BENI
# TODO: discuss neglect of N deposition with BENI (currently not)
# TODO: discuss with BENI: different PFT (and their parameters)

# TODO: discuss use of no disturbances. 
# TODO: discuss potential for LUC (Simulation 2) now available in BiomeEP

# TODO: activate soil feedback??

# TODO: next steps: add to forcing the European sample sites in data/per-site/...
# TODO: next steps: add to benchmark: transform outputs into correct format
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



library(pak)
# pak::pak("geco-bern/rsofun@ba659fc1a64839cc133e24f3c6f4178c0548546e")
rm(list=ls())

library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(here)
library(tictoc)

library(dbplyr)
library(ggplot2)
# library(RSQLite) # TODO: outsource the RSQLite to post-processing of raw-data
library(DBI)

library(rsofun)

# Generate output folder:
result_hash <- paste0("_", "tpwp", "_") # generated with: stringi::stri_rand_strings(1, 4, pattern = "[a-z0-9]")
out_dir     <- paste0("pgm-out-", Sys.Date(),"_", result_hash)
dir.create(out_dir, showWarnings = FALSE)






# Task 0: Create BiomeE driver -------------------------------------
## Task 0.1: Load daily forcing data ----
## a) CRU data (downscaled to daily with pkg 'ingestr')
df_meteo_cru <- readRDS("data/DBEN_CRU_meteo_data.rds")

df_meteo_cru <- df_meteo_cru |>
  # Add wind column with value 1 m/s
  dplyr::mutate(wind = 1) # m/s, assume 1 m/s     # TODO: improve this assumption



## b) Validation data
# TODO
## -------------------------------------- -

## Task 0.2: Define other inputs for BiomeE driver ----

# Define default model parameters, soil data, etc., [assume them to be common across all 9 sites]:

# # an example of a Biomee driver objects is given by:
# df_example_driver <- readRDS("data/DBEN_CRU_biomee_drivers_data_PROFOUNDsites.rds") |>
#   select(sitename, forcing, site_info, params_siml, params_tile, params_species, init_cohort, init_soil)
# # or by:
# rsofun::biomee_p_model_drivers


### Task 0.2.1: site_info ----
df_benchmark <- readr::read_csv(
  "data-raw/email_2026-04-01_18h05/Benchmarking_data/TreeMort_D1_3_V1.csv")
df_benchmark |> group_by(Lat,Lon, country) |> summarise(n())

DBEN_sites <- df_benchmark |> distinct(Lat,Lon) |> mutate(
  siteID = sprintf("LON%+08.3f_LAT%+08.3f", Lon,Lat)) |>
  rename(lat = Lat,
         lon = Lon) |>
  mutate(aspect_deg=0, elevation_masl=0, slope_percent=0) |> # TODO: use ingestra for elevation, aspect, slope?
  select(sitename=siteID, lon, lat, elv = elevation_masl)

siteinfo <- DBEN_sites

### Task 0.2.2: params_siml ----
paramssiml <- list(                                            # From documentation: ?rsofun::biomee_gs_leuning_drivers:
  spinupyears           = 1901,                                # spinupyears            -    Number of spin-up years. Set to 0 for no spinup.
  recycle               = 20,                                  # recycle                -    Number of first N years of forcing data.frame that are recycled for spin-up.
  firstyeartrend        = 1901,                                # firstyeartrend         -    Year of first transient year (AD) (optional). Is only used to set years in output data frames. Defaults to 0 if not provided.
  nyeartrend            = 120,                                 # nyeartrend             -    Number of transient years (optional). Determines the length of simulation output after spin-up. Defaults to number of years contained in the forcing data. (If longer than forcing data, last year of forcing is repeated until the end (spin-down).)
  steps_per_day         = 1,                                   # steps_per_day          -    Time resolution of the forcing (day-1).
  do_U_shaped_mortality = TRUE,                                # do_U_shaped_mortality  -    Flag indicating whether U-shaped mortality is used.
  # update_annualLAImax   = TRUE,                                # update_annualLAImax    -    Flag indicating whether updating LAImax according to mineral N in soil.
  do_closedN_run        = TRUE,                                # do_closedN_run         -    Flag indicating whether doing N closed runs to recover N balance enforcing 0.2 kg N m-2 in the inorganic N pool.
  method_photosynth     = "pmodel", #"gs_leuning", # "pmodel"  # code_method_photosynth -    String specifying the method of photosynthesis used in the model, either "pmodel" or "gs_leuning".document()
  method_mortality      = "dbh",                               # code_method_mortality  -    String indicating the type of mortality in the model. One of the following: "dbh" is size-dependent mortality, "const_selfthin" is constant self thinning (in development), "cstarvation" is carbon starvation, and "growthrate" is growth rate dependent mortality.
  do_daily_diagnostics  = TRUE)                                # code_do_daily_diagnostics - Whether to output daily diagnostics ('output_daily_tile'). Default: True.

# Task 0.2.X: params_soil: actually not needed for BiomeE, only for pmodel
# paramssoil <- tribble(~layer, ~fsand, ~fclay, ~forg, ~fgravel,
#                           "top",   0.4,    0.3,    0.1,   0.1,
#                           "bottom",0.4,    0.3,    0.1,   0.1)

### Task 0.2.3: params_tile ----
# paramstile    <- rsofun::biomee_gs_leuning_drivers$params_tile[[1]]    # TODO: define this for PROFOUND
paramstile    <- tibble( # From documentation: ?rsofun::biomee_gs_leuning_drivers:
  site           = c("generic"),
  soiltype       = c(NA),   # NOTE: ***unused***: Integer indicating the type of soil: Sand = 1, LoamySand = 2, SandyLoam = 3, SiltLoam = 4, FrittedClay = 5, Loam = 6, Clay = 7.
  FLDCAP         = c(0.4),  # TODO:discuss this and define for each site        # FLDCAP         - Field capacity (vol/vol). Water remaining in a soil after it has been thoroughly saturated and allowed to drain freely.
  WILTPT         = c(0.05), # TODO:discuss this and define for each site        # WILTPT         - Wilting point (vol/vol). Water content of a soil at which plants wilt and fail to recover.}
  K1             = c(NA),   # NOTE: ***unused***: Fast soil C decomposition rate (year\eqn{^{-1}}).
  K2             = c(NA),   # NOTE: ***unused***: Slow soil C decomposition rate (year\eqn{^{-1}}).
  K_nitrogen     = c(NA),   # NOTE: ***unused***: Mineral Nitrogen turnover rate (year\eqn{^{-1}}).
  MLmixRatio     = c(NA),   # NOTE: ***unused***: Ratio of C and N returned to litters from microbes.
  etaN           = c(NA),   # NOTE: ***unused***: N loss rate through runoff (organic and mineral) (year\eqn{^{-1}}).
  LMAmin         = c(0.014), # Selected as 50% of LMA (in kg C) # LMAmin         - Minimum LMA, leaf mass per unit area, kg C m\eqn{^{-2}}.
  # TODO: ***why are the following parameters per tile and not per species?:
  #          LMAmin, fsc_fine, fsc_wood, GR_factor, l_fract, retransN, f_initialBSW, f_N_add, tf_base
  fsc_fine       = c(1),    # TODO:discuss this and define for each site        # fsc_fine       - Fraction of fast turnover carbon in fine biomass.
  fsc_wood       = c(0),    # TODO:discuss this and define for each site        # fsc_wood       - Fraction of fast turnover carbon in wood biomass.
  GR_factor      = c(0.33), # TODO: calibrate.  TODO:discuss this and define for each site        # GR_factor      - Growth respiration factor.
  l_fract        = c(0),    # TODO:discuss this and define for each site        # l_fract        - Fraction of the carbon retained after leaf drop.
  retransN       = c(0),    # TODO:discuss this and define for each site        # retransN       - Retranslocation coefficient of nitrogen.
  f_initialBSW   = c(0.2),  # TODO:discuss this and define for each site        # f_initialBSW   - Coefficient for setting up initial sapwood.
  f_N_add        = c(0.02), # TODO:discuss this and define for each site        # f_N_add        - Re-fill of N for sapwood.
  tf_base        = c(1))    # TODO:discuss this and define for each site        # tf_base        - Calibratable scalar for respiration, used to increase LUE levels.

### Task 0.2.4: params_species ----
# paramsspecies <- rsofun::biomee_gs_leuning_drivers$params_species[[1]] # TODO: define this for PROFOUND
# copied from https://github.com/geco-bern/rsofun/blob/6edff01c09fed927a3c7c1b6d58b83b2e56b3d46/data-raw/generate_biomee_drivers.R#L76C1-L140C2
paramsspecies <- tibble( # From documentation: ?rsofun::biomee_gs_leuning_drivers:
  species       = c("picea", "fagus"), # TODO: add for fagus and for picea
  
  # Plant type:
  lifeform      = c(1,1),              # lifeform:  Integer set to 0 for grasses and 1 for trees.
  phenotype     = c(NA,NA),            # NOTE: ***unused*** phenotype: Integer set to 0 for deciduous and 1 for evergreen.
  pt            = c(0,0),              # pt:        Integer indicating the type of plant according to photosynthesis: 0 for C3; 1 for C4
  # Root parameters
  alpha_FR      = c(1.2, 1.2),         # alpha_FR:  Fine root turnover rate (year\eqn{^{-1}}).
  rho_FR        = c(200, 200),         # rho_FR:    Material density of fine roots (kg C m\eqn{^{-3}}).
  root_r        = c(2.9E-4, 2.9E-4),   # root_r:    Radius of the fine roots, in m.
  root_zeta     = c(NA, NA),           # NOTE: ***unused in pmodel*** root_zeta: e-folding parameter of root vertical distribution, in m.
  Kw_root       = c(NA, NA),           # NOTE: ***unused in pmodel*** Kw_root:   Fine root water conductivity (mol m\eqn{^{-2}} s\eqn{^{-1}} MPa\eqn{^{-1}}).
  leaf_size     = c(NA, NA),           # NOTE: ***unused*** leaf_size: Characteristic leaf size.
  # Photosynthesis parameters
  Vmax          = c(NA,NA),            # NOTE: ***unused*** Vmax:          Max RuBisCo rate, in mol m\eqn{^{-2}} s\eqn{^{-1}}. # Table 1: 10.5194/gmd-15-8153-2022
  Vannual       = c(NA),               # NOTE: ***unused*** Vannual
  # Vannual:       Annual productivity per unit area at full sun (kg C m\eqn{^{-2}} year\eqn{^{-2}}).
  wet_leaf_dreg = c(NA, NA),           # NOTE: ***unused in pmodel*** wet_leaf_dreg: Wet leaf photosynthesis down-regulation.
  m_cond        = c(NA, NA),           # NOTE: ***unused in pmodel*** m_cond:        Factor of stomatal conductance.
  alpha_phot    = c(0.06, 0.06),       # alpha_phot:    Photosynthesis efficiency.
  gamma_L       = c(NA, NA),           # NOTE: ***unused*** gamma_L:       Leaf respiration coefficient, in year\eqn{^{-1}}.
  gamma_LN      = c(70.5, 70.5),       # gamma_LN:      Leaf respiration coefficient per unit N.
  gamma_SW      = c(0.08, 0.08),       # gamma_SW:      Sapwood respiration rate, in kg C m\eqn{^{-2}} year\eqn{^{-1}}.
  gamma_FR      = c(12.0, 12.0),       # gamma_FR:      Fine root respiration rate, kg C kg C\eqn{^{-1}} year\eqn{^{-1}}.
  tk_crit       = c(NA, NA),           # NOTE ***unused*** if evergreen tc_crit:       Critical temperature triggerng offset of phenology, in Kelvin.                         # TODO: calibrate. Table 1: 10.5194/gmd-15-8153-2022
  tk_crit_on    = c(NA, NA),           # NOTE ***unused*** if evergreen tc_crit_on:    Critical temperature triggerng onset of phenology, in Kelvin.
  gdd_crit      = c(NA, NA),           # NOTE ***unused*** if evergreen gdd_crit:      Critical value of GDD5 for turning ON growth season.
  betaON        = c(NA, NA),           # NOTE: ***unused*** betaON
  # betaON:        Critical soil moisture for phenology onset.
  betaOFF       = c(NA, NA),           # NOTE: ***unused*** betaOFF
  # betaOFF:       Critical soil moisture for phenology offset.
  # Allometry parameters
  alphaHT       = c(75.38, 30),        # Burger 1953, Kantola 2004 (fitted myself) # alphaHT: Coefficient for allometry (height = alphaHT * DBH_m ** thetaHT), in m m\eqn{^{-thetaHT}}.
  thetaHT       = c(0.89, 0.5),        # Burger 1953, Kantola 2004 (fitted myself) # thetaHT: Coefficient for allometry (height = alphaHT * DBH_m ** thetaHT), in m m\eqn{^{-thetaHT}}.
  alphaCA       = c(58.86, 150),       # Burger 1953, Kantola 2004 (fitted myself) # alphaCA: Coefficient for allometry (projected crown area = pi * (alphaCA * DBH_m) ** thetaCA), in m\eqn{^{2/thetaCA-1}}.
  thetaCA       = c(1.22, 1.5),        # Burger 1953, Kantola 2004 (fitted myself) # thetaCA: Coefficient for allometry (projected crown area = pi * (alphaCA * DBH_m) ** thetaCA), unitless.
  alphaBM       = c(NA, NA),           # NOTE: ***unused*** alphaBM
  # alphaBM: Coefficient for allometry (biomass = alphaBM * DBH ** thetaBM), in kg C m\eqn{^{-thetaBM}}.
  thetaBM       = c(2.89, 2.30),       # Used thetaBM = thetaHT + 2              # thetaBM: Coefficient for allometry (biomass = alphaBM * DBH ** thetaBM), unitless.
  # Reproduction parameters
  seedlingsize  = c(0.05, 0.05),       # seedlingsize Initial size of seedlings, in kg C per individual. # Table S2 - 10.1111/gcb.13542
  maturalage    = c(25, 5),            # maturalage  Age at which trees can reproduce (years).
  v_seed        = c(0.1, 0.1),         # v_seed      Fraction of G_SF to G_F.
  # Mortality parameters
  mortrate_d_c  = c(0.050, 0.050),     # TODO: calibrate. mortrate_d_c: Canopy tree mortality rate of class DBH==1m (year\eqn{^{-1}}). Other classes are scaled with DBH^1.5.
  mortrate_d_u  = c(0.075, 0.075),     # TODO: calibrate. mortrate_d_u: Understory tree mortality rate (year\eqn{^{-1}}).
  # Leaf parameters
  # c(0.036), # NOTE: selected as 0.036 to make it evergreen
  LMA           = c(0.036, 9999),        # 0.028 according to Trait. Increase to 0.036 to avoid deciduousness (hardcoded limit).           Leaf mass per unit area (kg C m\eqn{^{-2}}).  (Aspen, Maple avail. in Table 1: 10.5194/gmd-15-8153-2022)
  leafLS        = c(NA, NA),           # NOTE: ***unused*** leafLS:        TODO
  LNbase        = c(0.8E-3, 0.8E-3),   # LNbase:        Basal leaf N per unit area, in kg N m\eqn{^{-2}}.
  CNleafsupport = c(80, 80),           # CNleafsupport: TODO
  rho_wood      = c(250, 350),         # TRY database 494 kg wood / m3 [and assuming 50.6% of mass is carbon]  rho_wood:      Wood density (kg C m\eqn{^{-3}}).                   # Table 1: 10.5194/gmd-15-8153-2022
  taperfactor   = c(0.45, 0.75),       # taperfactor:   # Popa & Popa, 2021
  lAImax        = c(NA, NA),           # NOTE: ***unused*** lAImax:        Maximum crown LAI (leaf area index).                # Table 1: 10.5194/gmd-15-8153-2022
  tauNSC        = c(3, 3),             # tauNSC:        TODO
  fNSNmax       = c(5, 5),             # fNSmax:        Multiplier for NSNmax as sum of potential bl and br.
  phiCSA        = c(3.33e-4, 0.25E-4), # phiCSA:        Ratio of sapwood area to leaf area.
  # C/N ratios for plant pools
  CNleaf0       = c(NA, NA),           # NOTE: ***unused*** CNleaf0:           TODO
  CNsw0         = c(350, 350),         # CNsw0:             TODO
  CNwood0       = c(350, 350),         # CNwood0:           TODO
  CNroot0       = c(40, 40),           # CNroot0:           TODO
  CNseed0       = c(20, 20),           # CNseed0:           TODO
  Nfixrate0     = c(0, 0),             # Nfixrate0:         Reference N fixation rate (kg N kg C\eqn{^{-1}} root).
  NfixCost0     = c(12, 12),    # TODO: set to 0         # NOTE: ***decativated*** NfixCost0:         Carbon cost of N fixation (kg C kg N\eqn{^{-1}}).
  internal_gap_frac = c(0.1, 0.1),     # TODO: calibrate. # internal_gap_frac: TODO
  # calibratable params
  phiRL         = c(0.713, 3.5),       # TODO: calibrate. # phiRL:     Ratio of fine root to leaf area.
  LAI_light     = c(3.5, 3.5),         # TODO: calibrate. # LAI_light: Maximum LAI limited by light.
  kphio         = c(0.08, 0.05),       # Paredes et al., 2025   # kphio:     Quantum yield efficiency \eqn{\varphi_0}, in mol mol\eqn{^{-1}}.
  beta          = c(187.5, 187.5),     # Paredes et al., 2025   # beta :     ...
  rd_to_vcmax   = c(0.014, 0.014),     # Aitken et al., 2015    # rd_to_vcmax:     ...
  kc_jmax       = c(0.58, 0.58),       # Paredes et al., 2025   # kc_jmax:     ...
  kphio_par_a   = c(-0.001, -0.001),   # Paredes et al., 2025   # kphio_par_a:     ...
  kphio_par_b   = c(27.5, 27.5),       # Paredes et al., 2025   # kphio_par_b:     ...
)
# paramsspecies <- rsofun::biomee_gs_leuning_drivers$params_species[[1]] |> dplyr::mutate(species = "generic")
#                  betaON = 0, betaOFF = 0, alphaBM = 5200, mortrate_d_c = 0.01
          # https://github.com/wengensheng/BiomeESS/blob/89b3c227da15a758c9d82c1a418d7393eaa66f19/src/model_utils.F90#L295
          # !---------------------0: C4G, 1: C3G, 2: TrE, 3: TrD, 4: TmE, 5: TmD, 6: Nfx, 7: DeS
          #     pt(0:N_EST)        = [1,      0,      0,      0,      0,      0,      0,      0     ] ! 0 for C3, 1 for C4
          #     phenotype(0:N_EST) = [0,      0,      1,      0,      1,      0,      0,      0     ] ! 0: Deciduous, 1: evergreen
          #     lifeform(0:N_EST)  = [0,      0,      1,      1,      1,      1,      1,      1     ] ! life form of PFTs: 0 for grasses, 1 for trees
          #     s0_plant(0:N_EST)  = [0.005,  0.005,  0.02,   0.02,   0.02,   0.02,   0.02,   0.01  ] ! kgC, initial seedling size
          #     LAImax(0:N_EST)    = [2.5,    2.5,    4.5,    4.5,    3.5,    3.5,    3.0,    2.0   ] ! maximum LAI for a tree
          #     LMA(0:N_EST)       = [0.025,  0.02,   0.05,   0.025,  0.14,   0.02,   0.02,   0.03  ] ! leaf mass per unit area, kg C/m2
          #     LNbase(0:N_EST)    = [1.0E-3, 1.0E-3, 0.9E-3, 1.2E-3, 0.9E-3, 1.2E-3, 0.9E-3, 1.0E-3] !functional nitrogen per unit leaf area, kg N/m2, 1.1E-3 for Acer, 1.5E-3 for Populus
          #     alphaHT(0:N_EST)   = [30.,    30.,    36.,    36.,    36.,    36.,    36.,    18.   ] ! Height parameter (HT = alphatHT * D^0.5)
          #     alphaCA(0:N_EST)   = [120.,   120.,   150.,   150.,   150.,   150.,   150.,   120.  ] ! Crown area parameter (CA = alphaCA * D^1.5)
          #     phiRL(0:N_EST)     = [1.5,    1.5,    1.5,    1.5,    1.2,    1.2,    1.8,    1.5   ] ! ratio of fine root area to leaf area
          #     tauNSC(0:N_EST)    = [2.0,    2.0,    1.5,    1.5,    1.5,    1.5,    1.5,    2.0   ] ! NSC residence time,years
          #     m_cond(0:N_EST)    = [7.0,    9.0,    9.0,    9.0,    9.0,    9.0,    9.0,    9.0   ] !
          #     rho_wood(0:N_EST)  = [90.,    90.,    320.,   320.,   330.,   350.,   280.,   450.  ] ! kgC m-3
          #     mu0_topL(0:N_EST)  = [.02,    .02,    .025,   .025,   .02,    .015,   .06,    .01   ] ! 0.01 ! yearly ! 0.012 for Acer, 0.0274 for Populus
          #     D0mu(0:N_EST)      = [0.0,    0.0,    0.8,    0.8,    1.2,    1.2,    0.5,    0.25  ] ! m, Mortality curve parameter
          #     A_sd(0:N_EST)      = [0.0,    0.0,    8.0,    8.0,    8.0,    8.0,    8.0,    2.0   ] ! Max multiplier for seedling mortality
          #     B_sd(0:N_EST)      = [-60.,   -60.,   -25.,   -25.,   -25.,   -25.,   -25.,   -40.  ] ! Mortality sensitivity for seedlings
          #     A_DBH(0:N_EST)     = [4.0,    4.0,    4.0,    4.0,    4.0,    4.0,    4.0,    4.0   ] ! Max multiplier for DBH-based mortality
          #     B_DBH(0:N_EST)     = [.125,   .125,   .125,   .125,   .125,   .125,   .125,   .125  ] ! Size-based Mortality sensitivity, m
          #     W_mu0(0:N_EST)     = [2.5,    2.5,    0.65,   0.85,   0.85,   0.85,   0.75,   1.5   ] ! Jeremy's half-mortality transp deficit, high:0.5, low: 0.75, No effects: 2.5
          #     IgniteP(0:N_EST)   = [1.0,    1.0,    .01,    .02,    .02,    .02,    .02,    .02   ] ! Intrinsic flammability
          #     mu0fire(0:N_EST)   = [0.2,    0.2,    .80,    .99,    .99,    .80,    .90,    .60   ] ! Intrinsic flammability
          #     gamma_SW(0:N_EST)  = [0.02,   0.02,   0.02,   0.02,   0.02,   0.02,   0.02,   0.02  ] ! Wood Acambium respiration rate (kgC/m2/yr
          #     Tc0_OFF(0:N_EST)   = [12.,    8.,     15.,    15.,    -50.,   12.,    15.0,   12.   ] ! 283.16 ! OFF ! C for convenience
          #     Tc0_ON(0:N_EST)    = [10.,    5.,     10.,    10.,    -50.,   8.,     10.,     8.   ] ! 280.16 ! ON  ! C for convenience
          #     betaON(0:N_EST)    = [0.3,    0.3,    0.0,    0.6,    0.0,    0.3,    0.6,    0.2   ] ! Critical soil moisture for phenology ON
          #     betaOFF(0:N_EST)   = [0.2,    0.2,    0.0,    0.4,    0.0,    0.2,    0.4,    0.1   ] ! Critical soil moisture for phenology OFF
          #     gdd_par1(0:N_EST)  = [50.,    20.,    0.0,    0.0,    0.0,    50.,    50.,    50.   ] ! 50.d0   ! These three parameters are used to calculate gdd_crit
          #     gdd_par2(0:N_EST)  = [800.,   600.,   0.0,    600.,   0.0,    600.,   600.,   600.  ] ! 650.d0  !800.d0  ! 638.d0
          #     gdd_par3(0:N_EST)  = [-0.02,  -0.02,  -0.02,  -0.02,  -0.02,  -0.02,  -0.02,  -0.02 ] ! -0.01d0
          #     R0_Nfix(0:N_EST)   = [0.0,    0.0,    0.0,    0.0,    0.0,    0.0,    0.03,   0.0   ] ! Nitrogen fixation rate, 0.03 kgN kgRootC-1 yr-1
          #     S_facuN(0:N_EST)   = [0.0,    0.0,    0.0,    0.0,    0.0,    0.0,    0.2,    0.0   ] ! Intensity of faculative N fixation
          #     ! Not used in current model setting (Global ESS PFTs)
          #     gdd_crit(0:N_EST)  = [300.,   300.,   300.,   300.,   300.,   300.,   300.,   300.  ] ! 280.0 !
          #     s_hu(0:N_EST)      = [-25.0,  -25.0,  -25.0,  -25.0,  -25.0,  -25.0,  -25.0,  -25.0 ] ! hydraulic mortality sensitivity
          #     AWD_crit(0:N_EST)  = [0.3,    0.3,    0.7,    0.7,    0.7,    0.7,    0.7,    0.2   ] ! Critical plant water availability factor (0~1)

# TODO: since phenotype is overridden, we need to ensure that phenotype is still == 1
#       for Picea Abies.
#       Internally BiomeEP does:
#         - if leafLS>1.0, then evergreen.
#         - leafLS <- c_LLS * LMA, where LMA is the parameter and:
#         - c_LLS = 28.57143    ! yr/ (kg C m-2), c_LLS=1/LMAs, where LMAs = 0.035
#
#         - bottom line: if LMA > 1.0/28.57143 = 0.035, then evergreen.

### Task 0.2.5: init_cohort ----
# initcohort    <- rsofun::biomee_gs_leuning_drivers$init_cohort[[1]]    # TODO: define this for PROFOUND
initcohort    <- tibble(                                       # From documentation: ?rsofun::biomee_gs_leuning_drivers:
  # init_n_cohorts = 1, # TODO remove this later
  init_cohort_species = c(1,    2),      # init_cohort_species - Index of a species described in param_species.
  init_cohort_nindivs = c(0.05, 0.05),   # init_cohort_nindivs - Initial individual density, in individuals per m\eqn{^{2}}.
  init_cohort_bl      = c(0,    0),      # init_cohort_bl      - Initial biomass of leaf, in kg C per individual.
  init_cohort_br      = c(0,    0),      # init_cohort_br      - Initial biomass of fine root, in kg C per individual.
  init_cohort_bsw     = c(0.05, 0.05),   # init_cohort_bsw     - Initial biomass of sapwood, in kg C per individual.
  init_cohort_bHW     = c(0,    0),      # init_cohort_bHW     - Initial biomass of heartwood, in kg C per individual.
  init_cohort_seedC   = c(0,    0),      # init_cohort_seedC   - Initial biomass of seed, in kg C per individual.
  init_cohort_nsc     = c(0.05, 0.05))   # init_cohort_nsc     - Initial non-structural biomass, in kg C per individual.

### Task 0.2.6: init_soil ----
initsoil      <- tibble(                                       # From documentation: ?rsofun::biomee_gs_leuning_drivers:
  init_fast_soil_C = 0.01,                                     # init_fast_soil_C - Initial fast soil carbon, in kg C m\eqn{^{-2}}.
  init_slow_soil_C = 0.001,                                    # init_slow_soil_C - Initial slow soil carbon, in kg C m\eqn{^{-2}}.
  init_Nmineral    = 0.015,                                    # init_Nmineral    - Mineral nitrogen pool, in kg N m\eqn{^{-2}}.
  N_input          = 8e-04)                                    # N_input          - Annual nitrogen input to soil N pool, in kg N m\eqn{^{-2}} year\eqn{^{-1}}.
## -------------------------------------- -


## Task 0.3: Put all data together into rsofun driver object ----
### Task 0.3.1: generate drivers object ----
drivers <- df_meteo_cru |>
  rename(rain = prec) |>
  # nest forcing
  nest(forcing = !c(sitename)) |>
  ungroup()

# Fix windspeed
drivers <- drivers |>
  mutate(forcing = purrr::map(forcing, \(df_frc) df_frc |>
                                mutate(hod=11.5,
                                       wind=1.0) |>  # just set wind to constant 1 m/s
                                dplyr::select(date,hod,temp,rain,vpd,ppfd,patm,wind,co2)))
drivers_biomee <- drivers |>
  # add site_info (joining by sitename)
  left_join(nest(siteinfo, site_info = !c(sitename)), by = "sitename") |>
  ### NOT NEEDED: # # add params_soil
  ### NOT NEEDED: # mutate(params_soil = list(paramssoil)) |>
  # add params_siml (same for all sites)
  mutate(params_siml = list(as_tibble(paramssiml))) |>
  # add params_tile (same for all sites)
  mutate(params_tile = list(as_tibble(filter(paramstile, site=="generic")|>select(-"site")))) |> # TODO: provide these by site.
  # add params_species (same for all sites)
  mutate(params_species = list(as_tibble(filter(paramsspecies, species=="picea"))|>select(-"species"))) |>
  # add init_cohort (same for all sites)
  mutate(init_cohort = list(as_tibble(initcohort))) |>
  # add init_soil (same for all sites)
  mutate(init_soil = list(as_tibble(initsoil)))

# NOTE: 2026-01-05: do we need:
# rsofun::biomee_gs_leuning_drivers$site_info[[1]]
# drivers_biomee$site_info[[1]]

### Task 0.3.2: save to RDS for calibration scripts 02...R, 03....R ----
saveRDS(drivers_biomee, file = file.path(out_dir, "drivers_biomee_CRUonly.RDS"))
rm(drivers, df_meteo_cru)
rm(initcohort, initsoil, paramssiml, paramstile, siteinfo)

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


