# Parameters and initial state of all BiomeE simulations, in the format of rsofun::biomee_p_model_drivers:
# params_siml, params_tile, params_species (the PFTs), init_cohort, init_soil. Defined only here: the driver
# files of step 01 (analysis/01_prepare_drivers.R) hold only the forcing and the location of each gridcell, and
# step 02 (analysis/02_run_simulations.R) adds these parameters (set_params_biomee()) and stores them with its
# outputs (biomee_provenance()). Changing them needs no rebuild of the drivers. FLDCAP is set per gridcell from
# the soil water capacity of Stocker et al. (2023) (params_soil_whc, data-raw/proc_whc_stocker.sh).
# These are the parameters of D1; step 02 derives those of D1D3 and D2 from them.
# Step 02 reruns every band that ran with other parameter values, another whc file or another rsofun (comments of
# this file, such as the log below, do not count).
# Do not change values while step 02 runs: array tasks that start later would run with the new values (step 03 then
# refuses to gather bands that ran with different parameters).

# Find the log of steps during parameter tweaking at the end of this file.


params_biomee <- list()

## params_siml ----
# Spin-up and simulated period of D1: spin-up recycling 1901-1920, then transient 1901-2025.
params_biomee$params_siml <- list(                             # From documentation: ?rsofun::biomee_gs_leuning_drivers:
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
  species_recovery_years = 5,                                  # species_recovery_years -    Every 5 years, the PFTs that died out in the gridcell (and can establish there) are seeded again as in init_cohort, with C and N from the slow soil pool
                                                               #   (rsofun cc69f70a; as do_RecoverSP, FreqY0 = 5 of BiomeESS). Without it, a PFT that died out (drought) never came back,
                                                               #   as seedlings come only from the seeds of the cell: Kazakh_steppe, C_Australia, Gobi became bare (tweaking log, run 004)
  starvation_nsc_fraction = 0,                                 # starvation_nsc_fraction -   At the end of a year, a cohort dies when its NSC is below this fraction of its maximum leaf C (bl_max) (rsofun default 0.01).
                                                               #   0 (only negative NSC) since run 010 (tweaking log): with 0.01 the TmE seedlings of Bonanza Creek died at the end of
                                                               #   their 2nd or 3rd year, with NSC just below the threshold, and the cell stayed bare
  do_daily_diagnostics  = FALSE)                               # code_do_daily_diagnostics - Whether to output daily diagnostics ('output_daily_tile'). Default: True.
                                                               #   FALSE: the D-BEN outputs do not need it (cleaf, lai: leafC_max, Aleaf_max of the
                                                               #   cohorts); step 02 sets it to TRUE with SAVE_RAW=1 (raw output and plots)
# D2, D3: derived from those of D1 in step 02 (R/prepare_BiomeEP_drivers_LULUC.R: D3 as clear-cut of half of
#         the forest on 1 Jan 1950 in the run D1D3; D2 with the LUH2 land-use change, from 1700 or D2_<year>)

# Task 0.2.X: params_soil: actually not needed for BiomeE, only for pmodel
# paramssoil <- tribble(~layer, ~fsand, ~fclay, ~forg, ~fgravel,
#                           "top",   0.4,    0.3,    0.1,   0.1,
#                           "bottom",0.4,    0.3,    0.1,   0.1)

## params_tile ----
# paramstile    <- rsofun::biomee_gs_leuning_drivers$params_tile[[1]]    # TODO: define this for PROFOUND
params_biomee$params_tile <- tibble::tibble( # From documentation: ?rsofun::biomee_gs_leuning_drivers:
  soiltype       = c(NA),   # NOTE: ***unused***: Integer indicating the type of soil: Sand = 1, LoamySand = 2, SandyLoam = 3, SiltLoam = 4, FrittedClay = 5, Loam = 6, Clay = 7.
  FLDCAP         = c(NA),   # NOTE: per gridcell, from the whc of Stocker et al. (2023): set_params_biomee(), see "Soil water capacity per gridcell" below # FLDCAP         - Field capacity (vol/vol). Water remaining in a soil after it has been thoroughly saturated and allowed to drain freely.
  WILTPT         = c(0.0),  # NOTE: 0: all soil water is plant-available, as the whc of Stocker et al. (2023) (FLDCAP must be larger than WILTPT) # WILTPT         - Wilting point (vol/vol). Water content of a soil at which plants wilt and fail to recover.}
  # soil decomposition (soil C and N pools, Rh, hence NBP; NA gives NaN): the values of the rsofun example drivers
  # (data-raw/generate_biomee_drivers.R, rsofun::biomee_p_model_drivers)
  K1             = c(2.0),  # K1             - Fast soil C decomposition rate (year\eqn{^{-1}}).
  # K2 0.08 since run 022 (tweaking log; before 0.05): soil C was 2-3x the soil organic C to 1 m depth of WISE30sec
  # (Batjes 2016) in the temperate, boreal and mediterranean cells, and about right in the tropics. The slow pool gets
  # only dead wood (fsc_fine 1, fsc_wood 0) and scales with 1/K2; K2 has no effect on the vegetation.
  K2             = c(0.08), # K2             - Slow soil C decomposition rate (year\eqn{^{-1}}).
  K_nitrogen     = c(8.0),  # K_nitrogen     - Mineral Nitrogen turnover rate (year\eqn{^{-1}}).
  MLmixRatio     = c(0.8),  # MLmixRatio     - Ratio of C and N returned to litters from microbes.
  etaN           = c(0.025),# etaN           - N loss rate through runoff (organic and mineral) (year\eqn{^{-1}}).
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
  tf_base        = c(1.75), # tf_base - Calibratable scalar for respiration, used to increase LUE levels. (Multiplies all respiration rates: leaf, sapwood, roots (base and Nfix), and growth) 1.5 since run 002, 1.75 since run 014 (tweaking log)
  canopy_storage = c(0.15))  # canopy_storage - Interception: the canopy holds up to canopy_storage * LAI mm of the rain of a day, which evaporates (at most at the Priestley-Taylor rate of the radiation absorbed by the canopy). NA: none. (rsofun 0930980) 0.15 since run 007 (CINTRL from Brook90 http://www.ecoshift.net/brook/defin.html#CINTRL).

## params_species ----
# PFTs of the D-BEN Phase 1 site simulations with BiomeE (https://github.com/geco-bern/DBEN, commit ec02eb8,
# analysis/01_DBEN_biomee_{FIN,BIA,BCI}.R), named by the PFT types of BiomeESS (TmE, TmD, TrE, TrD, C3G, C4G)
# and numbered by their D-BEN PFT (the C4 grass, PFT8 at BCI, is renumbered to 9):
#   PFT2_TmE  Picea abies, shade-tolerant needleleaf evergreen             (D-BEN FIN)
#   PFT3_TmD  broadleaf deciduous                                          (D-BEN BIA, mix of shade-tolerant and -intolerant)
#   PFT5_TrE  tropical broadleaf evergreen                                 (D-BEN BCI, mix of shade-tolerant and -intolerant)
#   PFT7_TrD  tropical broadleaf deciduous                                 (D-BEN BCI)
#   PFT8_C3G  C3 grass                                                     (D-BEN BIA)
#   PFT9_C4G  C4 grass                                                     (D-BEN BCI)
# D-BEN's pairs of a shade-intolerant and a shade-tolerant PFT are merged: with the P-model, leaf N (LNbase) does
# not set the photosynthetic capacity as in D-BEN (Vmax), so the shade-intolerant PFT lost its faster growth in
# full light.
#   PFT3_TmD: D-BEN PFT3_TmD (Betula pendula) and PFT4_TmD (Carpinus betulus/Tilia cordata). The values of PFT4_TmD
#     (mortrate_d_c 0.02, rho_wood 350, LNbase 0.7e-3; PFT3_TmD: 0.03, 320, 0.8e-3), the climatic range of PFT3_TmD
#     (which includes that of PFT4_TmD: Tc -17 to 15.5, GDD5 >= 1200).
#   PFT5_TrE: D-BEN PFT5_TrE and PFT6_TrE. The values of PFT6_TrE (mortrate_d_c 0.02, LNbase 0.6e-3; PFT5_TrE:
#     0.04, 0.8e-3), except LAI_light 3.8 of PFT5_TrE (PFT6_TrE: 4.0).
# All PFTs are initialised in every gridcell (init_cohort) where their bioclimatic limits allow them to establish
# (tkmin_surv, tkmin_est, tkmax_est, gdd5min_est below), and compete. Scalars apply to all PFTs.
# Differences to the D-BEN runs (older rsofun):
#   - tk_crit, tk_crit_on: D-BEN's tc_crit, tc_crit_on (deg C) converted to K. (D-BEN compared the deg C values
#     with temperatures in K, so its deciduous PFTs never shed their leaves.)
#   - LAI_light: D-BEN's lAImax. (D-BEN overwrote lAImax every year with LAI_light = 3.5 for all PFTs;
#     rsofun 722d0c5 ignores lAImax.)
#   - mortrate_d_c: D-BEN's value per PFT. D-BEN used it only for grasses; its canopy trees died at
#     par_mort * DBH^1.5 with one value per site (BCI 0.105, BIA 0.15, FIN 0.11). In rsofun 722d0c5 mortrate_d_c
#     takes the place of par_mort, so the trees here die more slowly than in D-BEN.
#   - pt = 1 (C4): with method_photosynth = "pmodel" since rsofun 9cdd1a1 (run 025); before, C4G was C3.
#   - P-model parameters (D-BEN's rsofun hard-coded its own): kphio, beta, kc_jmax as before Paredes et al. (2025),
#     kphio_par_a, kphio_par_b, rd_to_vcmax of the previous DBEN_global setup (see below)
#   - kept from the previous DBEN_global setup: A_mort, B_mort, and parameters that are unused (NA).
params_biomee$params_species <- tibble::tibble( # From documentation: ?rsofun::biomee_gs_leuning_drivers and ?rsofun::biomee_p_model_drivers:
  #                 TmE     TmD     TrE     TrD     C3G     C4G
  species       = c("PFT2_TmE", "PFT3_TmD", "PFT5_TrE", "PFT7_TrD", "PFT8_C3G", "PFT9_C4G"), # NOTE: ensure this ordering is kept everywhere

  # Plant type:
  lifeform      = c(1,      1,      1,      1,      0,      0),     # lifeform:  Integer set to 0 for grasses and 1 for trees.
  phenotype     = c(1,      0,      1,      0,      0,      0),     # phenotype: Integer set to 0 for deciduous and 1 for evergreen.
  pt            = c(0,      0,      0,      0,      0,      1),     # pt:        Integer indicating the type of plant according to photosynthesis: 0 for C3; 1 for C4
  # Root parameters
  alpha_FR      = 1.2,                 # alpha_FR:  Fine root turnover rate (year\eqn{^{-1}}).
  rho_FR        = 200,                 # rho_FR:    Material density of fine roots (kg C m\eqn{^{-3}}).
  # root_r of TmD 1.5E-4 since run 016 (tweaking log): thinner roots give TmD the same root area (water uptake) for
  # about half the C (SRA = 2 / (root_r * rho_FR)). Angiosperms evolved thinner fine roots with more length per C than
  # the older lineages incl. conifers (Comas et al. 2012, Int. J. Plant Sci. 173, 584-595; Ma et al. 2018, Nature 555,
  # 94-97); the factor 2 is tuned (FIA shares of the transect), not measured.
  # root_r of C3G and C4G 1.5E-4 since run 024, see phiRL.
  #                 TmE     TmD     TrE     TrD     C3G     C4G
  root_r        = c(2.9E-4, 1.5E-4, 2.9E-4, 2.9E-4, 1.5E-4, 1.5E-4), # root_r:    Radius of the fine roots, in m.
  # root_zeta: used with pmodel only by the water limitation (soilm_thetastar, soilm_betao): root fractions of the
  #   soil layers (0-0.05, 0.05-0.5, 0.5-2 m), which weight their water in the GPP stress and share the water of a
  #   layer among the cohorts. Vertical root distribution of the biome of each PFT, Jackson et al. (1996, Oecologia
  #   108, 389-411, cumulative root fraction 1 - beta^(depth in cm)): root_zeta = -1 / ln(beta) cm. Boreal forest
  #   (beta 0.943, 0.17 m; TmE is Picea abies of D-BEN FIN; temperate conifer forest: 0.976, 0.41 m), temperate deciduous
  #   forest (0.966), tropical evergreen (0.962) and deciduous forest (0.961), temperate grassland (0.943), tropical
  #   grassland/savanna (0.972 NOTE: this includes trees). 95% of the roots are above 3 root_zeta
  #                 TmE     TmD     TrE     TrD     C3G     C4G
  root_zeta     = c(0.41,   0.29,   0.26,   0.25,   0.17,   0.35),  # root_zeta: e-folding parameter of root vertical distribution, in m.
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
  #                 TmE     TmD     TrE     TrD     C3G     C4G
  # tk_crit of TmD 10 deg C since run 017 (tweaking log), the rsofun / BiomeE default (283.16 K): with D-BEN's 15 deg C
  # (never active in D-BEN, see above), the smoothed temperature (tk_pheno) fell below it in summer cold spells: leaf-off
  # in Jun-Aug in 53-97% of the years 1991-2020 in the European, Vermont, Bartlett and boreal cells, then leaf-on at the
  # next warm spell (120 GDD since leaf-off, tk_pheno > 12 deg C), also in autumn; such leaves stay until the next
  # leaf-off (gdd > gdd_crit + 600 since the last one): TmD kept its leaves in 60-87% of the winters (emulation on the
  # transect drivers). With 10 deg C: summer leaf-off only in the boreal cells, Bern and Niwot Ridge (3-33%).
  # tk_crit and tk_crit_on of C3G 3 deg C and gdd_crit 20 since run 028 (before 12, 10 and 80): GDD5 of the tundra cells is
  # only 190-460, the old values left too little of the season for C3G to grow.
  tk_crit       = c(NA,     10,     NA,     15,     3,      12) + 273.15, # NOTE ***unused*** if evergreen tc_crit:       Critical temperature triggerng offset of phenology, in Kelvin.
  tk_crit_on    = c(NA,     12,     NA,     12,     3,      10) + 273.15, # NOTE ***unused*** if evergreen tc_crit_on:    Critical temperature triggerng onset of phenology, in Kelvin.
  # gdd_crit of TmD 200 since run 018 (tweaking log): GDD count from leaf-off, so with 120 two warm weeks after leaf-off
  # in autumn sufficed for new leaves (with tk_crit 10 deg C still in 0-37% of the years, most in the warmest cells:
  # Walker Branch, Morgan Monroe, E_USA), which stay until the next leaf-off; with 200 in 0-10% (except Niwot Ridge).
  # Spring leaf-on 0-6 days later (Morgan Monroe day 95, Hainich 122, Bartlett 143; emulation on the transect drivers).
  gdd_crit      = c(NA,     200,    NA,     120,    20,     80),    # gdd_crit:      Critical value of GDD5 for turning ON growth season.
  # days_dormant_min of TmD 60 since run 019 (tweaking log; rsofun 4500de7), as Days_thld of BiomeESS (Weng): leaf-on,
  # and the GDD for it (gdd_crit), only 60 days after leaf-off. With tk_crit 10 deg C and gdd_crit 200 TmD still put
  # out new leaves after leaf-off in warm autumns and kept them through the winter (Morgan Monroe: 2 of the 30
  # winters 1991-2020; emulation on the transect drivers: 0-10% of the years in the temperate cells). 0: no minimum.
  # C3G and C4G 60 since run 024, for the same reason.
  days_dormant_min = c(NA,  60,     NA,     0,      60,     60),    # days_dormant_min: Minimum dormancy after leaf-off before leaf-on (and the GDD for it), in days.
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
  #                 TmE     TmD     TrE     TrD     C3G     C4G
  seedlingsize  = c(0.05,   0.05,   0.05,   0.05,   0.01,   0.02),  # seedlingsize Initial size of seedlings, in kg C per individual.
  maturalage    = c(5,      5,      5,      5,      0,      0),     # maturalage  Age at which trees can reproduce (years).
  v_seed        = c(0.1,    0.1,    0.1,    0.1,    0.1,    0.3),   # v_seed      Fraction of G_SF to G_F.
  # Mortality parameters
  # mortrate_d_c of TmE and TmD 0.05 since run 021 (tweaking log; D-BEN: 0.01, 0.02): canopy trees die at
  # mortrate_d_c * DBH^1.5 + 0.01 per year (DBH in m). With D-BEN's values, wood stayed 52-60 years in the temperate
  # and boreal cells (tropics 38-57) and their biomass was 1.3-2.2x what their NPP error explains (ForC biomass / NPP);
  # with 0.05: 38-40 years. D-BEN's canopy trees died at par_mort * DBH^1.5 with par_mort 0.11 (FIN), 0.15 (BIA).
  #                 TmE     TmD     TrE     TrD     C3G     C4G
  mortrate_d_c  = c(0.05,   0.05,   0.02,   0.02,   0.05,   0.20),  # mortrate_d_c: Canopy tree mortality rate of class DBH==1m (year\eqn{^{-1}}). Other classes are scaled with DBH^1.5. Grasses: canopy mortality rate. (see NOTE above)
  # mortrate_d_u, A_mort, B_mort: BiomeE defaults (Weng et al. 2015), kept after run 021 (tests in scratch, no run ID):
  # understory trees die at mortrate_d_u * (1 + A_mort * exp(B_mort * DBH)) / (1 + exp(B_mort * DBH)) + 0.01 per year
  # (DBH in m): 0.385 at DBH 0, 0.087 at 10 cm. Lower values (mortrate_d_u 0.05 or 0.03, A_mort 2, both) worsened the
  # score over all observations (0.478 -> 0.479-0.495) and FIA (56 -> 60-67 points; TmE gained) and did not fill the
  # 2.5-12.7 cm class (FIA 650-1160 stems ha-1 in Vermont, West Virginia, San Juan; model 0-700 depending on the timing
  # of recruitment waves): the understory seedlings (DBH 0.6 cm) only piled up (Vermont 23000 -> 139000 ha-1), as they
  # do not grow under the closed canopy (0.01-0.05 cm yr-1, NPP about 0).
  mortrate_d_u  = 0.075,               # mortrate_d_u: Understory tree mortality rate (year\eqn{^{-1}}).
  A_mort        = 9.0,                 # (using BiomeEP default of 9.0)          # (1+A)/2*mortrate_d_u = mortality of smallest saplings.                      # A coefficient in understory mortality rate correction, year-1 (deathrate = mortrate_d_u * (1+A*exp(B*DBH))/(1+exp(B*DBH)))
  B_mort        = -60,                 # (using BiomeEP default of -60.0)        # (B*DBH) produces slope and position of decrease of understory mortality      # B coefficient in understory mortality rate correction, m-1 (deathrate = mortrate_d_u * (1+A*exp(B*DBH))/(1+exp(B*DBH)))
  # bioclimatic limits (rsofun 90126ba; NA = no limit): LPJ, Sitch et al. (2003), Table 2, of the LPJ PFTs whose
  # ranges each PFT covers here. Compared with 20-year running means of the gridcell (starting with the mean of the
  # first 20 simulation years): mean temperature of the coldest month (Tc) and growing degree days above 5 deg C
  # (GDD5). Below tkmin_surv all cohorts of a PFT die; a PFT is seeded at the start and recruits only within all
  # four limits.
  #   PFT2_TmE   BoNE + TeNE (the only needleleaf evergreen): Tc -32.5 (BoNE) to 22 (TeNE), GDD5 >= 600 (BoNE)
  #   PFT3_TmD   BoBS + TeBS (the only temperate deciduous):  Tc <= 15.5 (TeBS), GDD5 >= 350 (BoBS)
  #   PFT5_TrE   TrBE, PFT7_TrD TrBR:                         Tc >= 15.5
  #   PFT9_C4G   not LPJ (Tc >= 15.5) since run 026:          GDD5 >= 3000 (tuned), as C4 grasses also grow where winters
  #              are cold but summers hot (Great Plains, Central Australia: Tc 11, GDD5 5800)
  #   PFT8_C3G   C3:                                          Tc <= 15.5
  #                 TmE     TmD     TrE     TrD     C3G     C4G
  tkmin_surv    = c(-32.5,  NA,     15.5,   15.5,   NA,     NA)   + 273.15, # tkmin_surv:  Minimum Tc for survival, in K.
  tkmin_est     = c(-32.5,  NA,     15.5,   15.5,   NA,     NA)   + 273.15, # tkmin_est:   Minimum Tc for establishment, in K.
  tkmax_est     = c(22,     15.5,   NA,     NA,     15.5,   NA)   + 273.15, # tkmax_est:   Maximum Tc for establishment, in K.
  gdd5min_est   = c(600,    350,    NA,     NA,     NA,     3000),           # gdd5min_est: Minimum GDD5 for establishment, in K d.
  # Leaf parameters
  #                 TmE     TmD     TrE     TrD     C3G     C4G
  LMA           = c(0.14,   0.025,  0.07,   0.03,   0.025,  0.025), # Leaf mass per unit area (kg C m\eqn{^{-2}}).
  # LAI_light of C3G 1.0 (before 2.0) since run 029 (tweaking log), for the tundra: too low for temperate grasslands.
  LAI_light     = c(3.5,    3.2,    3.8,    3.5,    1.0,    2.5),   # LAI_light: Maximum LAI limited by light. (D-BEN's lAImax, see NOTE above)
  rho_wood      = c(300,    350,    300,    350,    120,    120),   # rho_wood: Wood density, in kg C m\eqn{^{-3}}.
      # NOTE: improvement could use PFT specificatioin: tribble(# Table 1: 10.5194/gmd-15-8153-2022)
      # NOTE: improvement could use PFT specificatioin:   ~species,                                 ~lifeform, ~phenotype, ~pt, ~LMA,   ~Lmax0(LAI_light), rho_wood, alpha_HT, T0c,       beta0D,
      # NOTE: improvement could use PFT specificatioin:   "Temperate/boreal evergreen needleleaf",   1,          1,         0,   0.14,   4.8,              300,      30,       273 + -80, 0,
      # NOTE: improvement could use PFT specificatioin:   "Temperate/boreal deciduous broadleaf",    1,          0,         0,   0.025,  4.5,              350,      30,       273 +  15, 0,
      # NOTE: improvement could use PFT specificatioin:   "Tropical evergreen broadleaf",            1,          1,         0,   0.07,   4.8,              360,      30,       273 +  15, 0,
      # NOTE: improvement could use PFT specificatioin:   "Tropical drought deciduous broadleaf",    1,          0,         0,   0.03,   4.5,              250,      30,       273 +  15, 0.2,
      # NOTE: improvement could use PFT specificatioin:   "Boreal deciduous needleleaf",             1,          0,         0,   0.03,   4.0,              300,      30,       273 +  15, 0.0,
      # NOTE: improvement could use PFT specificatioin:   "Cold shrub",                              1,          0,         0,   0.025,  3.0,              360,      20,       273 +  15, 0.1,
      # NOTE: improvement could use PFT specificatioin:   "Arid shrub",                              1,          0,         0,   0.03,   3.0,              360,      20,       273 +  15, 0.1,
      # NOTE: improvement could use PFT specificatioin:   "C3 grass",                                0,          0,         0,   0.025,  2.5,              90,       10,       273 +  5,  0.2,
      # NOTE: improvement could use PFT specificatioin:   "C4 grass",                                0,          0,         1,   0.025)  2.5,              90,       10,       273 +  5,  0.2,
  LNbase        = c(0.5,    0.7,    0.6,    0.7,    1.0,    0.7) * 1E-3, # LNbase:   Basal leaf N per unit area, in kg N m\eqn{^{-2}}.
  leafLS        = NA,                  # NOTE: ***unused*** leafLS:
  CNleafsupport = 80,                  # CNleafsupport: TODO
  taperfactor   = 0.75,                # taperfactor:
  lAImax        = NA,                  # NOTE: ***unused***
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
  # phiRL of TmE and TmD 1.5 since run 015 (tweaking log): with 3.5, the fine roots of the temperate cells were
  # 620-660 g dry mass m-2, about twice the observed means of Norway spruce (297), Scots pine (277) and beech (389)
  # (Finer et al. 2007, Plant Biosystems 141, 394-405). TrE, TrD stay at 3.5:
  # their fine roots are then about 3.6 Mg C ha-1, below the mean of 47 tropical rainforest plots, 5.57 Mg C ha-1 in
  # 0-30 cm (lowland 0.85-24.3; Huaraca Huasco et al. 2021, Global Change Biology 27, 3657-3680); 1.5 would give about
  # 1.5 Mg C ha-1. Grasses: 1.5 since run 024, with root_r 1.5E-4: with 3.5, C3G did not live in the grassland cells
  # even without trees (GPP about 0). C3G 0.75 since run 029: with LAI_light 1.0 and phiRL 1.5 it died in the tundra.
  # All tuned, not measured (tundra plants have many roots: a low phiRL stands for other costs that are too high).
  #                 TmE     TmD     TrE     TrD     C3G     C4G
  phiRL         = c(1.5,    1.5,    3.5,    3.5,    0.75,   1.5),   # phiRL:     Ratio of fine root to leaf area.
  # kphio, beta, kc_jmax ("hybrid" set of the transect test of the rsofun branch DBEN_global_biogeography): the values
  # before Paredes et al. (2025; 0.08, 187.5, 0.58): kphio of D-BEN, beta and kc_jmax the P-model defaults of the
  # Stocker et al. (2020) setup. With kc_jmax = 0.58 the light use efficiency is 0 where the P-model's m <= kc_jmax,
  # i.e. at high temperature and VPD or low CO2, which left the hottest cells bare (Amazon, N_Australia). kphio_par_a,
  # kphio_par_b stay those of Paredes et al. (2025): on that transect they gave the lowest GPP in the cold cells.
  # kphio of TrE 0.06 since run 012 (tweaking log): the light use (GPP per PPFD) of the wet tropical forests (Amazon,
  # Borneo, Paracou) is 0.22-0.26 g C mol-1 observed, but 0.16-0.17 simulated as in all other forests, so their GPP was
  # 0.62-0.77 of ForC; the P-model has no diffuse light, which raises the light use under clouds. Not for TrD (savannas).
  # kphio of TmD 0.06 since run 020 (tweaking log): alone at the deciduous towers (US-MMS, DE-Hai, US-Bar), TmD had
  # leaf-on and -off within 2 weeks of observed, but a summer GPP peak of 7.9-8.2 g C m-2 d-1 (observed 10.0-12.7), so
  # 66-79% of the annual GPP (with 0.06: 9.5-9.8, 80-95%), and lost against TmE everywhere (TmD GPP per crown area
  # 62-79% of TmE in the same cell, run 019).
  # C4G since run 025: kphio and beta of C4 plants. The yield is kphio * 8 * (-0.008 + 0.00375 T - 0.000058 T^2), at most
  # 0.42 kphio (at 32 deg C; kphio_par_a, kphio_par_b not used). 0.125 is the calibrated yield, but gave 2x the observed
  # GPP where C4G grows (N_Australia 4.2 kg C m-2 yr-1, observed 2.1; score 0.58), so 0.075 (tuned). beta: 1/9 of C3, as
  # in pyrealm; it gives ci/ca of 0.4-0.6 (Scott & Smith 2022, JAMES 14, e2021MS002470: 0.56 at 25 deg C and 1 kPa).
  #                 TmE     TmD     TrE     TrD     C3G     C4G
  kphio         = c(0.05,   0.06,   0.06,   0.05,   0.05,   0.075), # D-BEN   # kphio:     Quantum yield efficiency \eqn{\varphi_0}, in mol mol\eqn{^{-1}}. (D-BEN: 0.05 without temperature dependence, i.e. kphio_par_a = 0)
  kphio_par_a   = -0.001,              # Paredes et al., 2025   # kphio_par_a:     ...
  kphio_par_b   = 27.5,                # Paredes et al., 2025   # kphio_par_b:     ...
  beta          = c(146,    146,    146,    146,    146,    146/9), # Stocker et al., 2020; C4: 1/9 of C3 (see above)   # beta :     ...
  rd_to_vcmax   = 0.014,               # Aitken et al., 2015    # rd_to_vcmax:     ...
  kc_jmax       = 0.41,                # Stocker et al., 2020   # kc_jmax:     ...
  # water limitation of the P-model (rsofun c3525ce; NA = off: no GPP reduction, no transpiration): GPP times the
  # stress function of the P-model (Stocker et al., 2020) of the plant-available water of the root zone (root_zeta)
  # in mm, out of the capacity (FLDCAP - WILTPT) * 2000 mm (per gridcell, see below). As the P-model without BiomeE
  # (Stocker et al., 2020): 0.6 * 240 mm and 0
  soilm_thetastar = 144,               # soilm_thetastar: plant-available water of the root zone below which GPP is reduced (mm), capped at the capacity
  soilm_betao     = 0,                 # soilm_betao:     GPP reduction factor at zero plant-available water (-)
)

## init_cohort ----
# initcohort    <- rsofun::biomee_gs_leuning_drivers$init_cohort[[1]]    # TODO: define this for PROFOUND
# one initial cohort of each PFT (scalars apply to all of them)
params_biomee$init_cohort <- tibble::tibble(                   # From documentation: ?rsofun::biomee_gs_leuning_drivers:
  # init_n_cohorts = 1, # TODO remove this later
  init_cohort_species = seq_len(nrow(params_biomee$params_species)), # init_cohort_species - Index of a species described in param_species.
  init_cohort_nindivs = 0.05,          # init_cohort_nindivs - Initial individual density, in individuals per m\eqn{^{2}}.
  init_cohort_bl      = 0,             # init_cohort_bl      - Initial biomass of leaf, in kg C per individual.
  init_cohort_br      = 0,             # init_cohort_br      - Initial biomass of fine root, in kg C per individual.
  init_cohort_bsw     = 0.05,          # init_cohort_bsw     - Initial biomass of sapwood, in kg C per individual.
  init_cohort_bHW     = 0,             # init_cohort_bHW     - Initial biomass of heartwood, in kg C per individual.
  init_cohort_seedC   = 0,             # init_cohort_seedC   - Initial biomass of seed, in kg C per individual.
  init_cohort_nsc     = 0.05)          # init_cohort_nsc     - Initial non-structural biomass, in kg C per individual.

## init_soil ----
params_biomee$init_soil <- tibble::tibble(                     # From documentation: ?rsofun::biomee_gs_leuning_drivers:
  init_fast_soil_C = 0.01,                                     # init_fast_soil_C - Initial fast soil carbon, in kg C m\eqn{^{-2}}.
  init_slow_soil_C = 0.001,                                    # init_slow_soil_C - Initial slow soil carbon, in kg C m\eqn{^{-2}}.
  init_Nmineral    = 0.015,                                    # init_Nmineral    - Mineral nitrogen pool, in kg N m\eqn{^{-2}}.
  N_input          = 8e-04)                                    # N_input          - Annual nitrogen input to soil N pool, in kg N m\eqn{^{-2}} year\eqn{^{-1}}.

## Soil water capacity per gridcell ----
# The soil of BiomeE is 2 m deep (layers of 0.05, 0.45 and 1.5 m) and holds (FLDCAP - WILTPT) * 2000 mm of
# plant-available water. With WILTPT = 0: FLDCAP = whc / 2000 mm, at most FLDCAP_max, from the rooting zone water
# storage capacity whc of Stocker et al. (2023, Nat. Geosci. 16, 250-256), aggregated to 0.5 deg by
# data-raw/proc_whc_stocker.sh (mean of the 0.05 deg values). Median whc 211 mm (FLDCAP 0.105); 75 of the 67420
# cells of the drivers have whc > 2000 mm (after filling). Gridcells without whc (2467 cells: deserts, Arctic, coasts,
# gaps) take the whc of the nearest cell with one.
params_soil_whc <- list(
  file       = here::here("data", "whc_stocker_2023", "whc_stocker2023_0.5deg.nc"),
  var        = "whc",
  depth_mm   = 2000,      # soil depth of BiomeE (sum of the layer thicknesses), mm
  FLDCAP_max = 1.0)

## forcing ----
# VPD of the forcing (set_params_biomee(); recorded with the outputs). rsofun's P-model expects the daytime mean
# (rsofun ?p_model_drivers: "Daytime average vapour pressure deficit"), for the acclimation of chi and for the
# transpiration of BiomeE (1.6 GPP VPD / (ca (1 - chi))):
#   "24h"        column vpd of the drivers: the 24-hour mean of the 6-hourly CRU-JRA values (runs up to 005)
#   "radiation"  column vpd_day of the drivers: the daytime mean, the 6-hourly values weighted by radiation
#                (data-raw/proc_crujra_daily.sh; 1.0-1.3x the daytime VPD of FluxDataKit towers, median 1.1)
#   "tmax"       estimate from temp, tmax and vpd (daytime_vpd(); run 006: 1.4-2.0x the towers, too high)
params_forcing <- list(
  vpd = "radiation")   # since run 008 (tweaking log)

# Daytime mean VPD (Pa) from the 24-hour mean temperature temp (deg C), daily maximum tmax (deg C) and 24-hour mean
# VPD vpd (Pa): the vapour pressure e = esat(temp) - vpd held over the day, the daytime mean temperature that of a
# sinusoidal diurnal cycle, temp + 2/pi (tmax - temp), esat of the Magnus formula of data-raw/proc_crujra_daily.sh;
# at least the 24-hour mean.
daytime_vpd <- function(temp, tmax, vpd){
  esat  <- \(tc) 611.0 * exp(17.27 * tc / (tc + 237.3))
  e     <- pmax(esat(temp) - vpd, 0)
  t_day <- temp + 2 / pi * pmax(tmax - temp, 0)
  pmax(esat(t_day) - e, vpd)
}

# whc (mm) of gridcells at (lon, lat), the centres of cells of the 0.5 deg grid of params_soil_whc$file; cells
# without a value take that of the nearest cell with one (great-circle distance)
whc_of_cells <- function(lon, lat, file = params_soil_whc$file, var = params_soil_whc$var){
  if (!file.exists(file)) stop("missing ", file, ": run data-raw/proc_whc_stocker.sh")
  nc <- ncdf4::nc_open(file); on.exit(ncdf4::nc_close(nc))
  glon <- as.vector(ncdf4::ncvar_get(nc, "lon")); glat <- as.vector(ncdf4::ncvar_get(nc, "lat"))
  x    <- ncdf4::ncvar_get(nc, var)                                   # [lon, lat]
  i <- match(round(lon, 3), round(glon, 3)); j <- match(round(lat, 3), round(glat, 3))
  if (anyNA(i) || anyNA(j)) stop("gridcells not on the grid of ", file, ": ",
                                  paste(utils::head(paste(lon, lat)[is.na(i) | is.na(j)], 5), collapse = ", "))
  whc <- x[cbind(i, j)]
  if (anyNA(whc)) {
    ok   <- which(!is.na(x), arr.ind = TRUE)
    vlon <- glon[ok[, 1]] * pi / 180; vlat <- glat[ok[, 2]] * pi / 180; vx <- x[ok]
    for (k in which(is.na(whc))) {
      cosd   <- sin(lat[k] * pi / 180) * sin(vlat) + cos(lat[k] * pi / 180) * cos(vlat) * cos(vlon - lon[k] * pi / 180)
      whc[k] <- vx[which.max(cosd)]                                  # largest cosine = smallest distance
    }
  }
  whc
}

# Set these parameters in all rows (gridcells) of rsofun BiomeE drivers (columns in the order of rsofun), FLDCAP
# per gridcell (from site_info$lon, $lat), and the VPD of params_forcing
set_params_biomee <- function(drivers){
  stopifnot(params_forcing$vpd %in% c("24h", "radiation", "tmax"))
  if (params_forcing$vpd != "24h") {
    need <- if (params_forcing$vpd == "radiation") "vpd_day" else "tmax"
    drivers$forcing <- lapply(drivers$forcing, \(f) {
      if (!need %in% names(f)) stop("params_forcing$vpd = \"", params_forcing$vpd, "\" needs the column ", need,
                                    " in the forcing (drivers of step 01, from data-raw/proc_crujra_daily.sh)")
      dplyr::mutate(f, vpd = if (params_forcing$vpd == "radiation") vpd_day else daytime_vpd(temp, tmax, vpd))
    })
  }
  for (nm in names(params_biomee)) drivers[[nm]] <- rep(list(tibble::as_tibble(params_biomee[[nm]])), nrow(drivers))
  whc    <- whc_of_cells(purrr::map_dbl(drivers$site_info, "lon"), purrr::map_dbl(drivers$site_info, "lat"))
  FLDCAP <- pmin(whc / params_soil_whc$depth_mm + params_biomee$params_tile$WILTPT, params_soil_whc$FLDCAP_max)
  drivers$params_tile <- purrr::map2(drivers$params_tile, FLDCAP, \(p, f) dplyr::mutate(p, FLDCAP = f))
  dplyr::relocate(drivers, dplyr::any_of(c("sitename", "site_info", names(params_biomee), "forcing")))
}

# What a run of step 02 used, stored with its D-BEN outputs (attribute "provenance"): these parameters, the
# whc file of FLDCAP (with its MD5 sum), the forcing settings, the rsofun commit, and the commit of this project
# ("-dirty": with uncommitted changes; NA: git not available)
biomee_provenance <- function(){
  desc <- utils::packageDescription("rsofun")
  git  <- tryCatch(system2("git", c("-C", here::here(), "describe", "--always", "--dirty", "--abbrev=12"),
                           stdout = TRUE, stderr = FALSE),
                   error = \(e) NA_character_, warning = \(w) NA_character_)
  whc  <- c(file = basename(params_soil_whc$file), params_soil_whc[names(params_soil_whc) != "file"],
            md5 = unname(tools::md5sum(params_soil_whc$file)))
  list(params_biomee = params_biomee, soil_whc = whc, forcing = params_forcing, rsofun = desc$RemoteSha %||% desc$Version,
       git = git[1])
}

#### Parameter tweaking log
# Manual tweaking of the PFT parameters, checked with the transect test against the observations of data/validation/
# (analysis/02a_testrun_transect.R: ForC, FluxDataKit, ORNL NPP, FIA) and with global simulations (step 02, maps of step 04).
#   - After each change, run the transect: sbatch analysis/02a_testrun_transect.sh. The run gets the next run ID,
#     <NNN>_<commit> (<commit>: git commit of this project, "-dirty" with uncommitted changes, which the run saves
#     in git_diff.patch), and is compared with the previous run; outputs in data/outputs_biomeEP/transect/<run ID>/.
#   - Log every transect run and global simulation below, the newest last: a heading line
#       <run ID> (<date>, rsofun <commit>, <minutes> min on <cores> cores): <what changed, compared with which run>
#     (global simulation: its run name <sim>_<commit>, e.g. D1_bee0961, instead of the run ID), then at most 7 very concise bullet points on how
#     the transect compares with the observations (summary.txt, forc.png, fdk.png), or how the global patterns look
#     (maps of step 04).
#   ForC score: mean |ln(sim/obs)| over the 31 ForC medians of GPP, NPP, Rh, AGB and biomass (no soil C, no Yakutia)
#     of the first 25 cells (the transect of the runs 001-004).
#   From run 005 (transect of 50 cells): also the score over all observations (summary.txt "all:"): mean |ln(sim/obs)|
#     per cell, source and variable, each capped at ln 10 (ForC as above, but each site for its nearest cell;
#     FluxDataKit GPP and ET of the matched weeks; ORNL NPP, and AGB of grassland and tundra), its parts per source
#     and per biome group, and the PFT composition against FIA (TmE and TmD shares of the tree C, percentage points).
#
# 001_5877f39 (2026-12-10, rsofun 90126ba, 0.9 min on 12 cores): setup of 5877f39 (6 PFTs, LMA of Weng et al. 2022, tf_base 1); first run
#   - ForC score 0.54 (GPP 0.29, NPP 0.61, Rh 0.60, AGB/biomass 0.59).
#   - PFTs: TrE5 100% in all 7 tropical forest cells, TmE2 100% elsewhere; Sahel, deserts, Yakutia, tundra bare.
#   - GPP low in the wet tropics (Amazon 0.64, Borneo 0.79), high in N_Australia 1.25, SE_China 1.30, Canada 1.45.
#   - NPP and Rh too high nearly everywhere (NPP 1.3-2.8, Rh 1.3-2.9; Amazon NPP 0.97): CUE too high.
#   - AGB: wet tropics 1.1-1.25, FIN 1.3, E_USA 1.6, SE_China 2.0, Canada 2.0, BCI 2.9, Miombo 3.6.
#   - Soil C too high in temperate cells (E_USA 2.3, Spain 5.4, Bern 11.7); Yakutia bare (ForC: larch, AGB 5.2).
# 002_a3faa4f (2026-12-10, rsofun 90126ba, 0.9 min on 12 cores): tf_base 1 -> 1.5, compared with 001
#   - ForC score 0.54 -> 0.39 (GPP 0.29, NPP 0.47, Rh 0.39, AGB/biomass 0.39).
#   - GPP -0 to -3%; CUE (NPP/GPP) 0.55-0.64 -> 0.42-0.53; plant C -8 to -42% (California -64%), soil C -23 to -46%.
#   - PFTs: TrD7 replaces TrE5 in Amazon, BCI, N_Australia (TrE5 stays in Congo, Borneo, Cerrado, Miombo).
#   - Kazakh_steppe now bare (plant C 10.3 -> 0); other bare cells unchanged.
#   - NPP still too high outside the wet tropics (E_USA 2.0, Bern 1.8, Canada 2.1, Miombo 2.2; Amazon 0.73).
#   - AGB: wet tropics 0.84-1.12, Canada 1.15, E_USA 1.2, SE_China 1.4, BCI 2.7, Miombo 3.0.
# 003_098c4ac (2026-12-10, rsofun cb629cd, 0.9 min on 12 cores): turnover of deciduous leaves older than leafLS (rsofun 5a5e010), vs. 002
#   - ForC score 0.39 -> 0.40 (GPP 0.29, NPP 0.47, Rh 0.38, AGB/biomass 0.39 -> 0.42, from the Amazon).
#   - PFTs: TrE5 again in Amazon, BCI, N_Australia (TrD7 won there only because its leaves never turned over).
#   - Amazon plant C 19.7 -> 12.9 at the same GPP (end of spin-up 13.2 -> 7.3): AGB 0.72, biomass 0.55 of ForC.
#   - BCI AGB 2.7 -> 2.3 of ForC, N_Australia plant C -19%; Congo, Borneo, Cerrado, Miombo unchanged.
#   - Sahel vegetated: TrE5, plant C 1.5 (2.7 before the 1980s drought, 1.0 in 2000-2024), GPP 0.99.
#   - Outside the tropics unchanged; Gobi, Kazakh_steppe, Yakutia, tundra still bare.
# 004_0f10054 (2026-12-10, rsofun 2527d2a, 0.9 min on 12 cores): species_recovery_years
#   5 (PFTs that died out are seeded again every 5 years, rsofun cc69f70a), vs. 003
#   - ForC score 0.40 -> 0.40 (GPP 0.29, NPP 0.47, Rh 0.38, AGB/biomass 0.42); ForC cells change by at most 3%.
#   - Vegetated again: Kazakh_steppe (TmE2, plant C 3.0, GPP 1.2), C_Australia (TmE2, TmD3; 0.8), Gobi (TmE2; 0.4).
#   - Sahel: deeper collapse in the 1980s drought (plant C 0.14 in 2000-2024, 003: 1.05), 0.3 at the end (003: 1.5).
#   - Seeded PFTs stay in some forests: TrD7 22% in Congo, 15% in Borneo, TmE2 13% in Cerrado; grasses still ~0%.
#   - Sahara, Atacama, Yakutia, tundra: the seeded PFTs die within a few years (plant C 0.0).
#   - Rerun with rsofun 2527d2a (231496f: initial tk_pheno no longer read past the end of init_soil): 
#     In 003, this bug changed 9 cells (7 bare; plant C of California and SE_China the same to 3 decimals).
# 005_bee0961 (2026-12-11, rsofun aecdd9c, 1.8 min on 12 cores): baseline of transect v2 (+25 cells: 19 FluxDataKit
#   towers, 5 ORNL NPP areas, 4 FIA cells), no parameter change, vs. 004
#   - First 25 cells identical to 004 (ForC score 0.40). Score over all observations 0.70 (n 102): ForC GPP 0.29,
#     NPP 0.65, Rh 0.84, AGB 0.72; towers GPP 0.54 (median sim/obs 1.01), ET 0.70 (0.64); ORNL NPP 0.93.
#   - Biomes: tropical 0.32, temperate 0.35, mediterranean 0.38, savanna 0.48, desert 0.52, grassland 0.99,
#     boreal 1.33, tundra 2.15.
#   - Temperate and boreal forest towers: GPP 0.86-1.15 of observed, seasonal cycle r 0.91-1.00, but ET only
#     0.35-0.73 (Laegern 0.35, Hyytiala 0.45); Paracou ET 0.52. Niwot Ridge (subalpine) GPP 0.30, ET 0.19.
#   - Grassland and Mediterranean towers are TmE forest: GPP Vaira Ranch 3.2x (no summer drought senescence),
#     Kansas_KFS 1.8x, Puechabon 1.65x, Majadas 1.3x; Rio Mayo steppe plant C 7.5 (ORNL AGB 0.02).
#   - Bare where vegetation is observed: Bonanza Creek (black spruce; ForC biomass 6.3), Imnavait, Toolik Lake.
#   - FIA: TmE 100% in all temperate cells; FIA has 78% TmD in Vermont, 91% in West Virginia (47 points off).
# 006_8294ecc-dirty (2026-12-11, rsofun aecdd9c, 3.5 min on 50 cores): VPD of the forcing the daytime mean
#   (params_forcing$vpd = "daytime", daytime_vpd()) instead of the 24-hour mean, for chi and transpiration, vs. 005
#   - Scores: all 0.70 -> 0.66; ForC (first 25 cells) 0.40 -> 0.36; towers ET 0.70 -> 0.47 (median sim/obs
#     0.64 -> 0.91), GPP 0.54 -> 0.58 (median 1.00).
#   - Forest tower ET: Bartlett 0.94, Hainich 0.96, Morgan Monroe 1.01, Vielsalm 0.91, SE_China 0.96, N_Australia
#     0.93; still low at Hyytiala 0.63, Paracou 0.72, Laegern 0.46 (no interception). Forest GPP 0.9-1.1 of observed.
#   - GPP -2 to -7% in wet forests (lower chi), more in dry cells (water stress): California 1.49 -> 0.73, San_Juan
#     -28%, Majadas -19%, Kazakh_steppe -48%; Sahel 0.21 -> 0.72.
#   - Plant C -5 to -15% in wet forests; dry cells: California 6.4 -> 1.7, Spain 13.0 -> 7.6, Vaira Ranch 27 -> 15,
#     Majadas 12 -> 7. Biomes: temperate 0.35 -> 0.27, savanna 0.48 -> 0.30, mediterranean 0.38 -> 0.30, tropical
#     0.32 -> 0.37 (biomass lower: Amazon plant C 12.8 -> 10.6), boreal, tundra unchanged (bare cells).
#   - Cells up to 208 s (005: 33 s): load of the node (Canada_boreal alone 27 s; 24h VPD 25 s).
#   - But the VPD estimate is too high: 1.4-2.0x the daytime VPD of the towers (FluxDataKit VPD_DAY_F_MDS, 2010),
#     whereas the 24h mean of the cells is 0.7-1.3x and a radiation-weighted mean of the 6-hourly CRU-JRA VPD
#     1.0-1.3x (with the best day-to-day correlation): replace by the latter (data-raw/proc_crujra_daily.sh).
# 007_46c6814-dirty (2026-12-11, rsofun 0930980, 0.7 min on 50 cores): interception of rain by the canopy,
#   canopy_storage 0.15 mm per LAI (new in rsofun; CINTRL of Brook90); VPD the 24h mean again (006 superseded), vs. 005
#   - Scores: all 0.70 -> 0.67; ForC (first 25 cells) 0.40 -> 0.39; towers ET 0.70 -> 0.56 (median sim/obs
#     0.64 -> 0.75), GPP 0.54 -> 0.55.
#   - Tower ET: Bartlett 0.96, Hainich 0.97, Vielsalm 0.97, Morgan Monroe 0.90, SE_China 0.90; still low at Hyytiala
#     0.68, Paracou 0.66, Laegern 0.49. Transpiration and GPP of wet forests unchanged.
#   - Dry cells get less water into the soil: GPP / plant C Kazakh_steppe -18 / -30%, Rio_Mayo -20 / -20%, Majadas
#     -7 / -24%, San_Juan -10 / -16%, Spain -5 / -17%, California -5 / -49%.
#   - Semi-arid cells change state: Sahel GPP 0.21 -> 0.95, Santa Rita +23%, Walnut Gulch -30% (with 0.2: +78%).
#   - Biomes: temperate 0.35 -> 0.30, savanna 0.48 -> 0.45, tropical 0.32 -> 0.30, desert 0.52 -> 0.57; boreal,
#     tundra, grassland unchanged.
#   - A first run with 0.2 mm per LAI (rsofun build of the same change, 0930980 uncommitted): all 0.66, towers ET
#     0.51 (Bartlett, Hainich, Vielsalm 1.03-1.05, Hyytiala 0.73, Paracou 0.70, Laegern 0.52; interception 8-16% of rain).
# 008_46c6814-dirty (2026-12-11, rsofun 0930980, 0.6 min on 50 cores): VPD of the forcing the daytime mean,
#   radiation-weighted from the 6-hourly CRU-JRA values (params_forcing$vpd = "radiation", column vpd_day of
#   data-raw/proc_crujra_daily.sh; 1.24x the 24h mean on average at the transect cells), vs. 007
#   - Scores: all 0.67 -> 0.67; ForC (first 25 cells) 0.39 -> 0.39 (0.394 -> 0.385); towers ET 0.56 -> 0.51 (median
#     sim/obs 0.76), GPP 0.55 -> 0.55 (median 0.98).
#   - Tower ET: Bartlett 1.07, Hainich 1.05, Vielsalm 1.08, Morgan Monroe 1.02, SE_China 1.00, Kansas_KFS 0.99,
#     N_Australia 0.91; still low at Hyytiala 0.75, Paracou 0.76, Laegern 0.54; Puechabon too high (1.37).
#   - More water stress in dry cells: GPP / plant C Kazakh_steppe -51 / -56%, California -23 / -32%, San_Juan
#     -15 / -34%, Vaira Ranch -11 / -20% (GPP 3.2x -> 2.8x of the tower), Majadas (GPP 1.17x -> 1.04x); median of
#     all cells -2% GPP, -6% plant C.
#   - Biomes: temperate 0.30 -> 0.28, mediterranean 0.38 -> 0.34, savanna 0.45 -> 0.41, tropical 0.30 -> 0.32;
#     boreal, tundra, grassland, desert unchanged.
# 009_46c6814-dirty (2026-12-11, rsofun 0930980 + uncommitted interception_frac, 0.6 min on 50 cores): interception
#   during rain, interception_frac 0.02 per LAI (new in rsofun; LPJ value of broadleaf trees); Laegern ET no longer
#   scored (cell not representative: daytime VPD 1.6x the tower's), vs. 008
#   - Scores: all 0.67 -> 0.67; ForC (first 25 cells) 0.385 -> 0.383; towers ET without Laegern 0.50 -> 0.52 (median
#     sim/obs 0.84 -> 0.95), GPP 0.55 -> 0.53. Biomes: tropical 0.32 -> 0.31, savanna 0.41 -> 0.40, temperate
#     0.28 -> 0.29, mediterranean 0.34.
#   - Growing season closer at all forest towers: Paracou Jan-Jun 202 / 210 -> 259 / 290 mm (obs 313 / 313), Bartlett
#     Jul-Sep 152 -> 173 (190), Morgan Monroe 229 -> 248 (249), Hyytiala 111 -> 123 (153). But winter ET of the
#     deciduous towers 2-4x observed (simulated as evergreen TmE): annual Bartlett 1.27, Hainich 1.15, Vielsalm 1.24.
#   - Sweeps (scratch, not logged): interception_frac 0.01 / 0.03: Paracou 0.83 / 0.97, Bartlett 1.18 / 1.35. Soil
#     resistance from the topsoil wetness (Sellers 1992) rejected: closed forests ET 1.4-1.6x (forest floor with the
#     open-air aerodynamic resistance), semi-arid towers unchanged (capped at 20% of the 5 cm top layer per day).
#     soilm_thetastar 200-400 mm: Puechabon Jul-Sep GPP 1.94 -> 1.83x only; kept 144.
#   - Puechabon GPP too high already in spring with a full soil (May-Jun 8-9 g C m-2 d-1): vegetation, not drought
#     stress. Semi-arid towers (ET 0.4, GPP 0.5 of obs in the monsoon): too sparse vegetation, no C4 grass.
#   - Step 1 (water balance) done; left: Hyytiala ET 0.81 (needleleaf interception higher: PFT-specific), winter ET
#     of deciduous forests and dry-tower GPP with the composition (step 5).
# 010_46c6814-dirty (2026-12-11, rsofun cc5e325 + uncommitted growth respiration fix and leaf_off_days, 0.7 min on
#   50 cores): starvation_nsc_fraction 0.01 -> 0 (a cohort dies at the end of a year only with negative NSC), and the
#   rsofun fix (deciduous PFTs no longer respire the growth respiration of the last day of the season every day of
#   their dormancy; alone: all 0.669, temperate cells still TmE 100%), vs. 009
#   - Scores: all 0.67 -> 0.57; ForC (first 25 cells) 0.383 -> 0.381; towers GPP 0.53 -> 0.47, ET 0.52 -> 0.40; ForC
#     biomass 0.93 -> 0.66, NPP 0.65 -> 0.52, Rh 0.81 -> 0.71 (mostly Bonanza Creek). Biomes: boreal 1.32 -> 0.92,
#     desert 0.52 -> 0.54, others the same.
#   - Bonanza Creek vegetated (TmE): GPP 0.83 (tower 0.78), ET 0.71 of the tower, plant C 5.3 (ForC biomass 6.3), AGB
#     5.0 (1.6), NPP 0.44 (0.26), Rh 0.43 (0.10). With 0.01 its TmE seedlings (NPP barely above turnover) died at the end
#     of their 2nd or 3rd year, after every re-seeding; TmE establishes slowly elsewhere too (Hyytiala LAI 0.3 after 100 years).
#   - Side effects, unscored: Kazakh_steppe TmE forest (GPP 0.18 -> 0.90, plant C 0.4 -> 5.2; same with 0.005: no
#     threshold separates it from Bonanza Creek), California plant C 1.6 -> 0.1. Semi-arid towers swing (GPP Walnut
#     Gulch 2.5x, Alice Springs 1.9x, Santa Rita 0.55x of obs), as between sweeps that do not touch them.
#   - Leaf-off of BiomeESS (rsofun, params_tile$leaf_off_days, default NA: unused): with 60 days the leaves now fall
#     in the tundra, but no cell gains vegetation; all 0.571 -> 0.574.
#   - Tundra and Yakutia still bare in all sweeps (tk_crit_on 5 or 8 deg C, kphio_par_a 0: boreal GPP 1.5-1.9x,
#     rd_to_vcmax / 2, seedling NSC 10x, no water stress): GPP per leaf area is realistic, but TmD and C3G rebuild
#     leaves and roots every year and lose half of the roots in autumn, so in 70-110-day seasons they never outgrow
#     the seedling (LAI < 0.02); TmE is excluded there (GDD5 < 600; Yakutia Tc -40). A PFT gap (no tundra shrub, no larch).
#   - Step 2 (cold zone) done. Left: tundra and Yakutia (PFT gap), the grassland and steppe cells as TmE forest.
# 011_53d6aff (2026-12-11, rsofun 644c5cd, 0.7 min on 50 cores): interception_frac removed (canopy_storage 0.15) and
#   rsofun 644c5cd (dormancy respiration fix), vs. 010
#   - Scores: all 0.571 -> 0.565; ForC (first 25 cells) 0.381 -> 0.385; towers ET 0.40 -> 0.34.
#   - Annual ET of the deciduous towers fixed: Bartlett 1.27 -> 1.07, Hainich 1.15 -> 1.04, Vielsalm 1.24 -> 1.08,
#     Morgan Monroe 1.15 -> 1.02; but Paracou 0.91 -> 0.76, Hyytiala 0.81 -> 0.75.
#   - Dry cells gain (less soil evaporation): California GPP 0.18 -> 1.10 of obs, plant C 0.1 -> 2.5; Santa Rita
#     tower GPP 0.55 -> 2.33.
# 012_53d6aff-dirty (2026-12-11, rsofun 644c5cd, 0.6 min on 50 cores): kphio of TrE 0.05 -> 0.06, vs. 011
#   - Scores: all 0.565 -> 0.554; ForC (first 25 cells) 0.385 -> 0.358; ForC GPP 0.31 -> 0.26, AGB 0.65 -> 0.64, Rh
#     0.72 -> 0.76. Biomes: tropical 0.32 -> 0.22, savanna 0.41 -> 0.48.
#   - GPP of the wet tropics (sim/obs): Amazon 0.62 -> 0.74, Borneo 0.77 -> 0.93, Paracou 0.71 -> 0.84 (tower 0.75 ->
#     0.90); plant C +20-70% (Amazon 11.7 -> 19.5 kg C m-2, ForC 23.4). Observed light use (GPP per PPFD) is
#     0.22-0.26 g C mol-1 there, simulated 0.14-0.18 in all forests (no diffuse light in the P-model).
#   - Sweeps (scratch, not logged): LAI_light TrE / TrD 4.8 / 4.5 (all 0.569; tropical plant C -10 to -30%) or all trees
#     at Weng 2022 (0.588); kphio 0.06 for all PFTs (0.591; temperate and boreal GPP 1.1-1.4x); TrE + TrD 0.065
#     (0.558; savanna 0.51), TrE 0.065 (0.557). kphio_par_a / _b kept: temperate and boreal GPP level and seasonal
#     cycle good (r_season 0.91-1.00).
#   - Savannas (TrE 78-100%) more productive: N_Australia GPP 1.13 -> 1.24, Miombo biomass 3.1x ForC: composition (step 5).
#   - Step 3 (GPP level) done. Left: Canada_boreal ForC GPP 1.42, SE_China 1.26, Puechabon 1.51, Niwot 0.44.
#   - Runs 011 and 012 used the cached transect drivers (drivers_transect_D1.rds) while step 01 rewrote the bands.
# 013_d8b338a (2026-12-11, rsofun 644c5cd, 0.6 min on 50 cores): no parameter change; transect drivers read again from
#   the D1 bands of step 01 (rerun with the daytime VPD), vs. 012
#   - Cache byte-identical to the one of runs 006-012, results identical (all 0.554): baseline of step 4.
# 014_d8b338a-dirty (2026-12-11, rsofun 644c5cd, 0.6 min on 50 cores): tf_base 1.5 -> 1.75, vs. 013
#   - Scores: all 0.554 -> 0.556; ForC (first 25 cells) 0.358 -> 0.328; ForC NPP 0.51 -> 0.50 (median sim/obs 1.37 ->
#     1.24), Rh 0.76 -> 0.66 (1.64 -> 1.49), AGB 0.64 -> 0.58 (1.18 -> 1.00), biomass 0.61 -> 0.66. Biomes: temperate
#     0.26 -> 0.22, savanna 0.48 -> 0.43, tropical 0.22, boreal 0.93 -> 0.99, desert 0.47 -> 0.62.
#   - CUE (NPP/GPP; ForC): Hainich, Laegern, Canada_boreal 0.52-0.53 -> 0.48-0.49 (0.35-0.38), Amazon 0.43 -> 0.38
#     (0.36), N_Australia, SE_China 0.44-0.46 -> 0.40-0.42 (0.53): a single scalar cannot fix this pattern.
#   - Forest GPP and LAI unchanged, plant C -10 to -25% (Amazon 19.5 -> 15.1, ForC biomass 23.4: step 6). Losses at
#     the margins: Niwot Ridge ForC GPP 0.44 -> 0.24, tower GPP 0.24 -> 0.15; Santa Rita tower ET 0.97 -> 0.38.
#   - Respiration is mostly growth (0.5 of growth, times tf_base) and leaf respiration; stem and root respiration are
#     small (exp(9000 (1/298 - 1/T)) is 0.2-0.3 in temperate climates). Sweeps (scratch, not logged): gamma_SW x2: CUE
#     -0.01; gamma_FR x2: CUE -0.01 temperate, -0.05 tropics (wrong pattern); phiRL 5: CUE same, plant C -40%.
#   - tf_base 2.0 / 2.25: all 0.590 / 0.590, ForC (first 25 cells) 0.368 / 0.411 (Amazon plant C 11 / 8, dry cells bare).
#   - Step 4 done. Left: CUE of temperate forests (needs more maintenance respiration in cool climates: structural),
#     Rh/NPP 0.85-0.9 against 0.6-0.8 observed (soil, step 7), ForC NPP 2.9x at E_USA and Bern (obs 0.26-0.32).
# 015_ae08eb7-dirty (2026-12-11, rsofun 644c5cd, 3.3 min on 50 cores; 0.8 min in a scratch copy, same results: node
#   load): phiRL of TmE and TmD 3.5 -> 1.5, vs. 014
#   - Scores: all 0.556 -> 0.534; ForC (first 25 cells) 0.328 -> 0.419; ForC AGB 0.58 -> 0.73, GPP 0.33 -> 0.20, NPP
#     0.50 -> 0.43, Rh 0.66 -> 0.71; towers GPP 0.51 -> 0.41, ET 0.39 -> 0.29. Biomes: boreal 0.99 -> 0.79,
#     temperate 0.22 -> 0.31, mediterranean 0.29 -> 0.39.
#   - Fine roots of the temperate and boreal cells 620-660 -> about 290 g dry mass m-2 (Finer et al. 2007: spruce 297,
#     pine 277, beech 389). Plant C x2-2.6 there (Hainich 9.5 -> 21.0, ForC biomass 14.3; Canada_boreal 7.5 -> 18.9,
#     6.1; Bartlett AGB 3.2x ForC): step 6. Niwot Ridge vegetated (ForC GPP 0.24 -> 1.33, AGB 0.79).
#   - Composition unchanged (TmE 100% in the temperate cells, FIA 47 points): at equal root costs TmE wins (GPP all
#     year, no new canopy every spring). LNbase does not act on GPP with the P-model (Vmax only in gs_leuning).
#   - Sweeps (scratch, not logged): TmD phiRL alone 1.0 / 1.25 / 1.5 / 2.0 (TmE 3.5): FIA 53 / 38 / 19 / 26 points
#     (1.0: TmD also boreal); TmD alone with TmE excluded: no TmD forest with 3.5, 13.6 kg C m-2 with 1.0 (Hainich).
#   - BiomeESS phiRL (TmE, TmD 1.2) with its TmD set (mortality 0.75x TmE, LAI 3.5, LMA 0.02, on/off 8/12 deg C):
#     TmE 99-100%. phiRL 1.5 also for TrE, TrD: tropical plant C +20-70%, tropical 0.22 -> 0.27. Deciduous roots
#     kept through the dormancy (rsofun scratch build): worth about 1 of phiRL.
#   - Left: TmD needs an advantage over TmE (next: thinner TmD roots, root_r); plant C of the cool cells (step 6).
# 016_ae08eb7-dirty (2026-12-11, rsofun 644c5cd, 1.2 min on 50 cores): root_r of TmD 2.9E-4 -> 1.5E-4 m (root C per
#   root area halved), vs. 015
#   - Scores: all 0.534 -> 0.470; ForC (first 25 cells) 0.419 -> 0.371; FIA 47 -> 30 points; ForC AGB 0.73 -> 0.55,
#     NPP 0.43 -> 0.34, Rh 0.71 -> 0.61, biomass 0.63 -> 0.55, GPP 0.20 -> 0.16; towers GPP 0.41 -> 0.42, ET 0.29 ->
#     0.30. Biomes: boreal 0.79 -> 0.58, temperate 0.31 -> 0.27, mediterranean 0.39 -> 0.31, desert 0.49 -> 0.55.
#   - TmD share of tree C (FIA): Vermont 0 -> 55% (78%), West Virginia 0 -> 92% (91%), San Juan 0 -> 15% (16%), Niwot
#     Ridge 0 -> 100% (4%). TmD also Walker Branch, Morgan Monroe 100%, E_USA 92%, Bartlett 55%, Laegern 37%;
#     Hainich (98% TmE), Vielsalm, Bern stay TmE.
#   - TmD where conifers or evergreens are observed: Hyytiala 51%, Canada_boreal 66%, Bonanza Creek 94%, FIN 42%,
#     Puechabon 85%, SE_China 98%.
#   - Plant C lower where TmD took over (Canada_boreal 18.9 -> 15.1, ForC 6.1; E_USA AGB 27.3 -> 22.6, 18.5); Niwot
#     Ridge ForC GPP 1.33 -> 0.95. Leaf-on of TmD too early: GPP rises in week 13-15 (US-MMS, US-Bar; observed 18-20).
#   - Sweep (scratch, not logged): root_r of TmD 2.0E-4: all 0.507, FIA 55 points (Vermont 13%, West Virginia 49%).
#   - Next: leaf-on of TmD (phenology), which may also pull TmD back out of the boreal cells.
# 017_ae08eb7-dirty (2026-12-11, rsofun 644c5cd, 0.6 min on 50 cores): tk_crit of TmD 15 -> 10 deg C (leaf-off), vs. 016
#   - Scores: all 0.470 -> 0.509; ForC (first 25 cells) 0.371 -> 0.423; FIA 30 -> 55 points; ForC AGB 0.55 -> 0.61, GPP
#     0.16 -> 0.24, NPP 0.34 -> 0.45, Rh 0.61 -> 0.67, biomass 0.55 -> 0.62; towers GPP 0.42 -> 0.41, ET 0.30 -> 0.29.
#     Biomes: boreal 0.58 -> 0.73, temperate 0.27 -> 0.30, mediterranean 0.31 -> 0.36, desert 0.55 -> 0.43.
#   - Why: with 15 deg C, TmD shed its leaves in summer cold spells and put out new ones at the next warm spell, also in
#     autumn, and kept these until the next summer (see tk_crit): Morgan Monroe (TmD 100%) had leaves in January in 23
#     of the 30 years 1991-2020, now 8. The TmD of 016 was partly a semi-evergreen.
#   - TmD share of tree C (FIA): Vermont 55 -> 21% (78%), West Virginia 92 -> 41% (91%), San Juan 15 -> 0% (16%), Niwot
#     Ridge 100% (4%). Boreal cells now TmE: Hyytiala 51 -> 2%, Canada_boreal 66 -> 2%, FIN 42 -> 0%, Bonanza Creek
#     94 -> 14%; Puechabon 85 -> 31%; SE_China stays TmD (98%).
#   - Plant C higher where TmE took over (Canada_boreal 15.1 -> 18.7, ForC 6.1; Bonanza Creek 8.4 -> 11.2; Puechabon
#     22.8 -> 26.9). US-MMS: winter GPP 0.81 -> 0.78 g C m-2 d-1 (observed -0.04), green-up week 13 -> 12 (18): TmE.
#   - Sweeps (scratch, not logged): later leaf-on instead (gdd_crit 300 / 500, tk_crit_on 15): TmD 0-2% in Vermont and
#     West Virginia (FIA 69 points), TmD alone dies at Hainich and Hyytiala; tk_crit 12: all 0.489, FIA 40, but summer
#     leaf-off still in 13-43% of the years in Europe and the boreal cells.
# 018_0945f05-dirty (2026-12-11, rsofun 644c5cd, 0.6 min on 50 cores): gdd_crit of TmD 120 -> 200 (leaf-on), vs. 017
#   - Scores: all 0.509 -> 0.514; ForC (first 25 cells) 0.423 -> 0.421; FIA 55 -> 64 points; ForC AGB 0.61 -> 0.62, GPP
#     0.24 -> 0.20, NPP 0.45 -> 0.43, Rh 0.67 -> 0.67, biomass 0.62 -> 0.64; towers GPP 0.41 -> 0.43, ET 0.29 -> 0.30.
#     Biomes: boreal 0.73 -> 0.71, temperate 0.30 -> 0.30, mediterranean 0.36 -> 0.37, desert 0.43 -> 0.54.
#   - Why: GDD count from leaf-off, so 120 GDD after leaf-off still gave new leaves in warm autumns (see gdd_crit):
#     Morgan Monroe had leaves in January in 8 -> 2 of the 30 years 1991-2020; spring leaf-on 0-6 days later.
#   - TmD share (FIA): Vermont 21 -> 0% (78%), West Virginia 41 -> 24% (91%); Walker Branch 83 -> 44%, E_USA 45 -> 55%,
#     Morgan Monroe 52%, Vielsalm 19 -> 0%, Bonanza Creek 14 -> 0%, Puechabon 31 -> 21%; Niwot Ridge 100%, SE_China 95%.
#   - US-MMS: winter GPP 0.78 -> 0.58 g C m-2 d-1 (observed -0.04; TmE 48%), green-up week 12 -> 13 (18).
#   - Sweeps (scratch, not logged): gdd_crit 280 instead of 200: all 0.535, FIA 66 points; also tk_crit_on 7 (rsofun
#     defaults): 0.537, 64. On top of 018: TmD mortality 0.01 (as TmE): 0.516, 62; TmD kphio 0.06: 0.530, 57 (TmD
#     25-38% in Europe, Vermont 1%).
#   - Next: minimum dormancy as in BiomeESS (rsofun), then an advantage of TmD over TmE that is not an artefact.
# 019_0dff7ba-dirty (2026-12-11, rsofun 4500de7, 0.6 min on 50 cores): days_dormant_min of TmD 0 -> 60 days (new in
#   rsofun 4500de7, re-pinned from 644c5cd; with 0 identical to 018), vs. 018
#   - Scores: all 0.514 -> 0.508; ForC (first 25 cells) 0.421 -> 0.418; FIA 64 -> 69 points; ForC AGB 0.62 -> 0.61, GPP
#     0.20 -> 0.20, NPP 0.43 -> 0.43, Rh 0.67 -> 0.66, biomass 0.64 -> 0.63; towers GPP 0.43 -> 0.42, ET 0.30 -> 0.30.
#     Biomes: boreal 0.71 -> 0.70, temperate 0.30 -> 0.30, mediterranean 0.37 -> 0.35, desert 0.54 -> 0.52.
#   - Why: as Days_thld of BiomeESS (Weng), no leaf-on and no GDD for it in the first 60 days after leaf-off, so no new
#     leaves in warm autumns (see days_dormant_min): Morgan Monroe had leaves in January in 2 -> 0 of the 30 years.
#   - TmD share (FIA): Vermont 0 -> 1% (78%), West Virginia 24 -> 3% (91%); E_USA 55 -> 24%, Morgan Monroe 52 -> 23%,
#     Walker Branch 44 -> 50%, Puechabon 21 -> 30%, Spain 19 -> 3%; Niwot Ridge 99%, SE_China 100%. US-MMS: winter GPP
#     0.58 -> 0.85 g C m-2 d-1 (observed -0.04; TmE 77%), green-up week 13 -> 12 (18).
#   - Sweeps (scratch, not logged), with 60 days: gdd_crit 120 / 80 / 50 / 0: all 0.513 / 0.503 / 0.524 / 0.521, FIA
#     64 / 56 / 64 / 64 points (below ~120 GDD leaf-on waits for tk_crit_on 12 deg C); tk_crit_on 10 / 8 (gdd_crit
#     120): FIA 61 / 63, TmD up in Europe and Puechabon, not in Vermont, Bartlett; leaf-on earlier than at the towers.
#   - Why TmE wins (canopy trees, per crown area): TmD GPP 62-79% of TmE in the same cell (Vermont 0.93 vs 1.43 kg C
#     m-2 yr-1, Hainich 1.03 vs 1.45), equal CUE (0.48-0.50), leaf + root costs only ~0.13 lower. Alone at the deciduous
#     towers (US-MMS, DE-Hai, US-Bar; tower years), TmD has leaf-on and -off within 2 weeks of observed, but a summer
#     peak of 7.9-8.2 g C m-2 d-1 (observed 10.0-12.7), so 66-79% of the annual GPP; TmE alone has the same low peak
#     and matches the annual GPP (0.93-1.14x) only by an early green-up (week 10-15, observed 18-20).
#   - Next: the summer light use of TmD. On top of 019 (scratch): kphio of TmD 0.06 / 0.055: all 0.522 / 0.511, FIA
#     59 / 64 points (0.06: TmD West Virginia 40%, E_USA 64%, Morgan Monroe 47%, Hainich 16%, but also Spain 34%,
#     Puechabon 49%; SE_China GPP 1.17 -> 1.40x of ForC, Yakutia AGB 1.05 -> 1.66x; Vermont, Bartlett stay TmE; TmD
#     alone at the towers 0.80-0.95 of the annual GPP); LAI_light of TmD 4.5: all 0.548, FIA 69 (no TmD gain).
# 020_61d7738-dirty (2026-12-11, rsofun 4500de7, 0.5 min on 50 cores): kphio of TmD 0.05 -> 0.06, vs. 019
#   - Scores: all 0.508 -> 0.522; ForC (first 25 cells) 0.418 -> 0.445; FIA 69 -> 59 points; ForC AGB 0.61 -> 0.64, GPP
#     0.20 -> 0.20, NPP 0.43 -> 0.44, Rh 0.66 -> 0.70, biomass 0.63 -> 0.66; towers GPP 0.42 -> 0.42, ET 0.30 -> 0.30.
#     Biomes: boreal 0.70 -> 0.71, temperate 0.30 -> 0.33, mediterranean 0.35 -> 0.36, desert 0.52 -> 0.52.
#   - Why: the summer light use of TmD (see kphio): alone at the deciduous towers 66-79% -> 80-95% of the annual GPP.
#   - TmD share (FIA): West Virginia 3 -> 40% (91%), Vermont 1% (78%), San Juan 0 -> 2% (16%), Niwot Ridge 99% (4%);
#     E_USA 24 -> 64%, Walker Branch 50 -> 85%, Morgan Monroe 23 -> 47%, Hainich 2 -> 16%, Vielsalm 2 -> 23%, Laegern
#     0 -> 12%; Bartlett stays TmE (98-100%).
#   - Worse where TmD stands for vegetation the six PFTs lack: SE_China (TmD 96-100%, evergreen broadleaf) GPP 1.17 ->
#     1.40x of ForC, CN-Din 1.01 -> 1.20x; Yakutia (larch) AGB 1.05 -> 1.66x; TmD up where evergreens are observed:
#     Spain 3 -> 34%, Puechabon 30 -> 49%, Kazakh steppe 0 -> 23%. Niwot Ridge GPP 0.70 -> 0.83x of ForC.
#   - Deciduous towers: winter GPP US-MMS 0.85 -> 0.75 g C m-2 d-1 (observed -0.04), DE-Hai 0.56 -> 0.48 (0.04).
#   - Savannas (scratch, not logged): rsofun phenology is temperature-only, so TrD is evergreen in the tropics (LAI
#     3.3-3.6 all year). GPP stays 6-8 g C m-2 d-1 into the dry season (N_Australia; AU-How 8.4 in Jan -> 3.7 in
#     Aug-Sep). Drought leaf-off as in BiomeESS and rsofun 58d5941 (betaOFF / betaON 0.1 / 0.2 to 0.3 / 0.5 of the
#     relative root-zone water; rsofun scratch build) sheds TrD leaves in the dry season, but TrD then has 0-9%
#     everywhere; also with 60 days minimum dormancy and growing season (58d5941) and phiRL 1.5 (roots lost at each
#     leaf-off): TrE 75-100% in Miombo, Cerrado, N_Australia, TrD 63-83% only in the Sahel. As an evergreen, TrD wins
#     with phiRL 1.5 (Miombo 77%, Cerrado 70%, plant C +13-20%) or kphio 0.06 (N_Australia 44%, Sahel 57%).
#   - Next: step 6 (plant C). Savanna composition needs fire and grass dynamics (out of scope), or a dry-season cost
#     of evergreen leaves (no plant hydraulics in BiomeEP); Vermont, Bartlett TmE in all TmD tests (one TmE PFT for
#     the boreal and the temperate conifers).
# 021_8119ebe-dirty (2026-12-11, rsofun 4500de7, 0.5 min on 50 cores): mortrate_d_c of TmE 0.01 -> 0.05 and TmD
#   0.02 -> 0.05 (canopy mortality), vs. 020
#   - Scores: all 0.522 -> 0.478; ForC (first 25 cells) 0.445 -> 0.392; FIA 59 -> 56 points; ForC AGB 0.64 -> 0.48,
#     biomass 0.66 -> 0.47, GPP 0.20 -> 0.21, NPP 0.44 -> 0.44, Rh 0.70 -> 0.70; towers GPP 0.42 -> 0.42, ET 0.30 ->
#     0.30. Biomes: boreal 0.71 -> 0.62, temperate 0.33 -> 0.27, mediterranean 0.36 -> 0.29, desert 0.52 -> 0.54.
#   - Why (see mortrate_d_c): wood stayed 52-71 years (wood C / tree mortality) in the temperate and boreal cells,
#     38-57 in the tropics, and their biomass ratio was 1.3-2.2x their NPP ratio (ForC: Hainich 1.26, Canada_boreal
#     1.66, Niwot Ridge 1.56, Bartlett 2.18; tropics 0.8-1.5). Now 30-55 years; Hainich 0.97, SE_China 0.99,
#     Canada_boreal 1.19, Niwot Ridge 1.37, Bartlett 1.62, Bonanza Creek 1.05 -> 0.83.
#   - Biomass (sim/ForC): Hainich 1.48 -> 1.13, SE_China 1.57 -> 1.24, Canada_boreal 3.08 -> 2.24, Bartlett 2.86 ->
#     2.05, Niwot Ridge 1.22 -> 1.07; AGB West Virginia 1.82 -> 1.29, E_USA 1.40 -> 1.01, Hyytiala 1.91 -> 1.44,
#     Puechabon 2.02 -> 1.48. NPP unchanged (boreal 1.8-2.2x of ForC, step 4), tropics unchanged.
#   - TmD share (FIA): Vermont 1 -> 8% (78%), West Virginia 40 -> 49% (91%); Bartlett 0 -> 19%, Hainich 16 -> 35%,
#     Morgan Monroe 47 -> 75%, Laegern 12 -> 27%, Vielsalm 23 -> 6%; also Spain 34 -> 62%, Puechabon 49 -> 69%,
#     Kazakh steppe 23 -> 54% (evergreen or grass observed). TmE lost more (mortality x5, TmD x2.5).
#   - Sweeps (scratch, not logged): TmE / TmD 0.02 / 0.02: all 0.509, FIA 58 points (Vermont TmD 21%); 0.03 / 0.03:
#     0.495, 58 (Vermont 21%).
#   - Next: the remaining biomass excess is mostly NPP (boreal, step 4); understory mortality (mortrate_d_u, A_mort,
#     B_mort) and the size structure (stems by DBH class) not yet checked.
# 022_76c65ed-dirty (2026-12-12, rsofun 4500de7, 0.5 min on 50 cores): K2 0.05 -> 0.08 (slow soil C), vs. 021
#   - Vegetation identical (GPP, NPP, plant C, shares); scores: all 0.478, ForC (first 25 cells) 0.392 -> 0.393 (Rh 0.703
#     -> 0.706), FIA 56 points. Soil C is not scored.
#   - Why: soil C against the soil organic C to 1 m of WISE30sec (Batjes 2016; without Histosols; read in scratch, not
#     part of this project), median of the cells: temperate 3.1 -> 1.9x, mediterranean 3.1 -> 1.9, boreal 2.2 -> 1.4,
#     tropics 1.1 -> 0.7, dry cells 1.0 -> 0.7. With the organic layer and dead wood of ForC added (both are part of the
#     simulated soil C): 1.7 -> 1.1, 2.6 -> 1.6, 1.6 -> 1.0, 0.95 -> 0.57, 1.0 -> 0.7 (none added in dry cells).
#   - Corrected for the NPP error (13 cells with ForC NPP), the best K2 is 0.065 (with organic layer and dead wood) to
#     0.10 (without). ForC soil C is a weak reference (8 cells, different depths): E_USA 2.04 -> 1.29, Yakutia 2.69 -> 1.69.
#   - Sweeps (scratch, not logged): K2 0.10: tropics 0.51, temperate 1.5; 0.15: 0.31, 0.98 (SOC to 1 m); fsc_fine 0.9
#     (10% of the fine litter to the slow pool): soil C about +5% in forests.
#   - Left: one K2 does not fit cold and warm climates (sim/obs falls by 3-4% per deg C of MAT: temperature response of
#     the decomposition, A_function() in rsofun); grasslands get hardly any slow soil C (only dead wood does).
# 023_9b2077e-dirty (2026-12-12, rsofun 9cdd1a1, 0.6 min on 50 cores): rsofun re-pinned from 4500de7 (grass fixes, C4
#   code), pt of C4G 1 -> 0 (stays C3, as before), vs. 022
#   - Scores: all 0.478 -> 0.477; ForC (first 25 cells) 0.393 -> 0.388; FIA 56 -> 59 points. No observation changes > 10%.
#   - rsofun fixes: annual fluxes of grasses (were up to 3x the sum of the days), and crowns that overlap share the light
#     (cells with much plant C: GPP -5 to +4%; TmE / TmD shares shift by up to 31 points, e.g. California TmD 30 -> 61%).
# 024_9b2077e-dirty (2026-12-12, rsofun 9cdd1a1, 0.5 min on 50 cores): C3G and C4G phiRL 3.5 -> 1.5, root_r 2.9E-4 ->
#   1.5E-4, days_dormant_min 0 -> 60, vs. 023
#   - Scores: all 0.477 -> 0.475; ForC 0.388 -> 0.391; FIA 59 -> 63 points; desert 0.544 -> 0.506 (Alice Springs ET 0.60 ->
#     1.25x, GPP 0.62 -> 2.0x), others +-0.01.
#   - C3G up to 10% of the plant C in Central Australia, 20% in Imnavait; grasslands stay forests (Kansas 19 kg C m-2).
# 025_9b2077e-dirty (2026-12-12, rsofun 9cdd1a1, 1.8 min on 50 cores): C4 photosynthesis of C4G: pt 0 -> 1, kphio 0.05 ->
#   0.075, beta 146 -> 146/9, vs. 024
#   - Scores: all 0.475, ForC 0.391, FIA 63 points, unchanged. Only the Sahel changes: C4G 0 -> 97% of the plant C
#     (before: TrE 84%), GPP 0.83 -> 1.39 kg C m-2 yr-1; no observations there.
# 026_9b2077e-dirty (2026-12-12, rsofun 9cdd1a1, 0.5 min on 50 cores): climate limit of C4G: coldest month >= 15.5 deg C ->
#   GDD5 >= 3000, vs. 025
#   - Scores: all 0.475 -> 0.472; ForC 0.391 -> 0.390; FIA 63 points; desert 0.506 -> 0.452, only by Alice Springs (GPP
#     2.0 -> 1.3x, ET 1.25 -> 0.86x; C4G 10% of the plant C).
#   - Why grasses lose everywhere (scratch): kill_old_grass() of rsofun removes all grass cohorts older than 3 years as
#     soon as the cell has any other cohort, e.g. one tree seedling. Toolik Lake (C3G with the phenology below): C3G at
#     GPP 0.49 for decades, then 0 in the year after the first TmD seedling (1982).
#   - Scratch, without kill_old_grass(): all 0.480, C4G 93-95% in Alice Springs and Central Australia (GPP 3.0x of the
#     tower). Also with C3G tk_crit 12 -> 3, tk_crit_on 10 -> 3 deg C, gdd_crit 80 -> 20: all 0.440, tundra 2.12 -> 1.03
#     (C3G 94-99%; Imnavait GPP 0.05 -> 3.2x, ET 0.21 -> 0.75x; Toolik NPP 2.2x, AGB 0.15x). This phenology with
#     kill_old_grass(): 0.475. Kansas, Kazakh steppe and Vaira Ranch stay forests in all tests.
#   - Next: kill_old_grass() in rsofun, then the phenology of C3G, then the GPP of grasses (2-3x too high).
# 027_6f52438-dirty (2026-12-12, rsofun 621f5fc, 0.6 min on 50 cores): rsofun re-pinned from 9cdd1a1 (kill_old_grass()
#   removed, grass cohorts of similar size merged), vs. 026
#   - Scores: all 0.472 -> 0.480; ForC 0.390; FIA 63 -> 62 points; desert 0.45 -> 0.60, only by Alice Springs (C4G 10 -> 93%
#     of the plant C: GPP 1.3 -> 3.0x, ET 0.86 -> 1.25x).
#   - C4G also 10 -> 95% in Central Australia; the Sahel stays C4G (99%, GPP 1.39 -> 1.66). Forests: GPP +-4%, TmE / TmD
#     shares shift by up to 27 points (BIA).
#   - Alternative (scratch): age of grasses reset at regrowth, with kill_old_grass(): all 0.498; N_Australia turns to grass
#     (C4G 90%) because synchronous regrowth of tall grass keeps the tree saplings out of the canopy; up to 300 cohorts.
# 028_a0039e8 (2026-12-12, rsofun 621f5fc, 0.8 min on 50 cores): phenology of C3G for cold climates: tk_crit 12 -> 3,
#   tk_crit_on 10 -> 3 deg C, gdd_crit 80 -> 20, vs. 027
#   - Scores: all 0.480 -> 0.437; ForC 0.390; FIA 62 -> 58 points; tundra 2.12 -> 1.03, other biomes +-0.01.
#   - Why: GDD5 of the tundra cells is 190-460; with 80 GDD and 10 deg C for leaf-on, too little of the season was left.
#   - C3G now 94-99% of the plant C in Toolik Lake, Imnavait and Taymyr (GPP 0.49-0.53 kg C m-2 yr-1; before almost
#     bare); Canada_tundra (GDD5 190) stays bare. Imnavait GPP 0.03 -> 3.2x, ET 0.21 -> 0.74x; Toolik
#     Lake NPP 2.2x, AGB 0.15x.
#   - Worse: C3G replaces C4G in Central Australia (77% of the plant C; C4G 95 -> 20%), no observations there.
# 029_840c89d (2026-12-12, rsofun 621f5fc, 0.6 min on 50 cores): C3G LAI_light 2.0 -> 1.0 and phiRL 1.5 -> 0.75, vs.
#   028
#   - Scores: all 0.437 -> 0.435; ForC 0.390 -> 0.392; FIA 58 -> 61 points; tundra 1.03 -> 1.00, other biomes +-0.01.
#   - Better: Imnavait GPP 3.2 -> 2.1x, Toolik Lake NPP 2.2 -> 1.4x. Worse: Imnavait ET 0.74 -> 0.55x, Toolik Lake AGB
#     0.15 -> 0.08x (no shrubs among the six PFTs). Alice Springs unchanged (C4G, GPP 3.0x).
#   - Central Australia is at a tipping point: C4G 3% of the plant C here, 51% in a sweep with values that differed only
#     in the 5th digit (phiRL 0.75, LMA 0.02501, kphio 0.050001).
#   - Sweeps (scratch, not logged): LAI_light of C3G 1.5: all 0.437, Imnavait GPP 2.7x; 1.0 / 0.7 / 0.5 alone or kphio
#     0.03: C3G dies in Toolik Lake and Imnavait, all 0.48, also with LMA 0.015 and phiRL 0.4. With LAI_light 1.0: phiRL
#     0.4: 0.435; seedlingsize 0.003: 0.436. C4G: LAI_light 1.5 / 1.0: all 0.439, Alice Springs GPP 2.7x; LAI_light
#     0.5 or kphio 0.04: all 0.435, but C3G replaces C4G there (GPP 2.0x).
#   - Left: C4G in Alice Springs (GPP 3.0x, ET 1.25x: water limitation?). Step 8 partly closed: grasses done, additional
#     PFTs postponed. Next: step 9 (global).
####
