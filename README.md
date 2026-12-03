# DBEN


Next steps:
- [ ] identify minimum input forcing for simplfied BiomeEP
  - [ ] decide on value for A and B for mortality
  - [ ] decide on value for phiCSA (Huber value)
  - [ ] decide on value for internal_gap_frac, phiRL, LAI_light
- [ ] aggregated 6-hourly CRUJRA to daily based on the minimum input forcing
- [ ] setup and run `01_prepare_forcing.R` for a few example coordinates
  - [ ] setup simulation `D1`
  - [ ] setup clearcut and setup simulation `D3`
  - [ ] setup LUH2 inputs and setup simulation `D2`
  - [ ] (OPTIONAL: setup simulation `D4`)
- [ ] define needed outputs and setup in `R/prepare_BiomeEP_output.R`
- [ ] run simulation `D1` for a few example coordinates in `02_run_simulations.R`
- [ ] setup `src/run_D1.sh` on UBELIX
- [ ] gather created outputs for all gridpoints for `D1` to `D3` with `analysis/03_gather_outputs.R` or `src/03_gather_outputs.sh`
- [ ] hand-in to LUBox



```
drivers_biomee$forcing # daily values for: date,hod,temp,rain,vpd,ppfd,patm,wind,co2
drivers_biomee$site_info # lon, lat, elv
drivers_biomee$params_siml # spinupyears,recycle,firstyeartrend,nyeartrend,steps_per_day,do_U_shaped_mortality,do_closedN_run,method_photosynth,method_mortality,do_daily_diagnostics
drivers_biomee$params_tile # soiltype,FLDCAP,WILTPT,K1,K2,K_nitrogen,MLmixRatio,etaN,LMAmin,fsc_fine,fsc_wood,GR_factor,l_fract,retransN,f_initialBSW,f_N_add,tf_base
drivers_biomee$params_species # [1] "lifeform"          "phenotype"         "pt"                "alpha_FR"          "rho_FR"           
                              # [6] "root_r"            "root_zeta"         "Kw_root"           "leaf_size"         "Vmax"             
                              # [11] "Vannual"           "wet_leaf_dreg"     "m_cond"            "alpha_phot"        "gamma_L"          
                              # [16] "gamma_LN"          "gamma_SW"          "gamma_FR"          "tk_crit"           "tk_crit_on"       
                              # [21] "gdd_crit"          "betaON"            "betaOFF"           "alphaHT"           "thetaHT"          
                              # [26] "alphaCA"           "thetaCA"           "alphaBM"           "thetaBM"           "seedlingsize"     
                              # [31] "maturalage"        "v_seed"            "mortrate_d_c"      "mortrate_d_u"      "LMA"              
                              # [36] "leafLS"            "LNbase"            "CNleafsupport"     "rho_wood"          "taperfactor"      
                              # [41] "lAImax"            "tauNSC"            "fNSNmax"           "phiCSA"            "CNleaf0"          
                              # [46] "CNsw0"             "CNwood0"           "CNroot0"           "CNseed0"           "Nfixrate0"        
                              # [51] "NfixCost0"         "internal_gap_frac" "phiRL"             "LAI_light"         "kphio"            
                              # [56] "beta"              "rd_to_vcmax"       "kc_jmax"           "kphio_par_a"       "kphio_par_b"    
drivers_biomee$init_cohort # init_cohort_species,init_cohort_nindivs,init_cohort_bl,init_cohort_br,init_cohort_bsw,init_cohort_bHW,init_cohort_seedC,init_cohort_nsc
drivers_biomee$init_soil   # init_fast_soil_C,init_slow_soil_C,init_Nmineral,N_input
```

# online 



## Setup on UBELIX
Use the following R/RStudio version and modules at startup
```
2025.09.2+418-foss-2025a-R-4.5.1

module load CMake/3.31.3-GCCcore-14.2.0
module load UDUNITS/2.2.28-GCCcore-14.2.0
module load PROJ/9.6.2-GCCcore-14.2.0 # needed for 02_apply_pcwd...
module load GDAL/3.11.1-foss-2025a    # needed for 02_apply_pcwd...
module load GEOS/3.13.1-GCC-14.2.0
module load netCDF

module load cURL/8.11.1-GCCcore-14.2.0
module load libxml2/2.13.4-GCCcore-14.2.0
module load libarchive/3.7.7-GCCcore-14.2.0
module load ICU/76.1-GCCcore-14.2.0


# and ensure you have pak and use renv with it
#install.packages("pak")
#options("renv.config.pak.enabled"=TRUE)
#renv::restore()
```