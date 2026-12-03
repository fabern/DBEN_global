# DBEN


Next steps:
- [x] identify minimum input forcing for simplfied BiomeEP
  - result:
      - tair: Air temperature (deg C)
      - rain: Precipitation (kgH2O m-2 s-1 == mm s-1)
      - vpd: Vapor pressure deficit (Pa)
      - ppfd: Photosynthetic photon flux density (mol m-2 s-1)
      - patm: Atmospheric pressure (Pa)
      - wind: Wind velocity (m s-1)
      - co2: Atmospheric CO2​ concentration in ppm.
- [ ] identify needed parameters for BiomeEP
  - [ ] decide on value for A and B for mortality
  - [ ] decide on value for phiCSA (Huber value)
  - [ ] decide on value for internal_gap_frac, phiRL, LAI_light
- [ ] aggregated 6-hourly CRUJRA to daily based on the minimum input forcing (see [plan below](#plan-daily-biomeep-forcing-from-gcb2026-crujra))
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


## Plan: daily BiomeEP forcing from GCB2026 CRUJRA

Inputs are documented in [data-raw/download_forcing.R](data-raw/download_forcing.R)
(`/storage/capacity/occr_geco/data_2/archive_restricted/GCB2026_inputs/`).
BiomeEP with `method_photosynth = "pmodel"` requires `steps_per_day = 1` and 365 days per year,
which matches the CRUJRA `365_day` calendar (no Feb 29).

### Mapping: rsofun forcing column <- GCB2026 input

All 6-hourly inputs are stamped at the start of the interval (00/06/12/18h), so `cdo day*`
operators aggregate to the correct calendar day.

| rsofun column | unit (rsofun) | input (6-hourly)                         | daily derivation                                                                 |
|---------------|---------------|------------------------------------------|----------------------------------------------------------------------------------|
| `temp`        | deg C         | `tmp` [K]                                | daily mean, `- 273.15`                                                           |
| `rain`        | mm s-1        | `pre` [mm/6h]                            | daily sum (mm d-1), `/ 86400`. Keeps monthly totals, as the GCB protocol requires |
| `vpd`         | Pa            | `tmp` [K], `spfh` [kg/kg], `pres` [Pa]   | per 6-hourly step: `e = q·P/(0.622+0.378·q)`, `esat = 611·exp(17.27·Tc/(Tc+237.3))`, `vpd = max(esat − e, 0)`; then daily mean |
| `ppfd`        | mol m-2 s-1   | `Radiation/Processed/tswrf` [W m-2]      | daily mean, `× 2.04e-6` (`kfFEC` = 2.04 µmol J-1, the factor BiomeE uses to convert back to W m-2) |
| `patm`        | Pa            | `pres` [Pa]                              | daily mean                                                                       |
| `wind`        | m s-1         | `ugrd`, `vgrd` [m/s]                     | per 6-hourly step: `sqrt(u²+v²)`; then daily mean                                |
| `co2`         | ppm           | `CO2field/global_co2_ann_1700_2025.txt`  | annual global value, joined by year (constant within a year)                     |
| `tmax` (opt.) | deg C         | `tmax` [K]                               | daily max, `- 273.15`. If present, rsofun uses it to compute `tc_home`; otherwise it uses the daily mean `temp`, which biases `tc_home` low |
| `date`, `hod` | –             | –                                        | 365-day dates per year (skip Feb 29), `hod = 11.5` (dummy, as now)               |

Not needed: `dlwrf`, `tmin`, `Radiation/*/fd` (diffuse fraction), `clouds/`.

Notes:
- `esat` uses the same Magnus formula as rsofun (`calc_rh_vpd()` in `forcing_siterun_biomee.mod.f90`)
  and `ingestr`, so the RH that BiomeE back-calculates from `vpd` stays consistent.
  The vapour-pressure expression equals the one in `proc.rhum.daily.sh` (`e = P·MR/(0.622+MR)`, `MR = q/(1−q)`).
- `vpd` is computed per 6-hourly step and then averaged, instead of from daily mean `T` and `q`,
  because `esat` is convex: averaging first would underestimate VPD.
  Open decision: whether to use the daytime mean instead (closer to the conditions photosynthesis sees).
  ==> 2026-12-03: decided against it.
- Wind is used by BiomeE only in soil evaporation (`raero = 50/(wind+0.2)`), but CRUJRA wind
  costs nothing extra and replaces the current constant `wind = 1`.

### Workflow

1. **`data-raw/proc_crujra_daily.sh <year>`** (one script, one SLURM array task per year 1901–2025):
   - load the tools first. CDO and NCO are not on the PATH by default on UBELIX:
     ```bash
     module load CDO    # tested with CDO/2.4.4-gompi-2024a
     module load NCO    # only needed for ncatted
     ```
   - `zcat` the 8 needed inputs of that year (`tmp tmax pre pres spfh ugrd vgrd` + `tswrf`) into
     `$TMPDIR`. Never `gunzip` in place in the archive.
   - one CDO call per output variable, writing compressed netCDF4 into `GCB2026_inputs/crujra3_daily/<var>.<year>.nc`:
     ```bash
     cdo -f nc4 -z zip_4 -setname,temp -subc,273.15 -daymean               tmp.nc   temp.$y.nc
     cdo -f nc4 -z zip_4 -setname,tmax -subc,273.15 -daymax                tmax.nc  tmax.$y.nc
     cdo -f nc4 -z zip_4 -setname,rain -divc,86400  -daysum                pre.nc   rain.$y.nc
     cdo -f nc4 -z zip_4 -setname,patm              -daymean               pres.nc  patm.$y.nc
     cdo -f nc4 -z zip_4 -setname,ppfd -mulc,2.04e-6 -daymean              tswrf.nc ppfd.$y.nc
     cdo -f nc4 -z zip_4 -daymean -expr,'wind=sqrt(ugrd*ugrd+vgrd*vgrd)'   -merge ugrd.nc vgrd.nc wind.$y.nc
     cdo -f nc4 -z zip_4 -daymean -expr,'_tc=tmp-273.15; _e=spfh*pres/(0.622+0.378*spfh); vpd=611.0*exp(17.27*_tc/(_tc+237.3))-_e; vpd=(vpd<0)?0:vpd' \
                                                                            -merge tmp.nc spfh.nc pres.nc vpd.$y.nc
     ```
     followed by `ncatted` to set the `units` of each output.
   - delete the `$TMPDIR` copies.
2. **Merge years** per variable (`cdo mergetime` → `<var>.1901-2025.daily.nc`). Rechunk along time
   (e.g. `nccopy -c time/45625,lat/1,lon/1`) only if per-gridcell extraction in step 3 turns out too slow.
3. **`analysis/01_prepare_forcing.R`**: extract the daily time series per gridcell, add `co2`
   (by year), `date`, `hod`, and build `drivers_biomee$forcing`. This replaces the `ingestr` CRU forcing (`data---OLD/DBEN_CRU_meteo_data.rds`) and the constant `wind = 1`.
4. **Checks**: monthly totals of `rain` vs. the 6-hourly `pre`; ranges against
   `rsofun:::build_forcing()` limits (e.g. `patm` 1e4–1.2e5 Pa); comparison with the old `ingestr`
   CRU forcing at the example sites.

### Assessment of `data-raw/CRUJRA_4_GUESS/*.sh`
They are not as short as needed, and as written they would not run on our data:
- **Wrong input paths**: they read `crujra3/<var>/crujra...nc.gz`, but all files sit directly in `crujra3/`.
- **`proc.insol.daily.sh` cannot work**: `dswrf` does not exist in GCB2026 `crujra3/`. Its
  "daily sum / 86400" assumed accumulated J m-2 per 6 h. For `tswrf` (a 6-hourly mean in W m-2)
  that would be off by a factor of 21600. Use `daymean` of `tswrf` instead.
- **Wrong or missing quantities**: `proc.temp.daily.sh` only produces `tmax` (no daily mean `tmp`);
  `proc.rhum.daily.sh` produces relative humidity, but BiomeEP needs `vpd`; nothing produces `patm`.
- **Unneeded for BiomeEP**: monthly files, the LPJ-GUESS-specific `ncpdq` reordering, `ncrename`/`ncatted`
  boilerplate per year, the commented-out rechunking and wet-day code, and the stale `crujra.v2.0` names.
- **Unsafe I/O**: `gunzip`/`gzip` in place in the restricted archive. This is slow, not safe to
  parallelise, and leaves the archive modified if a job dies. Inputs used by two scripts (`tmp`)
  are decompressed twice.

The five scripts (~490 lines) reduce to the single per-year script in step 1 (~40 lines), parallelised over years.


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