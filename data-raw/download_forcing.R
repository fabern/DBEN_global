# Data downloading from Amazon S3 done with:
# `curl -fsSL https://awscli.amazonaws.com/v2/install.sh | bash`
# `aws s3 sync s3://gcb-2026/land/input/ /storage/capacity/occr_geco/data_2/archive_restricted/GCB2026_inputs --endpoint-url=https://s3.eu-west-1.wasabisys.com`
# with credentials obtained through DBEN project.
# 
# GCB2026 input forcing contains:
#   - clouds/       cldfrac_scaled_2025.nc
#                   cru_ts4.10.1901.2025.cld.dat.nc.gz
#   - CO2field/     global_co2_ann_1700_2025.txt
#   - crujra3/      crujra.v4.10.5d.dlwrf.1935.365d.noc.nc.gz
#                   crujra.v4.10.5d.pre.1935.365d.noc.nc.gz
#                   crujra.v4.10.5d.pres.1935.365d.noc.nc.gz
#                   crujra.v4.10.5d.spfh.1935.365d.noc.nc.gz
#                   crujra.v4.10.5d.tmax.1935.365d.noc.nc.gz
#                   crujra.v4.10.5d.tmin.1935.365d.noc.nc.gz
#                   crujra.v4.10.5d.tmp.1935.365d.noc.nc.gz
#                   crujra.v4.10.5d.ugrd.1935.365d.noc.nc.gz
#                   crujra.v4.10.5d.vgrd.1935.365d.noc.nc.gz
#                   (9 variables x 125 years 1901-2025 = 1125 files, flat in crujra3/, ~360 GB gzipped)
#   - ndep         Ndep_NHx_monthly.zip
#                   Ndep_NHx.nc
#                   Ndep_NOy_monthly.zip
#                   Ndep_NOy.nc
#                   README_N_input.md
#   - nfert         Nfer_Crop_NH4.nc
#                   Nfer_Crop_NO3.nc
#                   Nfer_Pas_NH4.nc
#                   Nfer_Pas_NO3.nc
#                   README_N_input.md
#   - pop           population_density_0p5_1700_2025.nc
#   - Radiation/
#     ├── Processed
#     │   ├── fd_v15_1901.nc.gz
#     │   ├── fd_v15_1902.nc.gz
#     │   ├── tswrf_v15_2025.nc.gz
#     │   └── 251 more files...
#     └── Raw
#         ├── fd_190101_06hourly.nc.gz
#         ├── fd_190102_06hourly.nc.gz
#         ├── totflx_202512_06hourly.nc.gz
#         └── 3001 more files...

# Download LUH2-GCB2026 (https://doi.org/10.5281/zenodo.20932027)
#     cd /storage/capacity/occr_geco/data_2/archive/LUH2-GCB2026_chini_2026
#     mkdir -p data && cd data
#     curl -s "https://zenodo.org/api/records/20932027" \
#       | jq -r '.files[] | "\(.links.self) \(.key)"' \
#       | while read -r url name; do
#           curl -L -C - -o "$name" "$url"
#         done

# LUH2-GCB2026 contains:
#   - transitions.nc
#   - states.nc
#   - management.nc

# TODO: aggregate 6-hourly climate forcing to daily values
#       -> plan documented in README.md, section "Plan: daily BiomeEP forcing from GCB2026 CRUJRA"
#       (based on LPJGuess workflow https://github.com/MagicForrest/CRUJRA_4_GUESS GPL v3.0)
#       1) aggregate daily values
#       2) calculate derived quantities only where BiomeEP needs them (wind speed, vpd)
#       3) [unneeded: produce monthly files]

# CRUJRA contain (read from the netCDF headers of crujra.v4.10.5d.<var>.<year>.365d.noc.nc):
#   All files: netCDF-3 classic, 0.5 deg grid (lat 360: -89.75..89.75, lon 720: -179.75..179.75),
#   6-hourly (1460 steps/year, stamped at 00/06/12/18h = start of interval),
#   calendar "365_day" (no Feb 29), time units "days since 1901-01-01", _FillValue 9.96921e+36.
#   Source: JRA-3Q reanalysis regridded to the CRU-TS 0.5 deg grid; variables marked
#   "aligned" are additionally bias-adjusted to CRU-TS v4.10 monthly values.
#
#   var    long_name                            units           alignment               needed for BiomeEP?
#   dlwrf  Downward long wave radiation flux    W/m^2           JRA-3Q only             no
#   pre    Precipitation                        mm/6h           aligned to CRU-TS pre   yes -> rain
#   pres   Pressure (surface)                   Pa              JRA-3Q only             yes -> patm, (vpd)
#   spfh   Specific humidity                    kg/kg           aligned to CRU-TS vap   yes -> (vpd)
#   tmax   Maximum temperature at 2m            Degrees Kelvin  aligned to CRUJRA tmp   optional -> tmax (for tc_home)
#                                                               + CRU-TS DTR
#   tmin   Minimum temperature at 2m            Degrees Kelvin  aligned to CRUJRA tmp   no
#                                                               + CRU-TS DTR
#   tmp    Temperature at 2m                    Degrees Kelvin  aligned to CRU-TS tmp   yes -> temp, (vpd)
#   ugrd   Zonal component of wind speed        m/s             JRA-3Q only             yes -> (wind)
#   vgrd   Meridional component of wind speed   m/s             JRA-3Q only             yes -> (wind)
#
#   NOTE: there is NO shortwave variable (dswrf) in crujra3/. Shortwave comes from the revised radiation fields (protocol 4.2.1):
#       Radiation/Processed/tswrf_v15_<year>.nc.gz  tswrf  total_downward_SW_flux_at_surface   W m-2  6-hourly mean  yes -> ppfd
#       Radiation/Processed/fd_v15_<year>.nc.gz     fd     diffuse fraction of downward SW     1      6-hourly mean  no
#       (same 0.5 deg grid and 365_day calendar as crujra3/, time "hours since 1850-01-01", _FillValue 1e20)
#
#   CO2: CO2field/global_co2_ann_1700_2025.txt: two columns (year, ppm), global annual mean  -> co2


# see 'GlobalCarbonBudget-Protocol-2026.pdf'
# 
# 4. Dataset provided and data access
## 4.1 CRU Climate forcing:
### 0.5 degree CRU-TS monthly historical forcing over 1901-2025.
#     Monthly CRU-TS data are provided by Tim Osborn and Andrew Friedman at UEA 1901-2025
#     and available from the following website:
#     https://crudata.uea.ac.uk/cru/data/hrg/cru_ts_4.10/

## 4.2 CRU-JRA climate forcing
### 0.5 degree CRU-JRA 6-hourly historical forcing over 1901- 2025
#     6 hourly CRU-JRA climatology provided by Tim Osborn and Andrew Friedman at UEA 1901-
#     2025 and available from the University of Exeter Wasabi cloud storage system
#
#     Groups needing daily forcing can start from either monthly CRU-TS or 6-hourly CRU-JRA. In
#     any case they must make sure that monthly totals are conserved. Groups aggregating from 6-
#     hourly to daily might find the following repository of bash+cdo+nco scripts useful:
#     https://github.com/MagicForrest/CRUJRA_4_GUESS.
#     
#     Note: precip units are mm/6hr.

### 4.2.1 Revised Radiation fields
#     A diffuse fraction dataset offers 6-hourly distributions of the diffuse fraction of surface shortwave
#     fluxes over the period 1901-2024, as described in O’Sullivan et al., https://doi.org/10.1088/1748-9326/ac3b77.
#     These radiation fields are available from the University of Exeter Wasabi cloud storage system: 
#     gcb-2026/land/input/Radiation/Processed/
#     fd_gcb2026_year (diffuse fraction fields), 
#     tswrf_gcb2026_year (total downward shortwave radiation at the surface)
     
### 4.3 Global atmospheric CO2
#     1700-2025 annual time-series, derived from ice core CO2 data merged with NOAA annual
#     resolution from 1958 onwards. Prepared by Matthew Jones for the Global Carbon Project. This
#     dataset is intended to be used as atmospheric forcing for modelling the evolution of carbon
#     sinks.
#     Annual mean fields are generated from these monthly data. DGVMs may also wish to run
#     directly with monthly CO2 fields.
#     CO2 data (global_co2_ann_1700_2025.txt) are available from the University of Exeter Wasabi
#     cloud storage system.
     
### 4.4 Land use change:
#     Land-use Harmonization (LUH) data for GCB 2026 is provided in 3 separate files, which can
#     be downloaded directly from Zenodo (for the states, transitions, and management data layers respectively). 
#     We also have a DOI to enable citation for the dataset:
#       Chini, L., & Hurtt, G. (2026). Land-Use Harmonization 2 for Global Carbon Budget 2026 (LUH2-GCB2026) [Data set]. Zenodo. https://doi.org/10.5281/zenodo.20932027
#     These files are based on HYDE3.5, as well as the 2026 FAO wood harvest data, for all years
#     850-2026. A summary of the methods we used are described in annex two.
#     The data files are for the years 850-2026, which keeps the file format consistent with the LUH2
#     data produced for CMIP6, hence the start year of 850. The LUH2-GCB2026 data will be
#     different from the LUH2 v2h data used for CMIP6 for all years, due to the use of the new
#     HYDE3.5 crop/grazing/urban land dataset. LUH2-GCB2026 also differs from the new LUH3
#     dataset produced for CMIP7 as it uses newer HYDE data and retains the annual temporal
#     resolution of that dataset.

