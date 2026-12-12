# DBEN


## TL;DR
```sh
# 0. Download data manually as described in `data-raw/download_forcing.R`
# 1. Aggregate 6-hourly to daily inputs and aggregate land use types in LUH2: 
cd ~/GitHub/geco-bern/DBEN_global; sbatch data-raw/proc_crujra_daily.sh 
cd ~/GitHub/geco-bern/DBEN_global; sbatch data-raw/proc_luh2_DBEN.sh
# and the soil water capacity (whc of Stocker et al. 2023, sets FLDCAP per gridcell):
cd ~/GitHub/geco-bern/DBEN_global; sbatch data-raw/proc_whc_stocker.sh

# 2. setup R environment
cd ~/GitHub/geco-bern/DBEN_global; sbatch analysis/00_init_renv.sh

# Test run of the Bern cell only (D1, ~1 min; needs the drivers of step 3.), e.g. before a global run, also with
# uncommitted changes: step 02 with raw output and plots in data/outputs_biomeEP/D1_<commit>[-dirty]/test/
# (DBEN-output_*.rds, results_*.rds, plots/, git_diff.patch). Array task 19 is the chunk 0-10 deg E.
cd ~/GitHub/geco-bern/DBEN_global; SITES=grid_LON_+007.750_LAT_+046.750 SAVE_RAW=1 sbatch --array=19 analysis/02_run_simulations.sh D1
cd ~/GitHub/geco-bern/DBEN_global; SITES=grid_LON_+007.750_LAT_+046.750 SAVE_RAW=1 bash analysis/02_run_simulations.sh D1 7.7 7.8   # inside srun --cpus-per-task=10 --qos=job_icpu-stocker --account=invest --pty bash -i

# 3.-7. global run in the background: the analysis steps 01 drivers, 02 simulation, 03 netCDF, 04 maps and, for D2,
# 05 FIA benchmark, as a chain of SLURM jobs (each step once its input is ready). Commit first: the run is the
# current commit, and its outputs are named <out>_<commit> (e.g. data/outputs_biomeEP/D1_bee0961/, NetCDF/D1_bee0961/).
# The jobs run from a git worktree at that commit, ../DBEN_global_run_<commit>/ (main.sh creates it and links the data;
# its first job restores renv there), so this checkout can be edited and committed while the run is queued and running, e.g. to tweak
# parameters with the transect (3a below). Outputs and logs end up in this checkout.
cd ~/GitHub/geco-bern/DBEN_global; DRY_RUN=1 bash analysis/main.sh D1                # only print the sbatch commands
cd ~/GitHub/geco-bern/DBEN_global; bash analysis/main.sh D1                          # all steps for D1 (05: only D2)
cd ~/GitHub/geco-bern/DBEN_global; STEPS="02 03 04 05" bash analysis/main.sh D1D3 D2 # drivers exist: no 01; D1D3 gives D1 and D3
# Logs: analysis/logs/<date>_<commit>/ (SLURM logs log-slurm-<step>_<date>_<commit>_<job>.out, job IDs
# main_<date>_<commit>.jobs, timing report timing-main_<date>_<commit>.txt once all jobs have ended).
# Progress: squeue --me; timing so far: bash analysis/main.sh report analysis/logs/<date>_<commit>/main_<date>_<commit>.jobs
# Failed array tasks: resubmit them from the worktree
# (cd ../DBEN_global_run_<commit>; sbatch --array=<i> analysis/02_run_simulations.sh D1), then the remaining steps
# from here (RUN_COMMIT=<commit> STEPS="03 04" bash analysis/main.sh D1).
# Log the run by its name (<out>_<commit>) in the tweaking log of R/params_biomeEP.R. Once all its jobs have ended:
cd ~/GitHub/geco-bern/DBEN_global; bash analysis/main.sh remove-worktree ../DBEN_global_run_<commit>
```

## TL;DR step by step (instead of analysis/main.sh)
```sh
# The jobs below run from this checkout: it must stay at the commit, without uncommitted changes, until they have
# ended (step 02 checks it). The outputs are named by that commit, <out>_<commit>.

# 3. map2tidy of NetCDF and creation of BiomeEP driver files (per longitude)
cd ~/GitHub/geco-bern/DBEN_global; sbatch analysis/01_prepare_drivers.sh

# 3a. optional, before a global run: test the setup on 50 cells across biomes, compared with observations
# (optional, in data/validation/) and with the previous run (--ref <run>: another run). Tables and figures go to
# data/outputs_biomeEP/transect/<run ID>/, run ID <NNN>_<commit>. Log each run in the tweaking log of R/params_biomeEP.R.
cd ~/GitHub/geco-bern/DBEN_global; bash data-raw/proc_ForC.sh
Rscript data-raw/proc_NPP_Multi_Biome.R     # Earthdata Login or a locally downloaded ZIP
bash data-raw/proc_FluxDataKit.sh          # daily tower fluxes and site metadata
Rscript data-raw/proc_FIA.R                # FIA plots of Vermont, West Virginia and Colorado
cd ~/GitHub/geco-bern/DBEN_global; sbatch analysis/02a_testrun_transect.sh [--ref <run>]

# 4. run simulation (D1, D2, ...) and derive the D-BEN outputs (per longitude). Commit first: the outputs of a run
# are named by the git commit of this project, <out>_<commit> (e.g. data/outputs_biomeEP/D1_bee0961/; R/run_name.R).
# land-use setups, from the D1 drivers of step 3. (see "Land-use simulations D3 and D2" below)
cd ~/GitHub/geco-bern/DBEN_global; sbatch analysis/02_run_simulations.sh D1D3   # D3 (and D1 again in single simulation (more efficient))
cd ~/GitHub/geco-bern/DBEN_global; sbatch analysis/02_run_simulations.sh D2

# 5. merge output files per longitude to a single global NetCDF per output variable, per run <out>_<commit>
cd ~/GitHub/geco-bern/DBEN_global; sbatch analysis/03_gather_outputs.sh D1_<commit>
cd ~/GitHub/geco-bern/DBEN_global; sbatch analysis/03_gather_outputs.sh D3_<commit>
cd ~/GitHub/geco-bern/DBEN_global; sbatch analysis/03_gather_outputs.sh D2_<commit>

# 6. maps of the global NetCDF files at selected years (data/outputs_biomeEP/NetCDF_plots/<out>_<commit>/)
cd ~/GitHub/geco-bern/DBEN_global; sbatch analysis/04_plot_NetCDF.sh D1_<commit> 1901,1950,2000,2025   # optional: variables, e.g. cveg,lai,gpp

# 7. D2 only: FIA benchmark (needs the FIA exports of step 4., SAVE_FIA=1 sbatch analysis/02_run_simulations.sh D2,
# and data-raw/proc_FIA.R); tables in data/outputs_biomeEP/D2_<commit>/fia_benchmark/
cd ~/GitHub/geco-bern/DBEN_global; sbatch analysis/05_benchmark_fia.sh D2_<commit>
```

## Transect observations

The observation data sets used for validation (ForC, ORNL DAAC NPP, FluxDataKit, FIA) are kept in
`data/validation/<data set>/` (gitignored), apart from the inputs needed to run the simulations.

The transect has the 25 cells of the runs 001-004 and 25 cells added for the observations (`obs_cells` in
`analysis/02a_testrun_transect.R`). `summary.txt` lists each comparison and the scores over all sources, mean
|ln(sim/obs)| per cell, source and variable (each capped at ln 10): overall, per source and variable, and per group
of biomes; `obs_comparison.csv` holds the values. The ForC score of the tweaking log (first 25 cells) is still printed.

**ForC v4.0.** Stocks and fluxes of mature forests within 100 km of a cell (`data-raw/proc_ForC.sh`,
`forc_comparison.csv`). In the scores over all sources each ForC site counts only for its nearest cell.

**NASA ORNL DAAC NPP Multi-Biome.** Rio Mayo (steppe), Toolik Lake (tundra), Jädraås (boreal forest), Walker
Branch (temperate forest) and Kade (tropical forest). Run `Rscript data-raw/proc_NPP_Multi_Biome.R` with an
authorized Earthdata Login in `~/.netrc`, or pass the ZIP downloaded through Earthdata as the first argument. The
importer writes `data/validation/NPP_Multi_Biome/npp_sites.csv`. `npp_comparison.csv` has, per record, the
vegetation, management, biomass and NPP components, and the simulated means of the study years. Dry mass is
converted with a carbon fraction of 0.47. An observed total NPP requires both components. The simulated
aboveground stock is wood plus the maximum leaf C of the year, as grassland and tundra records are peak biomass.
[ORNL DAAC dataset](https://doi.org/10.3334/ORNLDAAC/1352).

**FluxDataKit v3.4.2.** 19 towers (`fdk_id` of `obs_cells`, plus Howard Springs and Dinghushan in the first 25
cells). Run `bash data-raw/proc_FluxDataKit.sh` for the three published rsofun files. The cells with a tower run
with daily output, kept as weekly means. `fdk_weekly.csv` pairs the weekly GPP and ET (weeks with at least 5
valid days, within the source's separate good-year windows for GPP and latent heat); `fdk_comparison.csv` has, per
tower, the annual totals from these weeks and the correlations of the weekly values and of the mean seasonal
cycles (`fdk.png`). Daily mean latent heat is converted using 2.45 MJ per kg of water. The model ET is
transpiration plus soil evaporation. These comparisons use the D1 grid cell and CRU-JRA forcing. Tower
footprints and site meteorology are relevant when interpreting differences. Cite the contributing tower products
when using these observations. [Versioned data](https://doi.org/10.5281/zenodo.14808331) ·
[Evaluation workflow](https://github.com/geco-bern/eval_rsofun_et/tree/main/analysis).

**FIA plots in the cell.** For the cells in Vermont, West Virginia and Colorado (`Rscript data-raw/proc_FIA.R`),
`fia_comparison.csv` has the live aboveground tree C per forest area and its shares by PFT of the FIA plots in the
cell (most recent visit since 2010, all forest land; crosswalk of `R/benchmark_fia.R`), next to the simulated
trees of D1. The shares test the competition of `TmE` and `TmD`. The tree C is not scored: FIA samples forest of
all ages and uses, D1 has old stands without land use. The statewide comparison with D2 is the benchmark below.

## FIA forest PFT benchmark

The pilot compares D2 with FIA in Vermont, West Virginia, and Colorado. It defaults to the 2023
inventory evaluation, which combines several FIA measurement years, and the 2023 BiomeEP output.
Use `FIA_YEAR` for another evaluation year and `FIA_STATES` for a comma-separated subset.

```sh
Rscript -e 'renv::restore(packages = "rFIA")'
Rscript data-raw/proc_FIA.R
Rscript analysis/05_benchmark_fia.R --observations

# On UBELIX, with the usual D2 inputs available. For the default 36 longitude chunks.
SITES="$(Rscript analysis/05_benchmark_fia.R --sites)" &&
  test -n "$SITES" && SAVE_FIA=1 SITES="$SITES" sbatch --array=8-11 analysis/02_run_simulations.sh D2

# After the selected D2 jobs finish.
Rscript analysis/05_benchmark_fia.R

# For a global D2 run, analysis/main.sh runs it as step 05 (SAVE_FIA=1 in step 02), with the tables in
# data/outputs_biomeEP/D2_<commit>/fia_benchmark/; alone: sbatch analysis/05_benchmark_fia.sh D2_<commit>
```

The benchmark writes `pft_carbon_shares.csv`, `mixed_forest_area.csv`, and
`species_crosswalk.csv` under `data/validation/FIA/benchmark/`. The observations-only command writes
the FIA columns under `data/validation/FIA/observations/`. The comparison reads the selected-cell exports in
`data/outputs_biomeEP/D2_<commit>/test/fia/` (by default the newest). Set `FIA_MODEL_DIR` to use a full D2 run
exported with `SAVE_FIA=1`, for example `data/outputs_biomeEP/D2_<commit>/fia/`.

Carbon shares use live tree aboveground carbon from FIA's `CARBON_AG` and BiomeEP's annual maximum
leaf carbon plus 80% of wood carbon, following the D-BEN aboveground wood conversion. The cutoff
is 1 inch in FIA and 2.54 cm DBH in BiomeEP. FIA measures some woodland species at the root collar.
The temperate crosswalk maps evergreen conifers to
`TmE` and deciduous broadleaf trees to `TmD`. Species outside the represented groups are reported
as unmapped and their carbon remains in the denominator. Tropical PFTs have no assigned FIA species
in these states.

A forest unit is mixed when two or more mapped tree PFTs each account for at least 20% of its live
aboveground tree carbon. Set `FIA_MIX_MIN` to change the cutoff on both sides. FIA applies the rule
within plot conditions and estimates the mixed fraction of all forest land with rFIA post-stratification.
BiomeEP applies it within primary and secondary land units before weighting by their forest fractions
and the grid area inside each state boundary. The area table reports model coverage. Differences
are reported when BiomeEP covers at least 99% of the state so partial exports can be inspected
without treating them as statewide comparisons. The model's land units and FIA conditions represent
different spatial scales.
[FIA DataMart](https://research.fs.usda.gov/products/dataandtools/fia-datamart) ·
[rFIA estimation](https://doserlab.com/files/rfia/reference/custompse) ·
[Census boundaries](https://catalog.data.gov/dataset/2023-cartographic-boundary-file-shp-state-and-equivalent-entities-for-united-states-1-5000).

## Parameter tweaking plan

The PFT parameters (`R/params_biomeEP.R`) are tweaked by hand against the observations of the transect
(`analysis/02a_testrun_transect.R`, see "Transect observations"), one change per transect run, each run logged in
the tweaking log at the top of `R/params_biomeEP.R`. The transect runs D1 (no land use, old stands): it matches the
mature stands of ForC and, for fluxes, the towers. FIA samples forest of all ages and uses: its tree C and
mixed-forest area are checked against D2 at milestones (`SAVE_FIA=1` with `SITES`, then `analysis/05_benchmark_fia.R`).
The steps go from the processes that drive the others (water, phenology, GPP) to those that depend on them
(allocation, composition, biomass, soil), so that a later step does not compensate an error of an earlier one.
Fire and the dynamics of grasses against trees are out of scope.
Step-by-step tweaking

| Step | Process | Constrained by | Parameters, model changes |
|---|---|---|---|
| 0 | Baseline (run 005) | all sources | none |
| 1 | Water balance (structural) | tower ET, weekly; tower GPP in dry periods | transpiration (daily mean VPD, no interception), then `soilm_thetastar`, `soilm_betao` |
| 2 | Cold-zone phenology (structural) | ForC and ORNL in boreal and tundra cells, towers US-BZS, US-ICh | leaf turn-off (`gdd_crit` + 600, never reached in the tundra), Yakutia separately (drought or cold) |
| 3 | GPP level | tower GPP (level and seasonal cycle), ForC GPP | `kphio`, `kphio_par_a`, `kphio_par_b`, `LAI_light` |
| 4 | Carbon use efficiency | ForC NPP/GPP and Rh, ORNL above- and belowground NPP | `tf_base`, `gamma_SW`, `gamma_FR`, `phiRL` |
| 5 | Composition (TmE vs TmD, TrE vs TrD) | FIA PFT shares in the transect, deciduous towers (DE-Hai, US-Bar, US-MMS) | `LMA`, leaf life span, mortality, phenology, bioclimatic limits |
| 6 | Biomass | ForC AGB and biomass | `mortrate_d_c`, `A_mort`, `B_mort`, `mortrate_d_u` |
| 7 | Soil C | ForC soil C (to different depths, not scored) | `K1`, `K2` |
| 8 | Additional PFTs (gaps of the six D-BEN PFTs) | towers of grasslands and semi-arid sites (US-KFS, US-Var, US-SRM, US-Wkg, AU-ASM) and of the tundra (US-ICh); ForC and ORNL in the tundra cells and Yakutia; FIA PFT shares (Vermont, Niwot Ridge, San Juan); ForC in SE_China, Puechabon | C4 grass activated: C4 photosynthesis of the P-model for `pt` = 1 (done: runs 023-029). Postponed: new PFTs where the six leave gaps (runs 010, 020): tundra shrub, boreal deciduous needleleaf (larch), boreal and temperate conifers (one TmE now), subtropical and Mediterranean evergreen broadleaf; D-BEN outputs need a mapping of the new PFTs |
| 9 | Global | random sample of ~1000 cells (NaN, run time, cohorts ≤ 300), then global D1, then D2 with FIA | none |

Baseline (run 005, score over all observations 0.70): GPP of temperate and boreal forest towers is close to the
observations (0.86–1.15) with the right seasonal cycle, but their ET is only 0.35–0.73 of it; grassland and
Mediterranean towers are simulated as evergreen TmE forest (GPP up to 3.2x); Bonanza Creek, Imnavait and Toolik
Lake are bare; TmE has all the tree C in the temperate cells, where FIA has 78–91% deciduous TmD. Steps 1, 2 and 5
are therefore the main ones.

Status: step 1 done (runs 006-009): the VPD of the forcing is the daytime mean, weighted by radiation from the
6-hourly CRU-JRA values (`params_forcing$vpd = "radiation"`, `data-raw/proc_crujra_daily.sh`), and the canopy
intercepts rain (`canopy_storage`, `interception_frac`). Forest tower ET 0.95 of observed (median), GPP unchanged.
Left for later steps: the winter ET of deciduous forests simulated as evergreen, GPP of the dry towers, the semi-arid
vegetation.

Status: step 2 done (run 010): the cold cells were bare because of their carbon balance, not because of the leaf
turn-off. Bonanza Creek is vegetated (TmE, GPP 0.83 against 0.78 of the tower) since the seedlings no longer die
at the annual starvation test while their NSC is still positive (`starvation_nsc_fraction` 0). Deciduous PFTs no
longer respire the growth respiration of the last day of the season through their dormancy (rsofun fix). The
leaf-off of BiomeESS is available (`params_tile$leaf_off_days`) but unused (no cell gained). Score 0.67 -> 0.57,
boreal 1.32 -> 0.92. Left: the tundra and Yakutia stay bare, a gap of the six D-BEN PFTs (TmD and C3G do not
outgrow the seedling in short seasons, TmE is excluded there; no tundra shrub, no larch); the Kazakh steppe is now
TmE forest. Next: step 3.

Status: step 3 done (runs 011-012). Without `interception_frac` (run 011), the winter ET of the deciduous towers is
right (Bartlett 1.27 -> 1.07 of observed). GPP is right at the temperate and boreal towers (0.85-1.13 of observed,
seasonal correlation 0.91-1.00), so `kphio_par_a`, `kphio_par_b` and `LAI_light` are kept. The wet tropical forests
use light better than simulated: 0.22-0.26 g C per mol PPFD observed, 0.14-0.18 simulated as in all forests (the
P-model has no diffuse light). `kphio` of TrE is therefore 0.06 instead of 0.05 (run 012). GPP of Amazon, Borneo
and Paracou is now 0.74-0.93 of observed (before 0.62-0.77). Score 0.565 -> 0.554, tropical 0.32 -> 0.22. Left: the
savannas (TrE 78-100%) are too productive, which is a composition question (step 5); Canada boreal ForC GPP 1.42x,
Puechabon 1.51x. Next: step 4.

Status: step 4 done (runs 013-014). Run 013 reads the transect drivers from the new D1 bands of step 01 (identical
to before). Autotrophic respiration in BiomeEP is mostly growth respiration (half of growth) and leaf respiration;
stem and root maintenance respiration (`gamma_SW`, `gamma_FR`) are small, because their temperature factor is only
0.2-0.3 in temperate climates. Raising them lowers CUE in the tropics more than in the temperate forests, the
opposite of what ForC shows, and a higher `phiRL` (more fine roots) leaves CUE unchanged. `tf_base` is therefore 1.75
instead of 1.5 (run 014): CUE (NPP/GPP) of the temperate forests is now 0.48 (ForC 0.35-0.38) and that of the
Amazon 0.38 (0.36). ForC score 0.358 -> 0.328, all 0.554 -> 0.556 (losses at Niwot Ridge and the Santa Rita
tower). Left: temperate CUE needs more maintenance respiration in cool climates, which is structural (temperature
response of stem and root respiration); Rh is still 1.5x of ForC (soil, step 7). Next: step 5.

Status: step 5 done (runs 015-020). TmD could not exist with `phiRL` 3.5: its fine roots, 4x the leaf C, are half
lost at each leaf-off. `phiRL` of TmE and TmD is 1.5 (run 015, which doubled their plant C), and TmD has thinner
roots (`root_r`, run 016). The TmD of run 016 (FIA 30 points) was partly evergreen: with D-BEN's `tk_crit` of
15 deg C, a cool spell in October started its leaf-off, and the next warm spell, 1-3 weeks later, its leaf-on before
all leaves had fallen (LAI down to 0.6-2); these leaves stayed until a cool spell in late April or May, when the
same happened again (the next leaf-off needs `gdd_crit` + 600 GDD since the last one). Morgan Monroe (100% TmD) had
an LAI of 3 in January in 23 of the 30 winters 1991-2020, and a winter GPP of 0.81 g C m-2 d-1 (observed -0.04).
`tk_crit` 10 deg C (run 017), `gdd_crit` 200 (run 018) and a minimum dormancy of 60 days as in BiomeESS
(`days_dormant_min`, rsofun 4500de7, run 019) removed this. TmD then lost against TmE: alone at the deciduous
towers, its GPP is only 0.66-0.79 of observed (summer peak too low, timing right), so `kphio` of TmD is 0.06 (run
020). Score 0.556 -> 0.522, ForC (first 25 cells) 0.328 -> 0.445 (plant C, step 6), FIA 47 -> 59 points. TmD
40-85% in West Virginia, E_USA, Morgan Monroe and Walker Branch, but Vermont and Bartlett stay TmE. In the
savannas TrE wins in all tests: drought leaf-off as in BiomeESS (rsofun scratch build) only weakens TrD, because
keeping leaves in the dry season costs nothing without plant hydraulics. `kphio` of setup S6 of Paredes et al.
(2025) gives 1.13-1.29x the temperate and boreal GPP (not adopted). Left for step 8: one TmE PFT for the boreal
and the temperate conifers; TmD stands for evergreen broadleaf (SE_China) and larch (Yakutia). Next: step 6.

Status: step 6 done (run 021). The target was the turnover of biomass, not biomass itself, because part of the excess
comes from NPP (step 4). Wood stayed 52-71 years in the temperate and boreal forests, so `mortrate_d_c` of TmE and TmD
is 0.05 instead of 0.01 and 0.02 (run 021); now 30-55 years. Score 0.522 -> 0.478, ForC (first 25 cells) 0.445 ->
0.392, ForC biomass 0.66 -> 0.47, AGB 0.64 -> 0.48, FIA 59 -> 56 points. Understory mortality (`mortrate_d_u`,
`A_mort`, `B_mort`) keeps the BiomeE defaults: lower values of the first two made the scores slightly and the FIA
shares clearly worse. Left: the boreal biomass is still too high (Canada boreal 2.2x of ForC) because of its NPP
(1.9x). Known limitation: trees of 2.5-12.7 cm DBH are too few, 30-294 per ha in Vermont, West Virginia and San
Juan, where FIA has 658-1158 in stands of at least 80 years; basal area (28-31 against 30-37 m2 per ha) and the
classes above 20 cm are close. The canopy is always closed, and seedlings below it have an NPP of about 0, so they
die or wait at 0.6 cm DBH until a gap opens. This will show in the stem numbers per size class of the D-BEN outputs.
Next: step 7.

Status: step 7 done (run 022). ForC soil C covers 8 cells at different depths, so the soil organic C to 1 m depth of
WISE30sec (Batjes 2016, not part of this project) was used as reference: with `K2` 0.05, soil C was about right in the
tropics, but 3.1x in the temperate and 2.2x in the boreal cells. Part of it is dead wood and litter, which WISE30sec
does not include, and part comes from the NPP (step 4). `K2` is now 0.08 (temperate 1.9x, boreal 1.4x, tropics 0.7x;
with the dead wood and organic layer of ForC added to WISE30sec 1.1x, 1.0x, 0.6x). `K1` is kept (the fast pool is
small). The vegetation and the score (0.478) do not change. Left: decomposition slows down too much towards cold
climates for one `K2` (temperature response in rsofun); only dead wood enters the slow pool (`fsc_fine` 1, `fsc_wood`
0), so grasslands would build up hardly any slow soil C (relevant for step 8). Next: step 8.

Status: step 8 partly done: grasses (runs 023-029, score 0.478 -> 0.435); the additional PFTs are postponed. rsofun
621f5fc corrects the annual fluxes of grasses, lets overlapping crowns share the light, has C4 photosynthesis (`pt` =
1), and no longer removes all grasses older than 3 years once any other plant is in the cell. Grasses got smaller root
costs, C4 grass a limit of 3000 growing degree days instead of a warm winter, and C3 grass leaves from 3 deg C and a
maximum LAI of 1. C3 grass now holds the tundra (GPP 2.1x, ET 0.55x at Imnavait), C4 grass the Sahel and Alice Springs
(GPP 3.0x). Left: Central Australia flips between C3 and C4 grass with tiny parameter changes; the grasslands of Kansas,
Kazakhstan and California stay forests (no fire, grazing or mowing in D1), and would need a C3 grass with a higher LAI;
the GPP of C4 grass in Alice Springs (water limitation?). Next: step 9.

## Next steps:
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
  - [x] decide on value for A and B for mortality
  - [ ] decide on value for phiCSA (Huber value)
  - [ ] decide on value for internal_gap_frac, phiRL, LAI_light
- [x] aggregated 6-hourly CRUJRA to daily based on the minimum input forcing (see [plan below](#plan-daily-biomeep-forcing-from-gcb2026-crujra))
- [x] setup and run `01_prepare_drivers.R` for a few example coordinates
  - [x] setup simulation `D1`
  - [x] setup clearcut and setup simulation `D3`
  - [x] setup LUH2 inputs (/storage/capacity/occr_geco/data_2/archive/LUH2-GCB2026_chini_2026/)
  - [x] setup simulation `D2`
  - [ ] (OPTIONAL: setup simulation `D4`)
- [x] define needed outputs and setup in `R/postprocess_output_for_AI4PEX_DBEN.R`
- [x] run simulation `D1` for a few example coordinates in `02_run_simulations.R`
- [x] setup `src/run_D1.sh` on UBELIX
- [x] gather created outputs for all gridpoints for `D1` to `D3` with `analysis/03_gather_outputs.R` or `src/03_gather_outputs.sh`
- [ ] hand-in to LUBox

Potentially:
- [x] Update BiomeEP to output ann_max LAI for each cohort in addition to year-end value.
   - [x] rsofun 350b548 (branch DBEN_global): `output_annual_cohorts$leafC_max` and `$Aleaf_max`, the maximum
     per tree during the year. `cleaf` and `lai` use them, so the runs need no daily output
     (`do_daily_diagnostics = FALSE`, except with `SAVE_RAW=1`)
- [ ] Update rsofun: rename Nfixrate0 => NfixRate0 ??
- [x] Update rsofun: allow for more NCohortOutputs (also document if it is relevant in memory use)
   - rsofun 350b548: `NCohortMax` 150 instead of 50 (test cells with 2 PFTs had up to 58 cohorts), with a
     warning when cohorts are missing; rsofun 8e1ac0b: 300 (17 test cells with 8 PFTs had up to 91 cohorts).
     Measured per cell (Bern, daily output off): run time unchanged; only the output array that rsofun returns
     grows, temporarily in each worker: peak memory during the run with 50 / 150 / 300 cohorts D1 21 / 24 / 44 MB,
     D1D3 24 / 30 / 76 MB, D2 38 / 125 / 242 MB (before, with the daily output: D2 284 MB). The stored outputs
     keep only the existing cohorts (D2 10.6 MB per cell)
- [x] check why all trees die at 18.75 deg N (hot desert: 28.6 °C mean, 87 mm of rain a year), even though we do not have a soil water limitation. This appears linked to the hight kc_jmax of 0.58 instead of previous default of 0.41.

## Derive daily BiomeEP forcing from GCB2026 CRUJRA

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
0. Download data manually as described in `data-raw/download_forcing.R`

1. **[`data-raw/proc_crujra_daily.sh`](data-raw/proc_crujra_daily.sh)** (implemented; one SLURM array task per year 1901–2025):
   ```bash
   cd ~/GitHub/geco-bern/DBEN_global
   sbatch data-raw/proc_crujra_daily.sh                # all years
   sbatch --array=1950 data-raw/proc_crujra_daily.sh   # single year
   ```
   Output: one file per year, `crujra3_daily_BiomeEP_for_DBEN/crujra_daily.<year>.nc`, with all 7 variables, chunked per
   longitude column (`time/365,lat/360,lon/1`). Reading one longitude band then takes 0.1 s instead of
   1 s (whole-globe chunks), which is what step 2 needs. ~1 min per year on 4 cores, ~560 MB per year
   (~70 GB for 1901–2025). Values match an independent numpy recomputation at Bern to float32 precision.
   Years whose output already exists are skipped (`FORCE=1` recomputes them).

Steps 2 and 3 run together in `analysis/01_prepare_drivers.R`, as a SLURM array over longitude chunks:
   ```bash
   cd ~/GitHub/geco-bern/DBEN_global
   sbatch analysis/01_prepare_drivers.sh                # global, 36 chunks of 10 deg
   sbatch --array=19 analysis/01_prepare_drivers.sh     # one chunk (0 to 10 deg E, contains Bern)
   ```

Steps 2–4 follow the structure of [grsofun](https://github.com/geco-bern/grsofun), organised by
longitude band (720 bands of 0.5°, file suffix `_LON_+007.250`). Functions are in
[`R/prepare_BiomeEP_drivers.R`](R/prepare_BiomeEP_drivers.R).

2. **Stage A: tidy by longitude band** (`tidy_crujra_daily()`, ~ `grsofun_tidy()`; Task 0.1 of
   `analysis/01_prepare_drivers.R`): `map2tidy` reads one band from all yearly files and writes
   `crujra3_daily_BiomeEP_for_DBEN/tidy/crujra_daily_LON_*.rds` =
   `tibble(lon, lat, data = list(tibble(datetime, temp, tmax, rain, patm, ppfd, wind, vpd)))`,
   land cells only. This replaces merging the years with `cdo mergetime`, which would keep the
   whole-globe chunks and so not speed up per-gridcell reads.
3. **Stage B: rsofun drivers per band** (`build_drivers_biomeEP_byLON()`, ~ first half of
   `grsofun_run_byLON()`; Task 0.3): per DBEN simulation `<sim>` (`D1`, `D2`, `D3`; `settings$simulations`)
   `data/drivers_biomeEP/<sim>/drivers_biomeEP_<sim>_LON_*.rds` (gitignored; `get_filnam_drivers()`) with one row per land gridcell and
   the columns of `rsofun::biomee_p_model_drivers` that depend on the gridcell: `sitename`
   (`grid_LON_+007.250_LAT_+046.750`), `site_info` (lon, lat, elv) and `forcing` (date, hod, temp, tmax, rain,
   vpd, ppfd, patm, wind, co2). `co2` is joined by year; `elv` is `NA` (required by rsofun, but
   not used by BiomeE, which takes the air pressure from `patm`). Optionally
   restrict to the benchmark cells (`cells = cells_benchmark`). Rebuild only after changing the forcing.
   **Parameters**: `params_siml`, `params_tile`, `params_species` (the PFTs), `init_cohort` and `init_soil` are
   defined in [`R/params_biomeEP.R`](R/params_biomeEP.R) and not stored in the driver files: step 02 adds them
   (`set_params_biomee()`), reruns the bands that ran with other parameter values or rsofun (edits of comments do
   not count), and stores them with each output file (attribute `provenance`, with the rsofun and git commits).
   Step 03 refuses to gather bands that ran
   with different parameters or rsofun, and writes the commits into the netCDF attributes.
   **Soil water and water limitation** (rsofun c3525ce): GPP is reduced by the soil moisture stress of the P-model
   (`soilm_thetastar` = 144 mm, `soilm_betao` = 0, as the P-model of Stocker et al. 2020), and cohorts transpire.
   The 2 m soil of BiomeE holds `FLDCAP * 2000` mm (`WILTPT` = 0), with `FLDCAP` per gridcell from the rooting
   zone water storage capacity of Stocker et al. (2023), `data/whc_stocker_2023/whc_stocker2023_0.5deg.nc`
   ([`data-raw/proc_whc_stocker.sh`](data-raw/proc_whc_stocker.sh)): `FLDCAP = whc / 2000 mm`, at most 1 (75
   cells), cells without whc (2467 of 67420) from the nearest cell with one. `root_zeta` per PFT from the root
   profiles of Jackson et al. (1996). A newer whc file also makes step 02 rerun the bands.
   **Bioclimatic limits** (rsofun 90126ba): each PFT has the limits of survival and establishment of LPJ
   (Sitch et al. 2003, Table 2; `tkmin_surv`, `tkmin_est`, `tkmax_est`, `gdd5min_est`), compared with 20-year
   running means of the coldest-month temperature and of GDD5 of the gridcell. A PFT is seeded and recruits only
   within its limits, and dies below `tkmin_surv`.
   **Turnover of deciduous leaves** (rsofun 5a5e010): leaves of a deciduous cohort that have
   stayed on longer than the leaf life span (`leafLS = c_LLS * LMA`) turn over at `1/leafLS` per year, as those
   of evergreens; before, deciduous leaves that were never shed (always warm and wet) did not turn over.
   **Species recovery** (rsofun cc69f70a): every 5 years (`species_recovery_years`), the PFTs
   that died out in a cell and can establish there are seeded again as in `init_cohort`, with C and N from the
   slow soil pool (as `do_RecoverSP` of BiomeESS); before, a PFT that died out (e.g. in a drought) never came back.
   rsofun before 231496f read past the end of `init_soil` (initial phenology temperature), so results of some
   cells depended on R's memory, e.g. on how the cells were spread over processes.
   **Interception** (rsofun 0930980, pinned: 621f5fc): the canopy holds up to `canopy_storage * LAI` mm of the rain
   of a day (`params_tile$canopy_storage`), which evaporates the same day, at most at the Priestley-Taylor rate of
   the shortwave radiation absorbed by the canopy; it does not reach the soil and is reported in `Evap`.
   **Starvation and dormancy** (run 010; rsofun 644c5cd): a cohort dies at the end of a year only when its NSC
   is negative (`starvation_nsc_fraction` = 0; rsofun default 0.01 of the maximum leaf C, which killed the TmE
   seedlings of Bonanza Creek), and deciduous cohorts no longer respire, every day of their dormancy, the growth
   respiration of the last day of the growing season (rsofun bug fix).
   **Minimum dormancy** (run 019; rsofun 4500de7): a deciduous cohort puts out leaves, and counts the GDD for it
   (`gdd_crit`), only `days_dormant_min` days after its leaf-off (as `Days_thld` of BiomeESS; rsofun default 0:
   no minimum). TmD has 60: before, it put out new leaves in warm autumns and kept them through the winter.
4. **Stage C: run per band** (`analysis/02_run_simulations.R`, [`analysis/02_run_simulations.sh`](analysis/02_run_simulations.sh)):
   SLURM array over the same longitude chunks as step 01 → `rsofun::runread_biomee_f()` per cell (16 cells
   in parallel) → `postprocess_output_for_AI4PEX_DBEN()` → one D-BEN output RDS per band,
   `data/outputs_biomeEP/<sim>_<commit>/DBEN-output_biomeEP_<sim>_LON_*.rds`, gathered in step `03`. The run is
   named by the git commit of this project (`R/run_name.R`): a run of all cells needs a clean working tree, and
   `analysis/main.sh` fixes the commit at submission (`RUN_COMMIT`), so do not commit while a run is queued.
   ~37 s per cell (1901 spin-up years + 125 years), ~71,000 land cells, i.e. ~730 CPU hours per simulation.
   `SAVE_RAW=1` also keeps the raw rsofun output (~5 MB per cell) and plots the cells in `PLOT_SITES`
   (`R/plot_BiomeEP_output.R`); `SITES` runs only some cells (outputs in `data/outputs_biomeEP/<sim>_<commit>/test/`,
   also with uncommitted changes: `<commit>-dirty`, with `git_diff.patch`);
   `OVERWRITE=1` reruns bands that are up to date (needed after changing rsofun, which the up-to-date check
   does not see). Run interactively (without arguments), the script runs the test case: D1 in the reference
   cells (Bern and the cells of the D-BEN sites FIN, BIA, BCI), with raw output and plots.
   The cells run in forked workers, one per cell, each pinned to its own CPU of the job
   ([`R/lapply_pinned.R`](R/lapply_pinned.R)): with `parallel::mclapply()` the kernel crowded all 16 workers of a
   task onto 2 of its 16 CPUs on a shared node (CPUs spread over 5 NUMA nodes, 2026-12-07, chunk 100–110° E:
   bands 3–8 times slower). `PIN_WORKERS=0` uses `mclapply()` again. The log gives per band the time to read
   the drivers, to run the cells (cells/min) and to postprocess and write.

[`analysis/main.sh`](analysis/main.sh) submits steps 01 to 05 as a chain of SLURM jobs
(`bash analysis/main.sh D1`, from the login node), from a git worktree at the commit of the run (see the TL;DR):
step 00 restores renv in the worktree, task i of step 02 starts when task i of step 01 has succeeded, step 03
when all of step 02 has, step 04 when its step 03 has, and step 05 (D2) when its step 02 has. A last job writes
the timing of each step (wall time, summed task time, CPU hours, from `sacct`) to
`analysis/logs/<date>_<commit>/timing-main_<date>_<commit>.txt`, next to the SLURM logs of the run;
`bash analysis/main.sh report analysis/logs/<date>_<commit>/main_<date>_<commit>.jobs` shows it at any time.

Checks: monthly totals of `rain` vs. the 6-hourly `pre`; ranges against `rsofun:::build_forcing()`
limits (e.g. `patm` 1e4–1.2e5 Pa); comparison with the old `ingestr` CRU forcing at the example sites.


## Land-use simulations D3 and D2
D3 and D2 use the land-use (LULUC) capabilities of BiomeEP (several land units (LU) per gridcell,
`init_lu` and `luc_forcing`, see `vignette("biomee_luluc", package = "rsofun")`). Their drivers are derived per
band from the D1 drivers of step 01 (same climate and parameters) and are not stored:
[`R/prepare_BiomeEP_drivers_LULUC.R`](R/prepare_BiomeEP_drivers_LULUC.R). They are run by the same scripts as D1
([`analysis/02_run_simulations.sh`](analysis/02_run_simulations.sh) `<sim>` with `<sim>` = `D1D3`, `D2` or `D2_<year>`;
same longitude chunks, pinned workers, `SITES`, `SAVE_RAW`, `PLOT_SITES`, `OVERWRITE`), and `bash analysis/main.sh D1D3 D2`
chains steps 02 and 03. [`R/postprocess_output_LULUC.R`](R/postprocess_output_LULUC.R) combines the forest LUs to
one forest per unit forest area, which then goes through `postprocess_output_for_AI4PEX_DBEN()` as in D1. With
`SAVE_RAW=1` the raw output of all LUs goes to `data/outputs_biomeEP/<sim>_<commit>/results_biomeEP_<sim>_LON_*.rds`.

**Mortality reporting.** In D2 and D3, `cmort` and `stemmort` also include the trees removed by the land-use
transitions, by their DBH immediately before the transition (rsofun output `output_luc_pretransition`). The parts
are written as separate files with the same units and dimensions: `_natural` (mortality of the cohorts) and
`_harvest` (primary forest harvest and secondary forest harvest) and `_clearing` (forest converted to nonforest)
in D2, `_clearcut` in D3 (only in 1950, per area cleared). Like all outputs they are per unit forest area after
the transitions, so `forest_frac` upscales them; removals in a year that leaves no forest in a cell are not reported.

- **D1D3** (`sbatch analysis/02_run_simulations.sh D1D3`): LU `primary` (fraction 1) is D1. On 1 January 1950,
  half of it moves to the empty LU `regrowth`, which starts from the initial cohorts (seedlings) on the soil, litter and
  water of the 1949 forest; the wood goes to the product pools. Moving area does not change the per-area state of
  `primary`, which stays identical to D1 (checked: raw and D-BEN outputs of step 02 and of this run are identical).
  Outputs: D3 = `primary` until 1949, then `regrowth` (`data/outputs_biomeEP/D3_<commit>/`,
  `sbatch analysis/03_gather_outputs.sh D3_<commit>`), and D1 = `primary` (`data/outputs_biomeEP/D1_<commit>/`, the
  same files as `sbatch analysis/02_run_simulations.sh D1`, `sbatch analysis/03_gather_outputs.sh D1_<commit>`): one
  run gives both. ~45 s per cell (D1 alone: ~37 s).
- **D2** (`sbatch data-raw/proc_luh2_DBEN.sh` once, then `sbatch analysis/02_run_simulations.sh D2`): land-use
  change of LUH2-GCB2026 (`/storage/capacity/occr_geco/data_2/archive/LUH2-GCB2026_chini_2026/`), as in TRENDY S3.
  [`data-raw/proc_luh2_DBEN.sh`](data-raw/proc_luh2_DBEN.sh) (CDO, ~5 min) aggregates the LUH2 states and transitions
  1699–2025 to 0.5° and to three LUs, as fractions of the land: `primary` (primf), `secondary` (secdf) and `nonforest`
  (all other states, no trees), with the transitions primary→secondary (primf_harv), secondary harvest (secmf_harv +
  secyf_harv, a self-transition that thins all cohorts), primary/secondary→nonforest and nonforest→secondary
  (`data/luh2_DBEN/`, gitignored). The LU fractions propagated with these transitions match the LUH2 states
  (max. difference ~1e-8; printed per band). Spin-up with the LU fractions of 1699, the climate of 1901–1920 and the
  CO2 of 1700–1719, then 1700–2025 with land-use change (1700–1900: climate of 1901–1920 recycled, CO2 of the year).
  D-BEN outputs per forest area (primary and secondary, weighted by their fractions), reported for 1901–2025;
  `forest_frac` = primary + secondary fraction of the land. ~100 s per cell with forest (two forest LUs), cells
  without forest are fast. `D2_<year>` (e.g. `sbatch analysis/02_run_simulations.sh D2_1901`) starts the land-use
  change in `<year>` (1700–1901): spin-up with the LU fractions of `<year> - 1`; `D2_1901` uses the D1 forcing
  (no land-use change before 1901). Outputs in `data/outputs_biomeEP/D2_1901_<commit>/`, `sbatch analysis/03_gather_outputs.sh D2_1901_<commit>`
  (netCDF files named `BiomeEP_D2_1901_*.nc`).

Caveats:
- **Tropical forests die in the D2 spin-up with `kc_jmax = 0.58`**: at the ~278 ppm of 1700–1719, GPP is 0 wherever
  `mj <= kc_jmax` (see the 18.75° N die-off above). E.g. at 7.75° E 4.75° N and 54.75° W 10.25° S there are no trees
  after the spin-up, while the D1 spin-up (~301 ppm) and `D2_1901` keep the forest; with `kc_jmax = 0.41`
  D2 from 1700 keeps it too. Decide on `kc_jmax` (or use `D2_1901`) before the global D2 run.
- rsofun 722d0c5: the LU presets (`"urban"`, `"cropland"`, ...) have no effect (`prepare_init_lu()` recodes the string
  `"preset"` instead of the column); the `nonforest` LU stays without trees because the initial cohorts are assigned to
  the forest LUs only (`init_cohort$lu_index`).
- Area that moves into a LU that is not empty dilutes its cohorts (no separate young stand): the secondary forest
  is one stand, without the age structure of a mosaic of harvested patches. A LU is re-seeded only when it was empty,
  so the secondary forest keeps at least 1% of its trees each year (`luh2_luc_cell(min_remain = 0.01)`); otherwise a
  harvest of the whole LU would leave it bare for good (~4% of the cells with secondary forest in LUH2-GCB2026).
  Where LUH2 harvests most of the secondary forest every year (e.g. 7.75° E 4.75° N from 2010: ~93%), its biomass
  goes to ~0.
- `nbp` is NaN (NA soil parameters, as in D1); it would not include the harvest and land-use change fluxes
  (product pools) either.


## Plan: run BiomeEP
```
# driver files of step 01: sitename, site_info, forcing; the other columns from R/params_biomeEP.R (set_params_biomee())
drivers_biomeEP$forcing # daily values for: date,hod,temp,rain,vpd,ppfd,patm,wind,co2
drivers_biomeEP$site_info # lon, lat, elv
drivers_biomeEP$params_siml # spinupyears,recycle,firstyeartrend,nyeartrend,steps_per_day,do_U_shaped_mortality,do_closedN_run,method_photosynth,method_mortality,do_daily_diagnostics
drivers_biomeEP$params_tile # soiltype,FLDCAP,WILTPT,K1,K2,K_nitrogen,MLmixRatio,etaN,LMAmin,fsc_fine,fsc_wood,GR_factor,l_fract,retransN,f_initialBSW,f_N_add,tf_base
drivers_biomeEP$params_species # [1] "lifeform"          "phenotype"         "pt"                "alpha_FR"          "rho_FR"           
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
drivers_biomeEP$init_cohort # init_cohort_species,init_cohort_nindivs,init_cohort_bl,init_cohort_br,init_cohort_bsw,init_cohort_bHW,init_cohort_seedC,init_cohort_nsc
drivers_biomeEP$init_soil   # init_fast_soil_C,init_slow_soil_C,init_Nmineral,N_input
```

## Merge postprocessed BiomeEP output to NetCDF
[`analysis/03_gather_outputs.R`](analysis/03_gather_outputs.R) (`sbatch analysis/03_gather_outputs.sh D1_<commit>`)
merges the per-band D-BEN outputs of a run of `02_run_simulations.R`
(`data/outputs_biomeEP/<sim>_<commit>/DBEN-output_biomeEP_<sim>_LON_*.rds`) into one global netCDF per variable,
following the example file in `data-raw/email_example_output_NetCDF/` (netCDF-4, float, dimensions
`(sizeclass|pft, time, lat, lon)` on the global 0.5° grid, `_FillValue` for cells that were not simulated).
All bands must have run at the commit of the run name. Output to (file names of the protocol)
- `data/outputs_biomeEP/NetCDF/D1_<commit>/BiomeEP_D1_cwood.nc` etc...
- `data/outputs_biomeEP/NetCDF/D2_<commit>/BiomeEP_D2_cwood.nc` etc...
- `data/outputs_biomeEP/NetCDF/D3_<commit>/BiomeEP_D3_cwood.nc` etc...
- `data/outputs_biomeEP/NetCDF/D4_<commit>/BiomeEP_D4_cwood.nc` etc...

Older runs, before the naming by commit, are in folders without a commit (e.g. `data/outputs_biomeEP/D1/`); steps
03 and 04 take such a name too (`sbatch analysis/03_gather_outputs.sh D1`).

For D2 and D3 (`analysis/02_run_simulations.R` with `D2` or `D1D3`), `forest_frac` and the comments of `forest_frac` and
`nbp` describe the land-use setup.





## Setup on UBELIX
Use the following R/RStudio version and modules at startup
```
2025.09.2+418-foss-2025a-R-4.5.1

module load CMake/3.31.3-GCCcore-14.2.0
module load UDUNITS/2.2.28-GCCcore-14.2.0
module load PROJ/9.6.2-GCCcore-14.2.0 # needed for 02_apply_pcwd...
module load GDAL/3.11.1-foss-2025a    # needed for 02_apply_pcwd...
module load GEOS/3.13.1-GCC-14.2.0
module load netCDF/4.9.3-gompi-2025a   # not the default netCDF (2024a): it does not work with R/4.5.1-gfbf-2025a

module load cURL/8.11.1-GCCcore-14.2.0
module load libxml2/2.13.4-GCCcore-14.2.0
module load libarchive/3.7.7-GCCcore-14.2.0
module load ICU/76.1-GCCcore-14.2.0
module load NLopt/2.10.0-GCCcore-14.2.0   # needed by nloptr, and with it rsofun


# and ensure you have pak and use renv with it
#install.packages("pak")
#options("renv.config.pak.enabled"=TRUE)
#renv::restore()
```
