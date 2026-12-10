#!/usr/bin/bash -l
#SBATCH --job-name=DBEN_02_run_simulations
#SBATCH --array=1-36%10        # longitude chunks: task i of N_CHUNKS (default 36, i.e. 10 deg = 20 bands of 0.5 deg)
#SBATCH --time=0-12:00:00      # per cell (1901 spin-up years): D1 ~37 s, D1D3 ~45 s, D2 ~100 s with forest (cells
                               # without forest are fast). D1 2026-12-07: tasks took up to ~2.5 h on 16 cores
#SBATCH --account=invest
#SBATCH --qos=job_icpu-stocker
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=16     # cells of a band in parallel, one worker per CPU (R/lapply_pinned.R)
#SBATCH --mem-per-cpu=2G       # ~0.45 GB per running cell, plus the band (D1 ~3 GB; D2 more: forcing from 1700). TODO: tune
#SBATCH --mail-user=fabian.bernhard@unibe.ch
#SBATCH --mail-type=fail
#SBATCH --output=analysis/logs/log-slurm-02_run_simulations-%x_%A_%a.out

# Runs analysis/02_run_simulations.R for one simulation and one longitude chunk per SLURM array task:
# <sim> = D1, D1D3 (D1 and D3 in one run), D2 or D2_<year> (e.g. D2_1901: land-use change from 1901), see
# analysis/02_run_simulations.R. BiomeEP for all cells of the driver bands of step 01
# (data/drivers_biomeEP/D1/drivers_biomeEP_D1_LON_*.rds; D1D3 and D2 are derived from them), and the D-BEN
# outputs per band data/outputs_biomeEP/<out>_<commit>/DBEN-output_biomeEP_<out>_LON_*.rds for each D-BEN
# simulation <out> of the run (D1D3: D1 and D3), merged by analysis/03_gather_outputs.sh <out>_<commit>.
# <commit>: git commit of this project (R/run_name.R); a run of all cells needs a clean working tree.
# The chunks are the same as in analysis/01_prepare_drivers.sh (same N_CHUNKS), so task i runs the bands
# that task i of step 01 built. Bands that are up to date are skipped, so failed tasks can be resubmitted
# with --array=<i>. Environment (see analysis/02_run_simulations.R): OVERWRITE=1 reruns all bands,
# SAVE_RAW=1 also stores the raw rsofun output and plots the cells in PLOT_SITES, SITES runs only some cells.
# SAVE_FIA=1 also writes the D2 FIA benchmark data by forest land unit.
#
# Usage:  ssh ubelix; cd ~/GitHub/geco-bern/DBEN_global
#         sbatch analysis/02_run_simulations.sh D1                  # global, 36 chunks
#         sbatch analysis/02_run_simulations.sh D1D3                # D1 and D3 (D2: needs data-raw/proc_luh2_DBEN.sh)
#         sbatch --array=19 analysis/02_run_simulations.sh D1       # test: one chunk, 0 to 10 deg E (contains Bern)
#         bash analysis/02_run_simulations.sh D1 7.7 7.8            # interactively (inside srun), a longitude range
#         SITES=grid_LON_+007.750_LAT_+046.750 SAVE_RAW=1 bash analysis/02_run_simulations.sh D1 7.7 7.8
#                                                                   # one cell, with raw output and plots (in .../D1_<commit>/test/)
#         bash analysis/main.sh D1D3 D2                             # steps 01, 02 and 03 as a chain of jobs

set -euo pipefail

echo "Started on: $(date '+%Y-%m-%d_%H-%M-%S')"
echo "Hostname: $(hostname)"
echo "Working directory: $PWD"   # Must be the project root (for renv and the relative paths)
[[ -f renv.lock ]] || { echo "run from the project root (cd ~/GitHub/geco-bern/DBEN_global)" >&2; exit 1; }

sim=${1:-}
[[ -n "$sim" ]] || { echo "give the simulation as first argument, e.g. D1" >&2; exit 1; }
if [[ $# -eq 3 ]]; then
  lon_min=$2; lon_max=$3
elif [[ $# -eq 1 && -n ${SLURM_ARRAY_TASK_ID:-} ]]; then
  # same chunks as analysis/01_prepare_drivers.sh: chunk i of n covers [-180 + (i-1)*360/n, -180 + i*360/n]
  n=${N_CHUNKS:-36}; i=$SLURM_ARRAY_TASK_ID
  (( i >= 1 && i <= n )) || { echo "array task ${i} outside 1-${n}" >&2; exit 1; }
  read -r lon_min lon_max < <(awk -v i="$i" -v n="$n" 'BEGIN{w=360/n; print -180+(i-1)*w, -180+i*w}')
else
  echo "give <sim> <lon_min> <lon_max> as arguments or run <sim> as SLURM array job" >&2; exit 1
fi
echo "Simulation: ${sim}, longitude range: ${lon_min} to ${lon_max}"

source analysis/load_modules_ubelix.sh

Rscript analysis/02_run_simulations.R "$sim" "$lon_min" "$lon_max"

echo "Finished on: $(date '+%Y-%m-%d_%H-%M-%S')"
