#!/usr/bin/bash -l
#SBATCH --job-name=DBEN_01_prepare_drivers
#SBATCH --array=1-36%10         # longitude chunks: task i of N_CHUNKS (default 36, i.e. 10 deg = 20 bands of 0.5 deg);
                               # %10: at most 10 tasks at once (and at most 12: more time out starting map2tidy's R workers)
#SBATCH --time=0-12:00:00
#SBATCH --account=invest
#SBATCH --qos=job_icpu-stocker
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=11     # one band per core (map2tidy in Stage A, mclapply in Stage B)
#SBATCH --mem-per-cpu=8G       # one band of 1901-2025 daily forcing is ~1 GB raw; TODO: tune after a test run
#SBATCH --mail-user=fabian.bernhard@unibe.ch
#SBATCH --mail-type=fail
#SBATCH --output=analysis/logs/log-slurm-01_prepare_drivers-%x_%A_%a.out

# Runs analysis/01_prepare_drivers.R (Stage A tidy climate + Stage B drivers for every simulation
# in settings$simulations) for one longitude chunk per SLURM array task. The globe is split into
# N_CHUNKS chunks (default 36, i.e. 10 deg); array task i processes chunk i, so single tasks can be
# resubmitted with --array=<i>. For 5 deg chunks: sbatch --array=1-72%10 --export=ALL,N_CHUNKS=72 ...
# Bands (and driver files) that already exist are skipped, unless settings$overwrite in the R script,
# so failed array tasks can simply be resubmitted.
#
# Usage:  ssh ubelix; cd ~/GitHub/geco-bern/DBEN_global
#         sbatch analysis/01_prepare_drivers.sh                 # global, 36 chunks (12 at a time)
#         sbatch --array=19 analysis/01_prepare_drivers.sh      # test: one chunk, 0 to 10 deg E (contains Bern)
#         bash analysis/01_prepare_drivers.sh 7.2 7.3           # interactively (inside srun), a longitude range

set -euo pipefail

echo "Started on: $(date '+%Y-%m-%d_%H-%M-%S')"
echo "Hostname: $(hostname)"
echo "Working directory: $PWD"   # Must be the project root (for renv and the relative paths)
[[ -f renv.lock ]] || { echo "run from the project root (cd ~/GitHub/geco-bern/DBEN_global)" >&2; exit 1; }

if [[ $# -eq 2 ]]; then
  lon_min=$1; lon_max=$2
elif [[ -n ${SLURM_ARRAY_TASK_ID:-} ]]; then
  # chunk i of n covers [-180 + (i-1)*360/n, -180 + i*360/n]; band centres are at x.25/x.75,
  # so they never fall on chunk boundaries that are multiples of 0.5 deg
  n=${N_CHUNKS:-36}; i=$SLURM_ARRAY_TASK_ID
  (( i >= 1 && i <= n )) || { echo "array task ${i} outside 1-${n}" >&2; exit 1; }
  read -r lon_min lon_max < <(awk -v i="$i" -v n="$n" 'BEGIN{w=360/n; print -180+(i-1)*w, -180+i*w}')
else
  echo "give <lon_min> <lon_max> as arguments or run as SLURM array job" >&2; exit 1
fi
echo "Longitude range: ${lon_min} to ${lon_max}"

source analysis/load_modules_ubelix.sh

Rscript analysis/01_prepare_drivers.R "$lon_min" "$lon_max"

echo "Finished on: $(date '+%Y-%m-%d_%H-%M-%S')"
