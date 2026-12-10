#!/usr/bin/bash -l
#SBATCH --job-name=DBEN_03_gather_outputs
#SBATCH --time=0-02:00:00      # ~1 s per band of ~100 cells, i.e. ~15 min for 720 bands
#SBATCH --account=invest
#SBATCH --qos=job_icpu-stocker
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=1
#SBATCH --mem-per-cpu=4G       # one band at a time: ~1.2 GB for 100 cells per band
#SBATCH --mail-user=fabian.bernhard@unibe.ch
#SBATCH --mail-type=fail
#SBATCH --output=analysis/logs/log-slurm-03_gather_outputs-%x_%j.out

# Runs analysis/03_gather_outputs.R: merges the D-BEN outputs per longitude band of one run <run> = <out>_<commit>
# (data/outputs_biomeEP/<run>/DBEN-output_biomeEP_<out>_LON_*.rds, written by analysis/02_run_simulations.R)
# into one global netCDF file per variable: data/outputs_biomeEP/NetCDF/<run>/BiomeEP_<out>_<variable>.nc
# <out>: the D-BEN simulation (D1, D3, D2, D2_<year>; step 02 run D1D3 writes D1 and D3)
#
# Usage:  ssh ubelix; cd ~/GitHub/geco-bern/DBEN_global
#         sbatch analysis/03_gather_outputs.sh D1_bee0961
#         bash analysis/03_gather_outputs.sh D1_bee0961      # interactively (inside srun)

set -euo pipefail

echo "Started on: $(date '+%Y-%m-%d_%H-%M-%S')"
echo "Hostname: $(hostname)"
echo "Working directory: $PWD"   # Must be the project root (for renv and the relative paths)
[[ -f renv.lock ]] || { echo "run from the project root (cd ~/GitHub/geco-bern/DBEN_global)" >&2; exit 1; }

sim=${1:-}
[[ -n "$sim" ]] || { echo "give the run as argument, e.g. D1_bee0961 (data/outputs_biomeEP/<run>/)" >&2; exit 1; }
echo "Run: ${sim}"

source analysis/load_modules_ubelix.sh

Rscript analysis/03_gather_outputs.R "$sim"

echo "Finished on: $(date '+%Y-%m-%d_%H-%M-%S')"
