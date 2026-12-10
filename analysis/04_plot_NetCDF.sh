#!/usr/bin/bash -l
#SBATCH --job-name=DBEN_04_plot_NetCDF
#SBATCH --time=0-01:00:00
#SBATCH --account=invest
#SBATCH --qos=job_icpu-stocker
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=1
#SBATCH --mem-per-cpu=4G       # one variable at a time: the selected years and ~160 MB blocks of longitudes
#SBATCH --mail-user=fabian.bernhard@unibe.ch
#SBATCH --mail-type=fail
#SBATCH --output=analysis/logs/log-slurm-04_plot_NetCDF-%x_%j.out

# Runs analysis/04_plot_NetCDF.R: maps of the global netCDF files of one run <run> = <out>_<commit> at selected years
# (data/outputs_biomeEP/NetCDF/<run>/BiomeEP_<out>_<variable>.nc, written by analysis/03_gather_outputs.R)
# to data/outputs_biomeEP/NetCDF_plots/<run>/
#
# Usage:  ssh ubelix; cd ~/GitHub/geco-bern/DBEN_global
#         sbatch analysis/04_plot_NetCDF.sh D1_bee0961                           # years 1901,1950,2000,2025, all variables
#         sbatch analysis/04_plot_NetCDF.sh D1_bee0961 1901,2025 cveg,lai,gpp
#         bash analysis/04_plot_NetCDF.sh D1_bee0961                             # interactively (inside srun)

set -euo pipefail

echo "Started on: $(date '+%Y-%m-%d_%H-%M-%S')"
echo "Hostname: $(hostname)"
echo "Working directory: $PWD"   # Must be the project root (for renv and the relative paths)
[[ -f renv.lock ]] || { echo "run from the project root (cd ~/GitHub/geco-bern/DBEN_global)" >&2; exit 1; }

sim=${1:-}
[[ -n "$sim" ]] || { echo "give the run as argument, e.g. D1_bee0961 (data/outputs_biomeEP/NetCDF/<run>/)" >&2; exit 1; }
echo "Run: ${sim}"

source analysis/load_modules_ubelix.sh

Rscript analysis/04_plot_NetCDF.R "$@"

echo "Finished on: $(date '+%Y-%m-%d_%H-%M-%S')"
