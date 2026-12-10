#!/usr/bin/bash -l
#SBATCH --job-name=DBEN_02a_testrun_transect
#SBATCH --time=0-01:00:00      # 25 cells of D1, ~30-60 s each: a few minutes on 13 cores
#SBATCH --account=invest
#SBATCH --qos=job_icpu-stocker
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=13     # 25 cells in two rounds (R/lapply_pinned.R)
#SBATCH --mem-per-cpu=2G
#SBATCH --mail-user=fabian.bernhard@unibe.ch
#SBATCH --mail-type=fail
#SBATCH --output=analysis/logs/log-slurm-02a_testrun_transect-%x_%j.out

# Runs analysis/02a_testrun_transect.R: test run of the current setup (R/params_biomeEP.R, rsofun of renv.lock)
# on a transect of 25 cells, with tables and figures in data/outputs_biomeEP/transect/<run ID>/: the next run ID
# <NNN>_<commit>, compared with the previous run (log the run in R/params_biomeEP.R).
#
# Usage:  ssh ubelix; cd ~/GitHub/geco-bern/DBEN_global
#         sbatch analysis/02a_testrun_transect.sh [--ref <run>]     # --ref: compare with another run ("none": none)
#         bash analysis/02a_testrun_transect.sh [--ref <run>]       # interactively (inside srun)
#         bash analysis/02a_testrun_transect.sh --summary-only <run>   # redo the tables and figures of a run
#         DIR_DRIVERS=data/drivers_biomeEP_v0.1/D1 bash analysis/02a_testrun_transect.sh   # other drivers

set -euo pipefail

echo "Started on: $(date '+%Y-%m-%d_%H-%M-%S')"
echo "Hostname: $(hostname)"
[[ -f renv.lock ]] || { echo "run from the project root (cd ~/GitHub/geco-bern/DBEN_global)" >&2; exit 1; }

source analysis/load_modules_ubelix.sh

Rscript analysis/02a_testrun_transect.R "$@"

echo "Finished on: $(date '+%Y-%m-%d_%H-%M-%S')"
