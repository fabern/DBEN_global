#!/usr/bin/bash -l
#SBATCH --job-name=DBEN_05_benchmark_fia
#SBATCH --time=0-01:00:00      # ~30 s for the 3 states (rFIA), plus reading the D2 FIA exports
#SBATCH --account=invest
#SBATCH --qos=job_icpu-stocker
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=1
#SBATCH --mem-per-cpu=8G       # the FIA tables of one state at a time
#SBATCH --mail-user=fabian.bernhard@unibe.ch
#SBATCH --mail-type=fail
#SBATCH --output=analysis/logs/log-slurm-05_benchmark_fia-%x_%j.out

# Runs analysis/05_benchmark_fia.R: PFT carbon shares and mixed-forest area of a D2 run against the FIA inventories
# of the pilot states (data/validation/FIA/, data-raw/proc_FIA.R). The D2 run must have written the FIA exports
# (step 02 with SAVE_FIA=1, which analysis/main.sh sets for D2 when step 05 is run).
#
# Usage:  ssh ubelix; cd ~/GitHub/geco-bern/DBEN_global
#         sbatch analysis/05_benchmark_fia.sh D2_<commit>          # run D2_<commit>: exports in
#                                                                  # data/outputs_biomeEP/D2_<commit>/fia/, tables to
#                                                                  # data/outputs_biomeEP/D2_<commit>/fia_benchmark/
#         sbatch analysis/05_benchmark_fia.sh                      # FIA_MODEL_DIR, FIA_OUT_DIR as set (see the R script)
# Environment: FIA_YEAR, FIA_STATES, FIA_MIX_MIN (see analysis/05_benchmark_fia.R).

set -euo pipefail
echo "Started on: $(date '+%Y-%m-%d_%H-%M-%S')"
echo "Hostname: $(hostname)"
echo "Working directory: $PWD"   # Must be the project root (for renv and the relative paths)
[[ -f renv.lock ]] || { echo "run from the project root (cd ~/GitHub/geco-bern/DBEN_global)" >&2; exit 1; }
if [[ -n ${1:-} ]]; then
  export FIA_MODEL_DIR=data/outputs_biomeEP/$1/fia
  export FIA_OUT_DIR=data/outputs_biomeEP/$1/fia_benchmark
fi
echo "Run: ${1:-<FIA_MODEL_DIR>}; FIA exports: ${FIA_MODEL_DIR:-default}; tables to: ${FIA_OUT_DIR:-default}"
source analysis/load_modules_ubelix.sh
Rscript analysis/05_benchmark_fia.R
echo "Finished on: $(date '+%Y-%m-%d_%H-%M-%S')"
