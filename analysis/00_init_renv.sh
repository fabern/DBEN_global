#! /usr/bin/bash -l
#SBATCH --job-name="DBEN_initialize_renv"
#SBATCH --time=0-01:00:00
#SBATCH --account=invest
#SBATCH --qos=job_icpu-stocker
#SBATCH --ntasks=1             # nr of tasks (processes), used for MPI jobs that may run distributed on multiple compute nodes
#SBATCH --cpus-per-task=10     # nr of threads, used for shared memory jobs that run locally on a single compute node (default: 1)
#SBATCH --mem-per-cpu=2G
#SBATCH --mail-user=fabian.bernhard@unibe.ch
#SBATCH --mail-type=fail       # when do you want to get notified: none, all, begin, end, fail, requeue, array_tasks
#SBATCH --output=analysis/logs/log-slurm-00_init_renv-%x_%j.out        # --output relative to working directory (takes into account --chdir)

# HOWTO: run this as on UBELIX: ssh ubelix; cd ~/GitHub/geco-bern/DBEN_global; sbatch analysis/00_init_renv.sh

set -euo pipefail

echo "Started on: $(date '+%Y-%m-%d_%H-%M-%S')"
echo "Hostname: $(hostname)"
echo "Working directory: $PWD"   # Is most likely the HOME directory. Allows to check in the log.

if [[ -n "${SLURM_JOB_ID:-}" ]]; then
    # System libraries needed to compile packages in renv.lock (notes in that file)
    #      NOTE: for manual checking: ssh ubelix; cd ~/GitHub/geco-bern/DBEN_global; srun --cpus-per-task=10 --qos=job_icpu-stocker --account=invest --pty bash -i
    source analysis/load_modules_ubelix.sh
    Rscript -e 'source("renv/activate.R"); renv::status()'
else
    echo "SLURM_JOB_ID is unset; skipping the R module load."
fi

## Run the R scripts

echo "Initialize renv(): $(date '+%Y-%m-%d_%H-%M-%S')"
Rscript -e 'source("renv/activate.R"); renv::status(); renv::restore()'
# renv installs nothing if one package fails (e.g. a GitHub download without GITHUB_PAT): check that the packages
# of the pipeline load (here, on a compute node: the packages are built with -march=native, see analysis/main.sh)
Rscript -e 'p <- c("rsofun", "tidyverse", "here", "RNetCDF", "ggplot2", "patchwork", "rFIA", "sf")
            ok <- vapply(p, requireNamespace, logical(1), quietly = TRUE)
            if (!all(ok)) stop("not in the renv library: ", paste(p[!ok], collapse = " "))
            cat("renv library complete:", .libPaths()[1], "\n")'

echo "Finished initializing renv(): $(date '+%Y-%m-%d_%H-%M-%S')"
