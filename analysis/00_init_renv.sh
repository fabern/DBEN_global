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
    # System libraries needed to compile packages in renv.lock. Load them one per line:
    # a single `module load a b c ...` with this set fails silently (R ends up missing).
    # Use the 2025a netCDF: the default netCDF (2024a) does not work together with R/4.5.1-gfbf-2025a.
    #      NOTE: for manual checking: ssh ubelix; cd ~/GitHub/geco-bern/DBEN_global; srun --cpus-per-task=10 --qos=job_icpu-stocker --account=invest --pty bash -i
    module purge
    module load R/4.5.1-gfbf-2025a
    module load NLopt/2.10.0-GCCcore-14.2.0     # nloptr (rsofun)
    module load CMake/3.31.3-GCCcore-14.2.0     # nloptr, s2
    module load UDUNITS/2.2.28-GCCcore-14.2.0   # units, RNetCDF
    module load PROJ/9.6.2-GCCcore-14.2.0       # sf, terra
    module load GEOS/3.13.1-GCC-14.2.0          # sf, terra
    module load netCDF/4.9.3-gompi-2025a        # ncdf4, RNetCDF
    module load GDAL/3.11.1-foss-2025a          # sf, terra
    module load cURL/8.11.1-GCCcore-14.2.0      # curl
    module load libxml2/2.13.4-GCCcore-14.2.0   # xml2
    module load libarchive/3.7.7-GCCcore-14.2.0
    module load ICU/76.1-GCCcore-14.2.0         # stringi
    Rscript -e 'source("renv/activate.R"); renv::status()'
else
    echo "SLURM_JOB_ID is unset; skipping the R module load."
fi

## Run the R scripts

echo "Initialize renv(): $(date '+%Y-%m-%d_%H-%M-%S')"
Rscript -e 'source("renv/activate.R"); renv::status(); renv::restore()'

echo "Finished initializing renv(): $(date '+%Y-%m-%d_%H-%M-%S')"
