# Modules (UBELIX) needed to build and run the R packages in renv.lock.
# Source it, do not execute it:   source analysis/load_modules_ubelix.sh
# Used by analysis/00_init_renv.sh and analysis/01_prepare_drivers.sh, and for interactive work:
#   srun --cpus-per-task=10 --qos=job_icpu-stocker --account=invest --pty bash -i
#   cd ~/GitHub/geco-bern/DBEN_global; source analysis/load_modules_ubelix.sh; R
# Load them one per line: a single `module load a b c ...` under `set -e` fails silently
# (R ends up missing).
# Use the 2025a netCDF: the default netCDF (2024a) does not work together with R/4.5.1-gfbf-2025a.
# NOTE: packages compiled against other module versions (e.g. ncdf4 against netCDF/4.9.2) fail
#       to load; rebuild them with renv::install("<pkg>", rebuild = TRUE).

type module &>/dev/null || source /etc/profile.d/z00-lmod.sh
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
