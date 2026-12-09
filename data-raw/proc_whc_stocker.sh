#!/bin/bash
#SBATCH --job-name=proc_whc_stocker
#SBATCH --time=00:15:00
#SBATCH --account=invest
#SBATCH --qos=job_icpu-stocker
#SBATCH --cpus-per-task=1
#SBATCH --mem-per-cpu=8G
#SBATCH --output=data-raw/proc_whc_stocker_%j.out

# Aggregates the rooting zone water storage capacity of Stocker et al. (2023, Nat. Geosci. 16, 250-256,
# https://doi.org/10.1038/s41561-023-01125-2) from 0.05 deg to the 0.5 deg grid of the BiomeEP drivers
# (the CRUJRA grid of data-raw/proc_crujra_daily.sh: 720 x 360, centres -179.75..179.75, -89.75..89.75).
# Input: cwdx80_forcing.nc and zroot_cwdx80_forcing.nc, the versions used as P-model forcing (whc) in
# grsofun; 0.05 deg, 56 S to 83.65 N, missing over water, ice and where no estimate exists.
# Each 0.5 deg cell holds 10 x 10 cells of 0.05 deg (both grids start at 180 W and 56 S); statistics are
# over the cells of these with a value (gridbox*: missing values ignored, all missing gives missing).
# Output, ${OUT_DIR}/whc_stocker2023_0.5deg.nc, chunked per longitude column like the drivers:
#   whc        mean of cwdx80_forcing (mm)
#   whc_median median of cwdx80_forcing (mm): robust to the few extreme values (up to 33 000 mm)
#   zroot      median of zroot_cwdx80_forcing (mm): the mean is dominated by values of up to 765 m
#   frac_valid fraction of the 100 cells of 0.05 deg with a value (0 over the ocean, missing outside 56 S-84 N)
# Cells without a value (no land, Antarctica, north of 84 N, gaps) are missing: fill them where used.
#
# Usage:  cd ~/GitHub/geco-bern/DBEN_global; sbatch data-raw/proc_whc_stocker.sh   # < 1 min
#         bash data-raw/proc_whc_stocker.sh                                       # interactively
# Env:    IN_DIR, OUT_DIR

set -euo pipefail

in_dir=${IN_DIR:-/storage/capacity/occr_geco/data/archive/whc_stocker_2023/data}
out_dir=${OUT_DIR:-data/whc_stocker_2023}
out_file=${out_dir}/whc_stocker2023_0.5deg.nc
file_whc=${in_dir}/cwdx80_forcing.nc
file_zroot=${in_dir}/zroot_cwdx80_forcing.nc

echo "Started on: $(date '+%Y-%m-%d_%H-%M-%S')"
type module &>/dev/null || source /etc/profile.d/z00-lmod.sh
module purge
module load CDO      # also provides ncdump and nccopy
for f in "$file_whc" "$file_zroot"; do [[ -r $f ]] || { echo "missing input: $f" >&2; exit 1; }; done
mkdir -p "$out_dir"
tmp=$(mktemp -d -p "$out_dir"); trap 'rm -rf "$tmp"' EXIT

# Check that the input grid is the expected one (the 10 x 10 boxes rely on it)
griddes=$(cdo -s griddes "$file_whc")
for s in "xsize     = 7200" "ysize     = 2793" "xfirst    = -179.975" "yfirst    = -55.975" "xinc      = 0.05" "yinc      = 0.05"; do
  [[ $griddes == *"$s"* ]] || { echo "unexpected grid of $file_whc (no '$s'):" >&2; echo "$griddes" >&2; exit 1; }
done
[[ $(cdo -s griddes "$file_zroot") == "$griddes" ]] || { echo "grids of $file_whc and $file_zroot differ" >&2; exit 1; }

# 0.5 deg grid of the boxes: 2793 rows of 0.05 deg from 56 S give 279 full boxes up to 83.5 N and a partial
# one (83.5-83.65 N), whose centre gridbox* puts at 83.575 N; setgrid moves it to the cell centre 83.75 N
cat > "$tmp/grid_boxes.txt" <<EOF
gridtype = lonlat
xsize    = 720
ysize    = 280
xfirst   = -179.75
xinc     = 0.5
yfirst   = -55.75
yinc     = 0.5
EOF
# global 0.5 deg grid of the drivers (south to north as crujra_daily.<year>.nc)
cat > "$tmp/grid_global.txt" <<EOF
gridtype = lonlat
xsize    = 720
ysize    = 360
xfirst   = -179.75
xinc     = 0.5
yfirst   = -89.75
yinc     = 0.5
EOF

# box <name> <units> <long_name> <cdo operators ...> <input file>: 10 x 10 box statistic on the global grid
# (no commas in long_name: setattribute splits at them)
# (remapcon between cells with identical bounds copies the values, missing outside 56 S-84 N)
box() {
  local v=$1 units=$2 long_name=$3; shift 3
  cdo -L -s -f nc4 -b F32 -setattribute,"${v}@units=${units}","${v}@long_name=${long_name}" \
    -remapcon,"$tmp/grid_global.txt" -setgrid,"$tmp/grid_boxes.txt" "$@" "$tmp/${v}.nc"
}
echo "aggregating $(date '+%H:%M:%S')"
box whc mm "rooting zone water storage capacity: mean of Stocker et al. 2023 cwdx80_forcing (0.05 deg)" \
  -setname,whc -gridboxmean,10,10 "$file_whc"
box whc_median mm "rooting zone water storage capacity: median of Stocker et al. 2023 cwdx80_forcing (0.05 deg)" \
  -setname,whc_median -gridboxmedian,10,10 "$file_whc"
box zroot mm "rooting depth: median of Stocker et al. 2023 zroot_cwdx80_forcing (0.05 deg)" \
  -setname,zroot -gridboxmedian,10,10 "$file_zroot"
box frac_valid 1 "fraction of the 0.05 deg cells with a value of cwdx80_forcing" \
  -gridboxmean,10,10 -setmisstoc,0 -expr,"frac_valid=(cwdx80_forcing>-1e30)?1:0" "$file_whc"

# merge, chunk per longitude column (one band of the drivers = one chunk), compressed
echo "merging $(date '+%H:%M:%S')"
cdo -s -f nc4 -setattribute,source="Stocker et al. 2023 (${in_dir}) aggregated by DBEN_global/data-raw/proc_whc_stocker.sh" \
  -merge "$tmp"/{whc,whc_median,zroot,frac_valid}.nc "$tmp/merged.nc"
nccopy -d 4 -c "lat/360,lon/1" "$tmp/merged.nc" "$out_file"

ncdump -h "$out_file" | sed -n '1,40p'   # (sed, not head: head would end ncdump with SIGPIPE under pipefail)
cdo -s infon "$out_file"
ls -la "$out_file"
echo "Finished on: $(date '+%Y-%m-%d_%H-%M-%S')"
