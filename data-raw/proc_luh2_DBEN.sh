#!/bin/bash
#SBATCH --job-name=proc_luh2_DBEN
#SBATCH --time=02:00:00
#SBATCH --account=invest
#SBATCH --qos=job_icpu-stocker
#SBATCH --cpus-per-task=1
#SBATCH --mem-per-cpu=8G
#SBATCH --output=data-raw/proc_luh2_DBEN_%j.out

# Aggregates the LUH2-GCB2026 land-use states and transitions (0.25 deg, 850-2026) to the three land units
# (LU) of the D-BEN D2 simulation on the 0.5 deg grid (see analysis/02_run_simulations.R):
#   primary   = primf                 (primary forest)
#   secondary = secdf                 (secondary forest)
#   nonforest = everything else       (primn, secdn, urban, crops, pastr, range; no trees in BiomeEP)
# Output (fractions of the land area of the 0.5 deg cell, chunked per longitude column):
#   ${OUT_DIR}/LUH2_DBEN_states_0.5deg_<Y0>-<Y1>.nc        p, s: primary, secondary forest fraction at year Y;
#                                                         land: land fraction of the 0.5 deg cell
#   ${OUT_DIR}/LUH2_DBEN_transitions_0.5deg_<Y0>-<Y1-1>.nc transitions from year Y to Y+1:
#                                                         p2s = primf_harv (harvested primary forest becomes secondary)
#                                                         s2s = secmf_harv + secyf_harv (secondary forest harvest)
#                                                         p2n, s2n = primf_to_*, secdf_to_* (to non-forest)
#                                                         n2s = *_to_secdf (non-forest to secondary forest)
# NOTE: the LUH2 time values are calendar years although the units say "years since 850-01-01", so CDO
#       reads them as year + 850: years are selected by timestep (year Y = timestep Y - 849) and the
#       time axis is reset.
#
# Usage:  cd ~/GitHub/geco-bern/DBEN_global; sbatch data-raw/proc_luh2_DBEN.sh      # ~5 min
#         bash data-raw/proc_luh2_DBEN.sh                                          # interactively
# Env:    IN_DIR, OUT_DIR, YEAR0 (default 1699, the initial state of a transient run starting in 1700), YEAR1 (2025)

set -euo pipefail

in_dir=${IN_DIR:-/storage/capacity/occr_geco/data_2/archive/LUH2-GCB2026_chini_2026/data}
out_dir=${OUT_DIR:-data/luh2_DBEN}
year0=${YEAR0:-1699}
year1=${YEAR1:-2025}
nyears=$(( year1 - year0 + 1 ))
out_states=${out_dir}/LUH2_DBEN_states_0.5deg_${year0}-${year1}.nc
out_trans=${out_dir}/LUH2_DBEN_transitions_0.5deg_${year0}-$(( year1 - 1 )).nc

echo "Started on: $(date '+%Y-%m-%d_%H-%M-%S')"
type module &>/dev/null || source /etc/profile.d/z00-lmod.sh
module purge
module load CDO      # also provides ncdump and nccopy
mkdir -p "$out_dir"
tmp=$(mktemp -d -p "$out_dir"); trap 'rm -rf "$tmp"' EXIT

# LUH2 categories and the sums of transitions between the three LUs
nonforest="primn secdn urban c3ann c4ann c3per c4per c3nfx pastr range"
targets="secdn urban c3ann c4ann c3per c4per c3nfx pastr range"   # non-forest states that can be created
sum_of() { local s; s=$(printf '%s+' "$@"); echo "${s%+}"; }
land=$(sum_of primf secdf $nonforest)
p2n=$(sum_of $(for x in $targets; do echo "primf_to_$x"; done))
s2n=$(sum_of $(for x in $targets; do echo "secdf_to_$x"; done))
n2s=$(sum_of $(for x in $nonforest; do echo "${x}_to_secdf"; done))
vars_states=$(echo primf secdf $nonforest | tr ' ' ',')
vars_trans=$(echo "primf_harv+secmf_harv+secyf_harv+${p2n}+${s2n}+${n2s}" | tr '+' ',')

# check that all variables exist
header_states=$(ncdump -h "$in_dir/states.nc"); header_trans=$(ncdump -h "$in_dir/transitions.nc")
for v in $(echo "$vars_states" | tr ',' ' '); do [[ $header_states == *"float ${v}("* ]] || { echo "missing $v in states.nc" >&2; exit 1; }; done
for v in $(echo "$vars_trans"  | tr ',' ' '); do [[ $header_trans  == *"float ${v}("* ]] || { echo "missing $v in transitions.nc" >&2; exit 1; }; done

ts0=$(( year0 - 849 ))   # timestep of year0 (time values are calendar years starting at 850)
taxis="-settaxis,${year0}-01-01,00:00:00,1year -setcalendar,365_day"

# 0.5 deg land fraction (ocean as 0) and LU fractions of the land, states of year0 to year1
echo "states $(date '+%H:%M:%S')"
cdo -L -f nc4 $taxis -gridboxmean,2,2 -setmisstoc,0 \
  -expr,"land=${land};p=primf;s=secdf" -selname,"$vars_states" -seltimestep,${ts0}/$(( ts0 + nyears - 1 )) \
  "$in_dir/states.nc" "$tmp/states_cell.nc"
# p, s: missing where the land fraction is 0 (only there: a forest fraction 0 stays 0)
cdo -L -f nc4 -div -selname,p,s "$tmp/states_cell.nc" -setctomiss,0 -selname,land "$tmp/states_cell.nc" "$tmp/frac.nc"
cdo -L -f nc4 \
  -setattribute,p@long_name="primary forest (LUH2 primf) as fraction of the land",s@long_name="secondary forest (LUH2 secdf) as fraction of the land",land@long_name="land fraction of the 0.5 deg cell as the sum of the LUH2 states" \
  -merge "$tmp/frac.nc" -selname,land "$tmp/states_cell.nc" "$tmp/states.nc"

# transitions from year Y to Y+1, year0 to year1-1, as fractions of the land
echo "transitions $(date '+%H:%M:%S')"
cdo -L -f nc4 $taxis -gridboxmean,2,2 -setmisstoc,0 \
  -expr,"p2s=primf_harv;s2s=secmf_harv+secyf_harv;p2n=${p2n};s2n=${s2n};n2s=${n2s}" \
  -selname,"$vars_trans" -seltimestep,${ts0}/$(( ts0 + nyears - 2 )) \
  "$in_dir/transitions.nc" "$tmp/trans_cell.nc"
cdo -L -f nc4 \
  -setattribute,p2s@long_name="primary to secondary forest by wood harvest of primary forest (primf_harv) as fraction of the land per year",s2s@long_name="secondary forest harvest (secmf_harv + secyf_harv) as fraction of the land per year",p2n@long_name="primary forest to non-forest (primf_to_*) as fraction of the land per year",s2n@long_name="secondary forest to non-forest (secdf_to_*) as fraction of the land per year",n2s@long_name="non-forest to secondary forest (*_to_secdf) as fraction of the land per year" \
  -div "$tmp/trans_cell.nc" -setctomiss,0 -selname,land -seltimestep,1 "$tmp/states_cell.nc" "$tmp/trans.nc"

# chunk per longitude column (one band of the drivers = one chunk), compressed
echo "chunking $(date '+%H:%M:%S')"
nccopy -d 4 -c "time/${nyears},lat/360,lon/1" "$tmp/states.nc" "$out_states"
nccopy -d 4 -c "time/$(( nyears - 1 )),lat/360,lon/1" "$tmp/trans.nc" "$out_trans"
ncdump -h "$out_trans" | sed -n '1,40p'   # (sed, not head: head would end ncdump with SIGPIPE under pipefail)
ls -la "$out_states" "$out_trans"
echo "Finished on: $(date '+%Y-%m-%d_%H-%M-%S')"
