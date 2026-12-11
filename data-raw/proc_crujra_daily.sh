#!/bin/bash
#SBATCH --job-name=proc_crujra_daily
#SBATCH --array=1901-2025%10   # %10: at most 10 tasks at once
#SBATCH --time=01:00:00
#SBATCH --account=invest
#SBATCH --qos=job_icpu-stocker
#SBATCH --cpus-per-task=8
#SBATCH --mem-per-cpu=4G
#SBATCH --output=data-raw/proc_crujra_daily_logs/%x_%A_%a.out

# Aggregate the 6-hourly GCB2026 forcing (CRUJRA + tswrf) of one year to the daily forcing
# BiomeEP needs: temp, tmax, rain, patm, ppfd, wind, vpd, vpd_day (co2 is added later in R).
# See README.md, section "Plan: daily BiomeEP forcing from GCB2026 CRUJRA".
# vpd is the 24-hour mean of the 6-hourly VPD; vpd_day the daytime mean, weighted by radiation: tmp, spfh and pres
# are values at the time stamps (00, 06, 12, 18 UTC), tswrf is the mean of the following 6 hours, so each tswrf is
# paired with the mean VPD at the start and the end of its interval: vpd_day = sum(tswrf * (vpd(t) + vpd(t + 6 h)) / 2)
# / sum(tswrf) over the four intervals of the day (the 24-hour mean where the day has no light). Validated: Against the
# daytime VPD of FluxDataKit towers (VPD_DAY_F_MDS, year 2010), vpd_day is 1.0-1.3x (median ~1.1), vpd 0.7-1.3x.
#
# Output: one file per year, ${OUT_DIR}/crujra_daily.<year>.nc, with all 8 variables, chunked
# per longitude column (time/365,lat/360,lon/1), so that map2tidy can read one longitude band
# without decompressing the whole globe (0.1 s instead of 1 s per band, variable and year).
#
# Usage:  cd ~/GitHub/geco-bern/DBEN_global; sbatch data-raw/proc_crujra_daily.sh          # all years 1901-2025 as SLURM array
#         sbatch --array=1950 data-raw/proc_crujra_daily.sh
#         bash data-raw/proc_crujra_daily.sh 2000      # one year, interactively
# Env:    IN_DIR, OUT_DIR override the default directories; FORCE=1 recomputes existing outputs.
#         Default OUT_DIR: crujra3_daily_BiomeEP_for_DBEN_v2 (with vpd_day; crujra3_daily_BiomeEP_for_DBEN: without).

set -euo pipefail

year=${1:-${SLURM_ARRAY_TASK_ID:?"give a year as argument or run as SLURM array job"}}
in_dir=${IN_DIR:-/storage/capacity/occr_geco/data_2/archive_restricted/GCB2026_inputs}
out_dir=${OUT_DIR:-${in_dir}/crujra3_daily_BiomeEP_for_DBEN_v2}
out_file=${out_dir}/crujra_daily.${year}.nc

type module &>/dev/null || source /etc/profile.d/z00-lmod.sh
module purge
module load CDO   # tested with CDO/2.4.4-gompi-2024a; also provides nccopy (netCDF/4.9.2)

# Skip years that are already done (makes re-submitting failed array tasks cheap)
if [[ -z ${FORCE:-} && -s $out_file ]]; then
  echo "${year}: ${out_file} exists, skipping (FORCE=1 to recompute)"; exit 0
fi

# Inputs, decompressed to node-local scratch (never gunzip in place in the archive)
declare -A src=([tswrf]=${in_dir}/Radiation/Processed/tswrf_v15_${year}.nc.gz)
for v in tmp tmax pre pres spfh ugrd vgrd; do
  src[$v]=${in_dir}/crujra3/crujra.v4.10.5d.${v}.${year}.365d.noc.nc.gz
done
for f in "${src[@]}"; do [[ -r $f ]] || { echo "missing input: $f" >&2; exit 1; }; done

mkdir -p "$out_dir"
tmp=$(mktemp -d "${TMPDIR:-/tmp}/crujra_${year}_XXXXXX")
part=${out_dir}/.crujra_daily.${year}.nc.part
trap 'rm -rf "$tmp" "$part"' EXIT

# Run commands in parallel; wait_all fails if any of them failed
pids=()
wait_all() { local p; for p in "${pids[@]}"; do wait "$p"; done; pids=(); }

for v in "${!src[@]}"; do
  zcat "${src[$v]}" > "${tmp}/${v}.nc" & pids+=($!)
done
wait_all

# daily <name> <units> <CF standard_name> <long_name> <cdo operators ...> <input files ...>
# writes ${tmp}/daily_<name>.nc (uncompressed; compression happens once, in nccopy below)
daily() {
  local v=$1 units=$2 std_name=$3 long_name=$4; shift 4
  cdo -O -s -f nc4 -b F32  -setattribute,"${v}@units=${units}","${v}@standard_name=${std_name}","${v}@long_name=${long_name}"  "$@" "${tmp}/daily_${v}.nc"
}

t=$tmp
daily temp degC          air_temperature       "daily mean air temperature at 2m" \
  -setname,temp -subc,273.15 -daymean "$t/tmp.nc"  & pids+=($!)
daily tmax degC          air_temperature       "daily maximum air temperature at 2m" \
  -setname,tmax -subc,273.15 -daymax  "$t/tmax.nc" & pids+=($!)
daily rain "mm s-1"      precipitation_flux    "daily mean precipitation rate (daily sum / 86400)" \
  -setname,rain -divc,86400  -daysum  "$t/pre.nc"  & pids+=($!)
daily patm Pa            surface_air_pressure  "daily mean surface air pressure" \
  -setname,patm              -daymean "$t/pres.nc" & pids+=($!)
daily ppfd "mol m-2 s-1" surface_downwelling_photosynthetic_photon_flux_in_air \
                         "daily mean PPFD (daily mean tswrf x 2.04e-6 mol/J)" \
  -setname,ppfd -mulc,2.04e-6 -daymean "$t/tswrf.nc" & pids+=($!)
daily wind "m s-1"       wind_speed            "daily mean wind speed (of 6-hourly sqrt(u2+v2))" \
  -daymean -expr,'wind=sqrt(ugrd*ugrd+vgrd*vgrd)' -merge "$t/ugrd.nc" "$t/vgrd.nc" & pids+=($!)
# vpd per 6-hourly step: e from spfh and pres, esat with the Magnus formula used in rsofun/ingestr
cdo -O -s -f nc4 -b F32 \
  -expr,'_tc=tmp-273.15; _e=spfh*pres/(0.622+0.378*spfh); vpd=611.0*exp(17.27*_tc/(_tc+237.3))-_e; vpd=(vpd<0)?0:vpd' \
  -merge "$t/tmp.nc" "$t/spfh.nc" "$t/pres.nc" "$t/vpd6.nc" & pids+=($!)
wait_all
rm -f "${tmp}"/{tmp,tmax,pre,pres,spfh,ugrd,vgrd}.nc   # free local disk

# vpd of the next step (t + 6 h), labelled t: the VPD at the end of the interval of tswrf(t); the last step of the
# year keeps its own value
cdo -O -s -f nc4 -b F32 -setname,vpdn -mergetime -selyear,"${year}" -shifttime,-6hour "$t/vpd6.nc" \
  -seltimestep,-1 "$t/vpd6.nc" "$t/vpdn.nc"
daily vpd Pa             water_vapor_saturation_deficit_in_air "daily mean vapour pressure deficit (of 6-hourly values)" \
  -daymean "$t/vpd6.nc" & pids+=($!)
cdo -O -s -f nc4 -b F32 -daysum -expr,'num=tswrf*(vpd+vpdn)*0.5; den=tswrf' \
  -merge "$t/tswrf.nc" "$t/vpd6.nc" "$t/vpdn.nc" "$t/vpd_day_parts.nc" & pids+=($!)
wait_all
daily vpd_day Pa         water_vapor_saturation_deficit_in_air \
                         "daytime mean vapour pressure deficit (6-hourly values weighted by tswrf of their intervals)" \
  -expr,'vpd_day=(den>0.001)?num/den:vpd' -merge "$t/vpd_day_parts.nc" "$t/daily_vpd.nc"
rm -f "${tmp}"/{tswrf,vpd6,vpdn,vpd_day_parts}.nc   # free local disk before merging

# Merge the 8 variables into one file and rechunk per longitude column (compressed, written
# via a .part file, so incomplete files are never left behind)
cdo -O -s -f nc4 -merge "${tmp}"/daily_{temp,tmax,rain,patm,ppfd,wind,vpd,vpd_day}.nc "${tmp}/merged.nc"
nccopy -d4 -s -c time/365,lat/360,lon/1 "${tmp}/merged.nc" "$part"
mv "$part" "$out_file"

echo "${year}: wrote ${out_file}"
