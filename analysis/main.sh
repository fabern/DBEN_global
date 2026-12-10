#!/usr/bin/bash
# Runs the D-BEN workflow on UBELIX as a chain of SLURM jobs and reports the timing of each step:
#   01  analysis/01_prepare_drivers.sh  array over longitude chunks: tidy climate and drivers of all
#                                       simulations in settings$simulations of analysis/01_prepare_drivers.R
#   02  analysis/02_run_simulations.sh  per simulation, array over the same chunks: task i starts as soon
#                                       as task i of step 01 has succeeded (aftercorr)
#   03  analysis/03_gather_outputs.sh   per D-BEN simulation of the run (D1D3: D1 and D3), once all tasks of
#                                       its step 02 have succeeded
#   timing                              once all jobs have ended (also when some failed), writes
#                                       analysis/logs/timing-main_<date>.txt
# The outputs of a run are named by the git commit of this project at submission (R/run_name.R), e.g.
# data/outputs_biomeEP/D1_bee0961/ and data/outputs_biomeEP/NetCDF/D1_bee0961/: step 02 needs a clean working
# tree (commit first), and the project must stay at that commit until the run has ended (step 02 checks it).
# A job whose dependency failed is cancelled (--kill-on-invalid-dep), so nothing stays pending forever;
# resubmit the failed array tasks (e.g. sbatch --array=7 analysis/02_run_simulations.sh D1) and then the
# remaining steps (STEPS="03" bash analysis/main.sh D1), at the same commit.
# main.sh only submits (takes seconds): run it with bash on the login node, not with sbatch.
#
# Usage:  ssh ubelix; cd ~/GitHub/geco-bern/DBEN_global
#         bash analysis/main.sh D1                     # steps 01, 02 and 03 for D1
#         bash analysis/main.sh D1D3 D2                # step 01 once, steps 02 and 03 per simulation
# Simulations (see analysis/02_run_simulations.R): D1, D1D3 (D1 and D3 in one run), D2, D2_<year> (e.g. D2_1901).
#         STEPS="02 03" bash analysis/main.sh D1       # drivers exist already: skip step 01
#         DRY_RUN=1 bash analysis/main.sh D1           # only print the sbatch commands
#         bash analysis/main.sh report analysis/logs/main_<date>.jobs   # timing so far, at any time
# Environment: STEPS (default "01 02 03"), N_CHUNKS (default 36, same for steps 01 and 02),
#              DRY_RUN=1, RUN_COMMIT (only step 03: gather the run of this commit instead of the current one),
#              and for step 02 OVERWRITE=1, SAVE_RAW=1 (see analysis/02_run_simulations.R).

set -euo pipefail
shopt -s inherit_errexit   # also stop on errors inside $(...), e.g. a failed sbatch in submit()

[[ -f renv.lock ]] || { echo "run from the project root (cd ~/GitHub/geco-bern/DBEN_global)" >&2; exit 1; }

# Timing report from sacct for the jobs listed in a .jobs file: per step the number of tasks and their
# states, first start, last end, wall time (first start to last end), summed task time and CPU hours.
report() {
  local jobs_file=$1
  [[ -f "$jobs_file" ]] || { echo "no such file: $jobs_file" >&2; exit 1; }
  local submitted; submitted=$(awk '$1 == "submitted" {print $2}' "$jobs_file")
  echo "D-BEN main.sh timing, report of $(date '+%Y-%m-%d %H:%M') for ${jobs_file}"
  grep '^#' "$jobs_file" || true
  while read -r tag label id; do
    [[ $tag == job ]] || continue
    SLURM_TIME_FORMAT=%s sacct -X -n -P -j "$id" --format=JobID,State,Start,End,ElapsedRaw,AllocCPUS |
      sed "s/^/${label}|/"
  done < "$jobs_file" | awk -F'|' -v submitted="$submitted" '
    function hms(s) { return s < 0 ? "-" : sprintf("%d:%02d:%02d", int(s / 3600), int(s % 3600 / 60), s % 60) }
    function ts(t)  { return t == "" ? "-" : strftime("%Y-%m-%d %H:%M", t) }
    {
      L = $1; if (!(L in n)) order[++nl] = L
      n[L]++; split($3, s, " "); state[L, s[1]]++
      if ($4 ~ /^[0-9]+$/ && (start[L] == "" || $4 < start[L])) start[L] = $4
      if ($5 ~ /^[0-9]+$/ && $5 > end[L]) end[L] = $5
      task[L] += $6; cpuh[L] += $6 * $7 / 3600
    }
    END {
      fmt = "%-26s %6s  %-24s %-16s %-16s %10s %12s %9s\n"
      printf "\n" fmt, "step", "tasks", "states", "first start", "last end", "wall", "sum of tasks", "CPU-h"
      for (i = 1; i <= nl; i++) {
        L = order[i]; states = ""
        for (k in state) { split(k, p, SUBSEP); if (p[1] == L) states = states p[2] ":" state[k] " " }
        wall = (start[L] != "" && end[L] != "") ? hms(end[L] - start[L]) : "-"
        printf fmt, L, n[L], states, ts(start[L]), ts(end[L]), wall, hms(task[L]), sprintf("%.1f", cpuh[L])
        if (start[L] != "" && (first == "" || start[L] < first)) first = start[L]
        if (end[L] > last) last = end[L]
        total_cpuh += cpuh[L]
      }
      printf "\nsubmitted:   %s\n", ts(submitted)
      if (first != "") printf "first start: %s (queued %s)\n", ts(first), hms(first - submitted)
      if (last  != "") printf "last end:    %s (%s after submission, %s after first start)\n", ts(last), hms(last - submitted), hms(last - first)
      printf "CPU hours:   %.1f\n", total_cpuh
    }'
}

if [[ ${1:-} == report ]]; then
  report "${2:?give the .jobs file written by analysis/main.sh}"
  exit 0
fi

# Submit the chain ----
(( $# >= 1 )) || { echo "give the simulations as arguments, e.g.: bash analysis/main.sh D1" >&2; exit 1; }
sims=("$@")
for sim in "${sims[@]}"; do
  [[ $sim =~ ^(D1|D1D3|D2|D2_[0-9]{4})$ ]] ||
    { echo "unknown simulation ${sim}: D1, D1D3 (D1 and D3 in one run), D2 or D2_<year>" >&2; exit 1; }
done
# D-BEN simulations whose outputs a run writes (and step 03 gathers)
outputs_of() { if [[ $1 == D1D3 ]]; then echo D1 D3; else echo "$1"; fi; }
STEPS=${STEPS:-01 02 03}
N_CHUNKS=${N_CHUNKS:-36}
DRY_RUN=${DRY_RUN:-0}
has_step() { [[ " $STEPS " == *" $1 "* ]]; }
# commit of the run (folders <out>_<commit>), fixed at submission
commit=${RUN_COMMIT:-$(git describe --always --dirty --abbrev=7 --exclude '*')}
if has_step 02; then
  [[ $commit == "$(git describe --always --dirty --abbrev=7 --exclude '*')" ]] ||
    { echo "RUN_COMMIT=${commit} is not the current commit: step 02 runs the current one" >&2; exit 1; }
  [[ $commit != *-dirty || $DRY_RUN == 1 ]] ||
    { echo "uncommitted changes (git status): commit them first, the outputs of a run are named by its commit" >&2; exit 1; }
fi

stamp=$(date '+%Y-%m-%d_%H-%M-%S')
mkdir -p analysis/logs
jobs_file=analysis/logs/main_${stamp}.jobs
[[ $DRY_RUN == 1 ]] && jobs_file=$(mktemp)
{
  echo "submitted $(date +%s) ${stamp}"
  echo "# simulations: ${sims[*]}; steps: ${STEPS}; N_CHUNKS: ${N_CHUNKS}; commit of the run: ${commit}"
} > "$jobs_file"

# submit <label> <sbatch options and script>: records the job id in the .jobs file and prints it
submit() {
  local label=$1; shift
  local id
  if [[ $DRY_RUN == 1 ]]; then
    echo "sbatch --parsable --kill-on-invalid-dep=yes $*" >&2
    id="<${label}>"
  else
    id=$(sbatch --parsable --kill-on-invalid-dep=yes "$@") ||
      { echo "sbatch failed for ${label}; jobs submitted so far are listed in ${jobs_file}" >&2; exit 1; }
    id=${id%%;*}
  fi
  echo "job ${label} ${id}" >> "$jobs_file"
  echo "submitted ${label}: job ${id}" >&2
  echo "$id"
}

id01=""
if has_step 01; then
  id01=$(submit 01_prepare_drivers --array=1-"${N_CHUNKS}"%10 --export=ALL,N_CHUNKS="${N_CHUNKS}" \
    analysis/01_prepare_drivers.sh)
fi

for sim in "${sims[@]}"; do
  id02=""
  if has_step 02; then
    dep=(); [[ -n $id01 ]] && dep=(--dependency=aftercorr:"${id01}")
    id02=$(submit "02_run_simulations_${sim}" "${dep[@]}" --array=1-"${N_CHUNKS}"%10 \
      --export=ALL,N_CHUNKS="${N_CHUNKS}",RUN_COMMIT="${commit}" analysis/02_run_simulations.sh "$sim")
  fi
  if has_step 03; then
    prev=${id02:-$id01}
    dep=(); [[ -n $prev ]] && dep=(--dependency=afterok:"${prev}")
    for out in $(outputs_of "$sim"); do
      submit "03_gather_outputs_${out}" "${dep[@]}" analysis/03_gather_outputs.sh "${out}_${commit}" > /dev/null
    done
  fi
done

ids=$(awk '$1 == "job" {print $3}' "$jobs_file" | paste -sd:)
[[ -n $ids ]] || { echo "no steps submitted (STEPS=${STEPS})" >&2; exit 1; }

# Timing report once everything has ended
timing_file=analysis/logs/timing-main_${stamp}.txt
timing=(--dependency=afterany:"${ids}" --job-name=DBEN_main_timing --account=invest --qos=job_icpu-stocker
        --ntasks=1 --cpus-per-task=1 --mem-per-cpu=500M --time=0-00:10:00
        --mail-user=fabian.bernhard@unibe.ch --mail-type=end --output="${timing_file}"
        --wrap="bash analysis/main.sh report ${jobs_file}")
if [[ $DRY_RUN == 1 ]]; then
  echo "sbatch ${timing[*]}" >&2
  rm -f "$jobs_file"
  exit 0
fi
sbatch --parsable "${timing[@]}" > /dev/null

echo
echo "Run: commit ${commit}, outputs in data/outputs_biomeEP/<simulation>_${commit}/"
echo "Jobs: ${jobs_file}"
echo "Timing report when all jobs have ended: ${timing_file}"
echo "Progress: squeue --me    Timing so far: bash analysis/main.sh report ${jobs_file}"
