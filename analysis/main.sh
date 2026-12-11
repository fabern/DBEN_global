#!/usr/bin/bash
# Runs the D-BEN workflow on UBELIX as a chain of SLURM jobs and reports the timing of each step:
#   00  analysis/00_init_renv.sh        only in a run worktree (see below): restores its renv library (from the renv
#                                       cache) and checks it, on a compute node; all other steps wait for it
#   01  analysis/01_prepare_drivers.sh  array over longitude chunks: tidy climate and drivers of all
#                                       simulations in settings$simulations of analysis/01_prepare_drivers.R
#   02  analysis/02_run_simulations.sh  per simulation, array over the same chunks: task i starts as soon
#                                       as task i of step 01 has succeeded (aftercorr)
#   03  analysis/03_gather_outputs.sh   per D-BEN simulation of the run (D1D3: D1 and D3), once all tasks of
#                                       its step 02 have succeeded
#   04  analysis/04_plot_NetCDF.sh      per D-BEN simulation, maps of its netCDF files, once its step 03 has succeeded
#   05  analysis/05_benchmark_fia.sh    only D2 and D2_<year>: FIA benchmark (step 02 then writes the FIA exports,
#                                       SAVE_FIA=1), once all tasks of its step 02 have succeeded; skipped without
#                                       the FIA data (data-raw/proc_FIA.R)
#   timing                              once all jobs have ended (also when some failed), writes the timing report
# Logs: analysis/logs/<date>_<commit>/ (date and time of submission, commit of the run): the job IDs
# main_<date>_<commit>.jobs, the timing report timing-main_<date>_<commit>.txt and the SLURM logs of all jobs,
# log-slurm-<step>_<date>_<commit>_<job ID>[_<array task>].out (e.g. log-slurm-02_run_simulations_D1_..._7.out).
# The outputs of a run are named by the git commit of this project (R/run_name.R), e.g.
# data/outputs_biomeEP/D1_bee0961/ and data/outputs_biomeEP/NetCDF/D1_bee0961/.
# Worktree: by default the jobs run from a git worktree at that commit, ../DBEN_global_run_<commit>/, so that the
# project (this checkout) can be edited and committed while the run is queued and running (step 02 reads the
# code and parameters when each task starts). main.sh creates the worktree (or reuses it), links the data that is
# not in git (data/drivers_biomeEP, data/outputs_biomeEP, data/whc_stocker_2023, data/luh2_DBEN, data/validation,
# analysis/logs) to those of this checkout, so that all outputs and logs end up here, and submits from there, with
# the renv library of the worktree restored by the first job (step 00). Only committed changes are part of the run:
# commit first.
# main.sh does not run R: the packages of the renv cache are built with -march=native on the compute nodes (AMD
# EPYC with AVX-512) and crash on the submit nodes ("Illegal instruction").
# Remove the worktree once all its jobs have ended: bash analysis/main.sh remove-worktree ../DBEN_global_run_<commit>
# A job whose dependency failed is cancelled (--kill-on-invalid-dep), so nothing stays pending forever;
# resubmit the failed array tasks from the worktree (cd ../DBEN_global_run_<commit>; sbatch --array=7
# analysis/02_run_simulations.sh D1) and then the remaining steps (STEPS="03 04" bash analysis/main.sh D1 from
# this checkout, with RUN_COMMIT=<commit> if it has moved on).
# main.sh only submits (takes seconds): run it with bash on the login node, not with sbatch.
#
# Usage:  ssh ubelix; cd ~/GitHub/geco-bern/DBEN_global
#         bash analysis/main.sh D1                     # steps 01 to 04 for D1 (05: only for D2)
#         bash analysis/main.sh D1D3 D2                # step 01 once, steps 02 to 05 per simulation
# Simulations (see analysis/02_run_simulations.R): D1, D1D3 (D1 and D3 in one run), D2, D2_<year> (e.g. D2_1901).
#         STEPS="02 03 04" bash analysis/main.sh D1    # drivers exist already: skip step 01
#         DRY_RUN=1 bash analysis/main.sh D1           # only print the sbatch commands (no worktree)
#         bash analysis/main.sh report analysis/logs/<date>_<commit>/main_<date>_<commit>.jobs   # timing so far
#         bash analysis/main.sh remove-worktree ../DBEN_global_run_<commit>   # once all its jobs have ended
# Environment: STEPS (default "01 02 03 04 05"), N_CHUNKS (default 36, same for steps 01 and 02),
#              RUN_COMMIT (the commit to run, default the current one, HEAD), WORKTREE=0 (submit from this
#              checkout instead, which must then stay at the commit and clean until the run has ended),
#              DRY_RUN=1, and for step 02 OVERWRITE=1, SAVE_RAW=1 (see analysis/02_run_simulations.R).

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

# Remove a run worktree once all its jobs have ended: first the links to the data of this checkout and the
# renv library (links into the renv cache), so that nothing outside the worktree is removed
if [[ ${1:-} == remove-worktree ]]; then
  wt=$(realpath "${2:?give the worktree, e.g. ../DBEN_global_run_<commit>}")
  [[ $(basename "$wt") == *_run_* && -f $wt/.git ]] || { echo "not a run worktree of main.sh: ${wt}" >&2; exit 1; }
  # jobs whose working directory is the worktree (also the timing job)
  if squeue --me -h -o "%Z" | xargs -r -n1 realpath -m | grep -qx "$wt"; then
    echo "jobs of ${wt} are still queued or running (squeue --me): not removed" >&2; exit 1
  fi
  find "$wt/data" "$wt/analysis" -maxdepth 1 -type l -delete
  [[ -d $wt/renv/library ]] && find "$wt/renv/library" -type l -delete
  git worktree remove --force "$wt"
  echo "removed ${wt}"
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
STEPS=${STEPS:-01 02 03 04 05}
N_CHUNKS=${N_CHUNKS:-36}
DRY_RUN=${DRY_RUN:-0}
WORKTREE=${WORKTREE:-1}
has_step() { [[ " $STEPS " == *" $1 "* ]]; }
git_commit() { git describe --always --dirty --abbrev=7 --exclude '*'; }

# Run from a worktree at the commit (see above): set it up and run this script there (WORKTREE=0)
if [[ $WORKTREE == 1 ]]; then
  commit=${RUN_COMMIT:-$(git describe --always --abbrev=7 --exclude '*')}   # HEAD, without uncommitted changes
  [[ $(git_commit) == *-dirty ]] && echo "NOTE: uncommitted changes of this checkout are not part of the run" >&2
  git diff --quiet HEAD -- analysis/main.sh ||
    echo "NOTE: analysis/main.sh has uncommitted changes: the worktree runs its version of commit ${commit}" >&2
  main_dir=$PWD
  wt=$(dirname "$main_dir")/$(basename "$main_dir")_run_${commit}
  if [[ $DRY_RUN == 1 ]]; then
    echo "worktree (not created with DRY_RUN=1): ${wt}" >&2
    RUN_COMMIT=$commit
    INIT_RENV=1
  else
    if [[ -d $wt ]]; then
      [[ $(git -C "$wt" describe --always --dirty --abbrev=7 --exclude '*') == "$commit" ]] ||
        { echo "${wt} exists but is not clean at commit ${commit}" >&2; exit 1; }
      echo "using the worktree ${wt}" >&2
    else
      git worktree add --detach "$wt" "$commit" >&2
    fi
    mkdir -p "$wt/data"
    for d in data/drivers_biomeEP data/outputs_biomeEP data/whc_stocker_2023 data/luh2_DBEN data/validation analysis/logs; do
      [[ -e $main_dir/$d && ! -e $wt/$d ]] && ln -s "$main_dir/$d" "$wt/$d"
    done
    cd "$wt"
    WORKTREE=0 RUN_COMMIT=$commit INIT_RENV=1 exec bash analysis/main.sh "$@"
  fi
fi

# commit of the run (folders <out>_<commit>), fixed at submission
commit=${RUN_COMMIT:-$(git_commit)}
if has_step 02 && [[ $WORKTREE == 0 ]]; then   # in a worktree made above: always at the commit and clean
  [[ $commit == "$(git_commit)" ]] ||
    { echo "RUN_COMMIT=${commit} is not the current commit: step 02 runs the current one" >&2; exit 1; }
  [[ $commit != *-dirty || $DRY_RUN == 1 ]] ||
    { echo "uncommitted changes (git status): commit them first, the outputs of a run are named by its commit" >&2; exit 1; }
fi

stamp=$(date '+%Y-%m-%d_%H-%M-%S')
log_dir=analysis/logs/${stamp}_${commit}   # all logs of this submission (in a run worktree: of this checkout)
[[ $DRY_RUN == 1 ]] || mkdir -p "$log_dir"
jobs_file=${log_dir}/main_${stamp}_${commit}.jobs
[[ $DRY_RUN == 1 ]] && jobs_file=$(mktemp)
{
  echo "submitted $(date +%s) ${stamp}"
  echo "# simulations: ${sims[*]}; steps: ${STEPS}; N_CHUNKS: ${N_CHUNKS}; commit of the run: ${commit}"
} > "$jobs_file"

# submit <label> <sbatch options and script>: records the job id in the .jobs file and prints it. The SLURM log
# goes to the log folder of this submission (instead of the --output of the script)
submit() {
  local label=$1; shift
  local id ids="%j"
  [[ " $* " == *" --array="* ]] && ids="%A_%a"
  local output=--output=${log_dir}/log-slurm-${label}_${stamp}_${commit}_${ids}.out
  if [[ $DRY_RUN == 1 ]]; then
    echo "sbatch --parsable --kill-on-invalid-dep=yes ${output} $*" >&2
    id="<${label}>"
  else
    id=$(sbatch --parsable --kill-on-invalid-dep=yes "$output" "$@") ||
      { echo "sbatch failed for ${label}; jobs submitted so far are listed in ${jobs_file}" >&2; exit 1; }
    id=${id%%;*}
  fi
  echo "job ${label} ${id}" >> "$jobs_file"
  echo "submitted ${label}: job ${id}" >&2
  echo "$id"
}

# step 00 (run worktree): its renv library, restored and checked on a compute node before all other steps
id00=""
if [[ ${INIT_RENV:-0} == 1 ]]; then
  id00=$(submit 00_init_renv analysis/00_init_renv.sh)
fi
after00=(); [[ -n $id00 ]] && after00=(--dependency=afterok:"${id00}")

id01=""
if has_step 01; then
  id01=$(submit 01_prepare_drivers "${after00[@]}" --array=1-"${N_CHUNKS}"%10 --export=ALL,N_CHUNKS="${N_CHUNKS}" \
    analysis/01_prepare_drivers.sh)
fi

# step 05 (FIA benchmark): only for D2, and only with the FIA data
is_d2() { [[ $1 =~ ^D2(_[0-9]{4})?$ ]]; }
fia_data=0; [[ -f data/validation/FIA/FIADB_REFERENCE.zip ]] && fia_data=1
if has_step 05 && (( fia_data == 0 )); then
  echo "NOTE: no FIA data in data/validation/FIA (data-raw/proc_FIA.R): step 05 skipped" >&2
fi

for sim in "${sims[@]}"; do
  fia=0; has_step 05 && is_d2 "$sim" && (( fia_data == 1 )) && fia=1
  id02=""
  if has_step 02; then
    dep=("${after00[@]}"); [[ -n $id01 ]] && dep=(--dependency=aftercorr:"${id01}")
    id02=$(submit "02_run_simulations_${sim}" "${dep[@]}" --array=1-"${N_CHUNKS}"%10 \
      --export=ALL,N_CHUNKS="${N_CHUNKS}",RUN_COMMIT="${commit}",SAVE_FIA="${fia}" analysis/02_run_simulations.sh "$sim")
  fi
  for out in $(outputs_of "$sim"); do
    id03=""
    if has_step 03; then
      prev=${id02:-${id01:-$id00}}
      dep=(); [[ -n $prev ]] && dep=(--dependency=afterok:"${prev}")
      id03=$(submit "03_gather_outputs_${out}" "${dep[@]}" analysis/03_gather_outputs.sh "${out}_${commit}")
    fi
    if has_step 04; then
      prev=${id03:-${id02:-${id01:-$id00}}}
      dep=(); [[ -n $prev ]] && dep=(--dependency=afterok:"${prev}")
      submit "04_plot_NetCDF_${out}" "${dep[@]}" analysis/04_plot_NetCDF.sh "${out}_${commit}" > /dev/null
    fi
  done
  if (( fia == 1 )); then
    prev=${id02:-${id01:-$id00}}
    dep=(); [[ -n $prev ]] && dep=(--dependency=afterok:"${prev}")
    submit "05_benchmark_fia_${sim}" "${dep[@]}" analysis/05_benchmark_fia.sh "${sim}_${commit}" > /dev/null
  fi
done

ids=$(awk '$1 == "job" {print $3}' "$jobs_file" | paste -sd:)
[[ -n $ids ]] || { echo "no steps submitted (STEPS=${STEPS})" >&2; exit 1; }

# Timing report once everything has ended
timing_file=${log_dir}/timing-main_${stamp}_${commit}.txt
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
echo "Run: commit ${commit}, outputs in data/outputs_biomeEP/<simulation>_${commit}/ (submitted from ${PWD})"
[[ $(basename "$PWD") == *_run_${commit} ]] &&
  echo "Remove the worktree once all jobs have ended: bash analysis/main.sh remove-worktree ${PWD}"
echo "Jobs: ${jobs_file}"
echo "Timing report when all jobs have ended: ${timing_file}"
echo "Progress: squeue --me    Timing so far: bash analysis/main.sh report ${jobs_file}"
