# Names of the global runs (steps 02-04, analysis/main.sh): <out>_<commit>, the D-BEN simulation and the git commit
# of this project that ran it (as the run IDs of the transect, analysis/02a_testrun_transect.R), e.g. D1_bee0961 or
# D2_1901_bee0961. <out>: D1, D3, D2, D2_<year>; the step 02 run <sim> = D1D3 writes D1_<commit> and D3_<commit>,
# and its raw output (SAVE_RAW=1) goes to <sim>_<commit>. The outputs of a run are in folders of that name
# (data/outputs_biomeEP/<run>/, NetCDF/<run>/, NetCDF_plots/<run>/); the files in them keep the names of the D-BEN
# protocol (e.g. BiomeEP_D1_cwood.nc).
# Folders without a commit (e.g. data/outputs_biomeEP/D1/) are of runs before this naming.

# git commit of this project: short hash, with "-dirty" if tracked files have uncommitted changes
git_commit <- function() {
  system2("git", c("-C", here::here(), "describe", "--always", "--dirty", "--abbrev=7", "--exclude", "'*'"), stdout = TRUE)
}

run_name <- function(sim, commit) paste0(sim, "_", commit)

# the D-BEN simulation <out> of a run name, and its commit (NA for a name without commit)
run_pattern   <- "_([0-9a-f]{7,}(-dirty)?)$"
sim_of_run    <- function(run) sub(run_pattern, "", run)
commit_of_run <- function(run) ifelse(grepl(run_pattern, run), sub(paste0("^.*", run_pattern), "\\1", run), NA_character_)
