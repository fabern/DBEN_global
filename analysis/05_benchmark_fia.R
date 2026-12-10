#!/usr/bin/env Rscript
# Benchmark D2 by state using FIA inventory evaluations and a same-year BiomeEP export.
# --sites prints the grid cells for SITES in step 02. --observations runs FIA without model output.
source("R/benchmark_fia.R")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L || any(!args %in% c("--sites", "--observations"))) {
  stop("Usage: Rscript analysis/05_benchmark_fia.R [--sites | --observations]")
}
data_dir <- Sys.getenv("FIA_DATA_DIR", "data/validation/FIA")
states <- trimws(strsplit(Sys.getenv("FIA_STATES", paste(fia_states, collapse = ",")), ",", fixed = TRUE)[[1L]])
if (!length(states) || anyDuplicated(states) || any(!states %in% fia_states)) {
  stop("FIA_STATES must contain unique pilot state codes: ", paste(fia_states, collapse = ", "))
}
if (identical(args, "--sites")) {
  cat(paste(sort(unique(fia_cell_areas(data_dir, states)$sitename)), collapse = ","), "\n", sep = "")
  quit(save = "no")
}

year <- as.integer(Sys.getenv("FIA_YEAR", "2023"))
min_share <- as.numeric(Sys.getenv("FIA_MIX_MIN", "0.20"))
if (!is.finite(year) || !is.finite(min_share) || min_share <= 0 || min_share > 0.5) {
  stop("Use an inventory year for FIA_YEAR and a minimum share in (0, 0.5] for FIA_MIX_MIN.")
}
if (!requireNamespace("rFIA", quietly = TRUE) || utils::packageVersion("rFIA") < "1.2.0") {
  stop("Install rFIA 1.2.0 using renv::restore(packages = 'rFIA').")
}
observations_only <- identical(args, "--observations")
model <- NULL
if (!observations_only) {
  # default: the FIA exports of the newest D2 run of selected cells (data/outputs_biomeEP/<D2 run>_<commit>/test/fia)
  model_dir <- Sys.getenv("FIA_MODEL_DIR", "")
  if (!nzchar(model_dir)) {
    candidates <- Sys.glob("data/outputs_biomeEP/D2*_*/test/fia")
    if (!length(candidates)) stop("No D2 FIA exports in data/outputs_biomeEP/D2*_<commit>/test/fia. Set FIA_MODEL_DIR.")
    model_dir <- candidates[which.max(file.mtime(candidates))]
    message("FIA_MODEL_DIR not set: using the newest D2 exports, ", model_dir)
  }
  bands <- list.files(model_dir, full.names = TRUE, pattern = "^FIA_biomeEP_D2(_[0-9]{4})?_LON_.*\\.rds$")
  if (!length(bands)) stop("No D2 FIA exports in ", model_dir, ". Run step 02 with SAVE_FIA=1 or set FIA_MODEL_DIR.")
  cells <- fia_cell_areas(data_dir, states)
  lon_bands <- sprintf("%+08.3f", unique(cells$lon))
  bands <- bands[sub(".*_LON_(.*)\\.rds$", "\\1", bands) %in% lon_bands]
  if (!length(bands)) stop("No D2 FIA exports for the selected regions in ", model_dir, ".")
  if (length(unique(sub("_LON_.*$", "", basename(bands)))) != 1L) {
    stop("Point FIA_MODEL_DIR to the exports of a single D2 simulation.")
  }
  exports <- lapply(bands, readRDS)
  provenance <- lapply(exports, attr, "provenance")
  comparable <- lapply(provenance, function(x) x[c("params_biomee", "soil_whc", "rsofun")])
  if (length(comparable) && !all(vapply(comparable, identical, logical(1), comparable[[1L]]))) {
    stop("BiomeEP FIA band exports were generated with different parameters, soil inputs, or rsofun versions.")
  }
  model <- summarise_fia_model(dplyr::bind_rows(exports), cells, year, min_share)
}

work <- tempfile("fia-inventory-")
dir.create(work)
obs <- tryCatch({
  species_path <- read_fia_zip(file.path(data_dir, fia_reference_zip), "REF_SPECIES.csv", work)
  crosswalk <- fia_species_pfts(readr::read_csv(species_path, show_col_types = FALSE))
  lapply(states, function(state) {
    message("Estimating ", state, " FIA forest composition for ", year)
    db <- read_fia_inventory(data_dir, state, year, work)
    out <- estimate_fia_inventory(db, state, crosswalk, min_share)
    unlink(list.files(work, pattern = paste0("^", state, "_"), full.names = TRUE))
    out
  })
}, finally = unlink(work, recursive = TRUE))

shares <- dplyr::bind_rows(lapply(obs, "[[", "shares")) |>
  tidyr::complete(tidyr::nesting(state, year), pft = c(fia_types, "unmapped"),
                  fill = list(fia_carbon_Mg = 0, fia_carbon_share = 0), explicit = FALSE)
area <- dplyr::bind_rows(lapply(obs, "[[", "area")) |>
  dplyr::mutate(min_pft_carbon_share = min_share)
if (!is.null(model)) {
  area <- dplyr::left_join(area, model$area, by = c("state", "year")) |>
    dplyr::mutate(comparison_ready = dplyr::coalesce(model_coverage >= 0.99, FALSE),
                  difference_pct_points = dplyr::if_else(comparison_ready,
                                                         100 * (model_mixed_fraction - fia_mixed_fraction), NA_real_))
  complete_states <- area$state[area$comparison_ready]
  shares <- dplyr::left_join(shares, model$shares, by = c("state", "year", "pft")) |>
    dplyr::mutate(model_carbon_share = dplyr::if_else(pft == "unmapped" & state %in% model$area$state, 0,
                                                     model_carbon_share),
                  model_carbon_Mg = dplyr::if_else(pft == "unmapped" & state %in% model$area$state, 0, model_carbon_Mg),
                  difference_pct_points = dplyr::if_else(state %in% complete_states,
                                                         100 * (model_carbon_share - fia_carbon_share), NA_real_))
  if (any(!area$comparison_ready)) {
    warning("Incomplete state coverage in the model export. See model_coverage in the area table.")
  }
}

out_dir <- Sys.getenv("FIA_OUT_DIR", file.path(data_dir, if (observations_only) "observations" else "benchmark"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
readr::write_csv(shares, file.path(out_dir, "pft_carbon_shares.csv"))
readr::write_csv(area, file.path(out_dir, "mixed_forest_area.csv"))
readr::write_csv(dplyr::bind_rows(lapply(obs, "[[", "species")), file.path(out_dir, "species_crosswalk.csv"))
message("Wrote FIA benchmark tables to ", out_dir)
