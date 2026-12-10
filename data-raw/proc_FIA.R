#!/usr/bin/env Rscript
# Public FIADB archives and the Census state boundaries for the FIA pilot.
source("R/benchmark_fia.R")
states <- commandArgs(trailingOnly = TRUE)
if (!length(states)) states <- fia_states
if (any(!states %in% fia_states)) stop("Choose pilot states from: ", paste(fia_states, collapse = ", "))
data_dir <- Sys.getenv("FIA_DATA_DIR", "data/validation/FIA")
dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
options(timeout = max(getOption("timeout"), 600))

download_archive <- function(url) {
  file <- file.path(data_dir, basename(url))
  if (file.exists(file)) {
    message("Using ", file)
    return(invisible(file))
  }
  tmp <- tempfile(".download-", tmpdir = data_dir)
  on.exit(unlink(tmp))
  status <- utils::download.file(url, tmp, method = "libcurl", mode = "wb")
  if (status != 0 || !nrow(utils::unzip(tmp, list = TRUE))) stop("Cannot download ZIP: ", url)
  if (!file.rename(tmp, file)) stop("Could not write ", file)
  invisible(file)
}

datamart <- "https://apps.fs.usda.gov/fia/datamart/CSV/"
for (state in states) {
  if (file.exists(file.path(data_dir, paste0(state, "_CSV.zip")))) next
  for (table in fia_inventory_tables) {
    download_archive(paste0(datamart, state, "_", table, ".zip"))
  }
}
download_archive(paste0(datamart, fia_reference_zip))
download_archive(paste0("https://www2.census.gov/geo/tiger/GENZ2023/shp/", fia_boundary_zip))
