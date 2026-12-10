#!/usr/bin/env Rscript
# ORNL DAAC 1352 (https://doi.org/10.3334/ORNLDAAC/1352).
# Run from the project root. Pass a local NASA bundle or NPP_125_Study_Sites.zip to work offline.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) stop("usage: Rscript data-raw/proc_NPP_Multi_Biome.R [NASA archive.zip]")
out_dir <- Sys.getenv("OUT_DIR", "data/validation/NPP_Multi_Biome")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
work <- tempfile(".npp-", tmpdir = out_dir)
if (!dir.create(work)) stop("could not create a staging directory in ", out_dir)

tryCatch({
  archive <- if (length(args)) args[[1L]] else file.path(work, "NPP_Multi-Biome_125_Sites_1352.zip")
  login_help <- paste(
    "NASA Earthdata requires an authorized ORNL DAAC Earthdata Login.",
    "Configure machine urs.earthdata.nasa.gov in ~/.netrc, or download the ZIP in a browser and pass its path."
  )
  if (!length(args)) {
    url <- paste0("https://data.ornldaac.earthdata.nasa.gov/protected/bundle/",
                  "NPP_Multi-Biome_125_Sites_1352.zip")
    cookies <- file.path(work, "cookies")
    status <- system2("curl", c("--fail", "--silent", "--show-error", "--location", "--retry", "3",
                                "--netrc-optional", "--cookie", shQuote(cookies), "--cookie-jar", shQuote(cookies),
                                "--output", shQuote(archive), shQuote(url)))
    if (status != 0L) stop(login_help)
  }

  members <- suppressWarnings(utils::unzip(archive, list = TRUE))$Name
  if (!length(members)) stop("Could not read the NASA ZIP. ", login_help)
  inner <- members[basename(members) == "NPP_125_Study_Sites.zip"]
  if (length(inner) == 1L) {
    utils::unzip(archive, files = inner, exdir = work, junkpaths = TRUE)
    archive <- file.path(work, basename(inner))
    members <- utils::unzip(archive, list = TRUE)$Name
  }
  shapefile <- grep("\\.shp$", members, value = TRUE, ignore.case = TRUE)
  if (length(shapefile) != 1L) stop("Expected one shapefile in the ORNL DAAC 1352 archive.")
  stem <- tools::file_path_sans_ext(shapefile)
  parts <- members[tools::file_path_sans_ext(members) == stem]
  utils::unzip(archive, files = parts, exdir = work, junkpaths = TRUE)

  sites <- sf::st_drop_geometry(sf::st_read(file.path(work, basename(shapefile)), quiet = TRUE))
  names(sites) <- tolower(names(sites))
  required <- c("site_id", "site_name", "lat", "long", "species", "vegetation",
                "agb_gm2", "bgb_gm2", "anpp_gm2yr", "bnpp_gm2yr", "start_date", "end_date")
  missing <- setdiff(required, names(sites))
  if (length(missing) || nrow(sites) != 125L) {
    stop("Unexpected ORNL DAAC 1352 shapefile (", nrow(sites), " records, missing fields: ",
         paste(missing, collapse = ", "), ").")
  }

  # Publish the CSV only after extraction and validation succeeded.
  output <- file.path(out_dir, "npp_sites.csv")
  staged <- file.path(work, basename(output))
  utils::write.csv(sites, staged, row.names = FALSE, na = "")
  if (!file.rename(staged, output)) stop("Could not write ", output)
  message("Wrote ", nrow(sites), " NASA NPP site records to ", output)
}, finally = unlink(work, recursive = TRUE))
