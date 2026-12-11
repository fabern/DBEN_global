# Merges the D-BEN outputs of BiomeEP per longitude band of a run <run> = <out>_<commit>
# (analysis/02_run_simulations.R: data/outputs_biomeEP/<run>/DBEN-output_biomeEP_<out>_LON_*.rds; R/run_name.R;
# <out>: the D-BEN simulation, D1, D3, D2 or D2_<year>; step 02 run D1D3 writes D1 and D3) into one global netCDF
# file per variable,
# following the example file of the protocol (data-raw/email_example_output_NetCDF/LPJGUESS_cwood_size.nc):
# netCDF-4 (deflate 4), float values with _FillValue 1e20, dimensions (sizeclass or pft, time, lat, lon),
# time as integer year, sizeclass as the DBH bin midpoint (cm).
#
# Output: data/outputs_biomeEP/NetCDF/<run>/BiomeEP_<out>_<variable>.nc on the global 0.5 deg grid (the file names
# of the protocol). All bands must have run at the commit of the run name (a name without commit, e.g. "D1": an
# older run, not checked).
# Cells that were not simulated are _FillValue. Size classes and PFTs without trees are 0 (as required by
# the protocol), except height, which is _FillValue for absent PFTs.
# D2 and D3 also have cmort and stemmort by mechanism (<var>_natural, _harvest, _clearing, _clearcut).
#
# Each band file is read once and written into all variable files. The files are chunked by longitude
# (one chunk = one band), so a band is written as complete chunks and memory stays at one band.
#
# Usage:  Rscript analysis/03_gather_outputs.R D1_bee0961          # from the project root
#         Rscript analysis/03_gather_outputs.R D1_bee0961 <dir_in> <dir_out>   # other input/output directories
#         sbatch analysis/03_gather_outputs.sh D1_bee0961

source("R/postprocess_output_for_AI4PEX_DBEN.R") # DBEN_size_classes_DBHcm, DBEN_bin_DBHcm
source("R/run_name.R")                            # sim_of_run(), commit_of_run()

args <- commandArgs(trailingOnly = TRUE)

settings <- list(
  run         = if (length(args) >= 1) args[1] else stop("give the run, e.g. D1_bee0961 (data/outputs_biomeEP/<run>/)"),
  model_name  = "BiomeEP",
  years       = 1901:2025,                          # protocol: outputs for 1901 to 2025
  res         = 0.5,                                # grid resolution (deg), cell centres at x.25 and x.75
  fillvalue   = 1e20,
  deflate     = 4,
  institution = "Geocomputation and Earth Observation (GECO), Institute of Geography, University of Bern",
  protocol    = "D-BEN Phase II global protocol V1.6.2 (2026-09-17)"
)
settings$sim     <- sim_of_run(settings$run)      # <out>, the D-BEN simulation: in the file names
settings$commit  <- commit_of_run(settings$run)   # NA: run before the naming by commit
settings$dir_in  <- if (length(args) >= 2) args[2] else file.path("data/outputs_biomeEP", settings$run)
settings$dir_out <- if (length(args) >= 3) args[3] else file.path("data/outputs_biomeEP/NetCDF", settings$run)


# Input files and template ----
files <- list.files(settings$dir_in, full.names = TRUE,
                    pattern = paste0("^DBEN-output_biomeEP_", settings$sim, "_LON_.*\\.rds$"))
if (length(files) == 0) stop("no DBEN output files in ", settings$dir_in)
message(sprintf("%s: %i band files in %s", settings$sim, length(files), settings$dir_in))

# variables, their dimensions and attributes, from the first band file
template <- readRDS(files[1])
# parameters, whc file (FLDCAP) and rsofun commit of the run (step 02, biomee_provenance()): all bands must have
# the same (checked below); NULL for outputs of older versions of step 02
provenance <- attr(template, "provenance")
same_run   <- \(p) identical(p$params_biomee, provenance$params_biomee) && identical(p$soil_whc, provenance$soil_whc) &&
  identical(p$forcing, provenance$forcing) &&
  identical(p$rsofun, provenance$rsofun)
commits    <- character(0)   # git commits of this project that the bands ran with
vars_template <- c(template$POOLS, template$FLUXES)
var_info <- tibble::tibble(
  name      = names(vars_template),
  extra_dim = purrr::map_chr(vars_template, \(df) {
    d <- intersect(c("sizeclass", "pft"), names(df))
    if (length(d) == 1) d else NA_character_}),
  units     = purrr::map_chr(vars_template, \(df) attr(df, "units")),
  long_name = purrr::map_chr(vars_template, \(df) attr(df, "long_name")),
  comment   = purrr::map_chr(vars_template, \(df) attr(df, "comment") %||% NA_character_))

# PFTs: ids and names (attribute set in postprocess_output_for_AI4PEX_DBEN())
df_pft    <- purrr::detect(vars_template, \(df) "pft" %in% names(df))
pft_names <- attr(df_pft, "pft_names") %||%
  stats::setNames(paste0("pft", sort(unique(df_pft$pft))), sort(unique(df_pft$pft)))
pft_ids   <- as.integer(names(pft_names))
rm(template, vars_template, df_pft)


# Coordinates ----
grid_lon <- seq(-180 + settings$res / 2, 180 - settings$res / 2, by = settings$res)
grid_lat <- seq( -90 + settings$res / 2,  90 - settings$res / 2, by = settings$res)
years    <- as.integer(settings$years)

sizeclass_levels <- levels(DBEN_bin_DBHcm(0))
sizeclass_mid    <- utils::head(DBEN_size_classes_DBHcm, -1) + diff(DBEN_size_classes_DBHcm) / 2
sizeclass_mid[length(sizeclass_mid)] <- 237.5      # >=225 cm: notional midpoint, as in the example file
sizeclass_labels <- c(paste0("lt", DBEN_size_classes_DBHcm[2:20]), "gte225")

# index of a coordinate on the grid, error if it is not a cell centre
match_grid <- function(x, grid, what){
  i <- round((x - grid[1]) / settings$res) + 1
  if (any(is.na(i) | i < 1 | i > length(grid)) || any(abs(grid[pmax(1, pmin(i, length(grid)))] - x) > 1e-6)) {
    stop(what, " not on the ", settings$res, " deg grid: ", paste(utils::head(unique(x), 5), collapse = ", "))
  }
  i
}

extra_dim_length <- function(extra_dim){
  switch(extra_dim, sizeclass = length(sizeclass_levels), pft = length(pft_ids))
}


# Create one netCDF file per variable ----
create_DBEN_nc <- function(file, info){
  put_att <- function(var, name, value, type = "NC_CHAR") RNetCDF::att.put.nc(nc, var, name, type, value)

  nc <- RNetCDF::create.nc(file, format = "netcdf4", clobber = TRUE)
  extra <- info$extra_dim

  # dimensions, in the order of the example file
  if (!is.na(extra)) RNetCDF::dim.def.nc(nc, extra, extra_dim_length(extra))
  RNetCDF::dim.def.nc(nc, "time", length(years))
  RNetCDF::dim.def.nc(nc, "lat",  length(grid_lat))
  RNetCDF::dim.def.nc(nc, "lon",  length(grid_lon))

  # coordinate variables
  RNetCDF::var.def.nc(nc, "lon", "NC_FLOAT", "lon")
  put_att("lon", "units", "degrees_east"); put_att("lon", "long_name", "longitude")
  put_att("lon", "standard_name", "longitude"); put_att("lon", "axis", "X")
  RNetCDF::var.def.nc(nc, "lat", "NC_FLOAT", "lat")
  put_att("lat", "units", "degrees_north"); put_att("lat", "long_name", "latitude")
  put_att("lat", "standard_name", "latitude"); put_att("lat", "axis", "Y")
  RNetCDF::var.def.nc(nc, "time", "NC_INT", "time")
  put_att("time", "units", "year"); put_att("time", "long_name", "year")
  put_att("time", "calendar", "standard"); put_att("time", "axis", "T")
  if (identical(extra, "sizeclass")) {
    RNetCDF::var.def.nc(nc, "sizeclass", "NC_DOUBLE", "sizeclass")
    put_att("sizeclass", "units", "cm")
    put_att("sizeclass", "long_name", "sizeclass_by_diameter_at_breastheight")
    put_att("sizeclass", "bounds_labels", paste(sizeclass_labels, collapse = " "))
    put_att("sizeclass", "comment", paste0(
      "Upper-bound diameter classes (D-BEN protocol): ",
      paste0(sub("^lt", "<", sub("^gte", ">=", sizeclass_labels)), "=",
             c(sprintf("%.1f-%.3f cm", DBEN_size_classes_DBHcm[1:19], DBEN_size_classes_DBHcm[2:20] - 0.001),
               sprintf("%g+ cm", DBEN_size_classes_DBHcm[20])), collapse = ", "),
      ". Coordinate value is bin midpoint; >=225 assigned notional midpoint of 237.5 cm. ",
      "If a model does not simulate a class, fill with zero."))
  }
  if (identical(extra, "pft")) {
    RNetCDF::var.def.nc(nc, "pft", "NC_INT", "pft")
    put_att("pft", "long_name", "plant_functional_type")
    put_att("pft", "flag_values", pft_ids, "NC_INT")
    put_att("pft", "flag_meanings", paste(pft_names, collapse = " "))
  }

  # data variable; RNetCDF gives dimensions fastest varying first, i.e. reversed with respect to ncdump
  dims <- c("lon", "lat", "time", if (!is.na(extra)) extra)
  RNetCDF::var.def.nc(nc, info$name, "NC_FLOAT", dims, chunking = TRUE,
                      chunksizes = c(1, length(grid_lat), length(years), if (!is.na(extra)) extra_dim_length(extra)),
                      deflate = settings$deflate)
  put_att(info$name, "_FillValue", settings$fillvalue, "NC_FLOAT")
  put_att(info$name, "units", info$units)
  put_att(info$name, "long_name", info$long_name)
  if (!is.na(info$comment)) put_att(info$name, "comment", info$comment)

  # global attributes
  put_att("NC_GLOBAL", "Conventions", "CF-1.8")
  put_att("NC_GLOBAL", "title", paste0(info$long_name, " - ", settings$model_name, " simulation ", settings$sim))
  put_att("NC_GLOBAL", "institution", settings$institution)
  put_att("NC_GLOBAL", "source", paste0(
    settings$model_name, " (BiomeE with P-model photosynthesis) in rsofun (https://github.com/geco-bern/rsofun), commit ",
    provenance$rsofun %||% paste(utils::packageDescription("rsofun")$RemoteSha %||% utils::packageDescription("rsofun")$Version,
                                 "(installed at gathering; the run did not record it)")))
  put_att("NC_GLOBAL", "history", paste(format(Sys.time(), "Created %Y-%m-%d %H:%M:%S UTC", tz = "UTC"),
                                        "with analysis/03_gather_outputs.R"))
  put_att("NC_GLOBAL", "comment", paste0(
    "Dimensions follow D-BEN protocol: ", info$name, "(", paste(rev(dims), collapse = ", "), "). ",
    "Simulation ", settings$sim, " of the ", settings$protocol, ". Outputs per unit forest area."))

  RNetCDF::var.put.nc(nc, "lon", grid_lon)
  RNetCDF::var.put.nc(nc, "lat", grid_lat)
  RNetCDF::var.put.nc(nc, "time", years)
  if (identical(extra, "sizeclass")) RNetCDF::var.put.nc(nc, "sizeclass", sizeclass_mid)
  if (identical(extra, "pft"))       RNetCDF::var.put.nc(nc, "pft", pft_ids)
  nc
}

dir.create(settings$dir_out, recursive = TRUE, showWarnings = FALSE)
files_out <- file.path(settings$dir_out, paste0(settings$model_name, "_", settings$sim, "_", var_info$name, ".nc"))
ncs <- purrr::map2(files_out, purrr::transpose(var_info), create_DBEN_nc) |> stats::setNames(var_info$name)


# Write the bands ----
lon_written <- logical(length(grid_lon))
n_cells     <- 0L
for (file in files) {
  out  <- readRDS(file)
  if (!same_run(attr(out, "provenance"))) {
    stop("band ran with other parameters (R/params_biomeEP.R, whc file) or another rsofun than ", basename(files[1]), ": ",
         basename(file), ". Rerun step 02 for the bands of the older run (OVERWRITE=1)")
  }
  commits <- union(commits, attr(out, "provenance")$git %||% NA_character_)
  if (!is.na(settings$commit) && !startsWith(attr(out, "provenance")$git %||% "", sub("-dirty$", "", settings$commit))) {
    stop("band ran at commit ", attr(out, "provenance")$git %||% "unknown", ", not at the commit of the run ",
         settings$run, ": ", basename(file))
  }
  vars <- c(out$POOLS, out$FLUXES)
  if (!setequal(names(vars), var_info$name)) stop("other variables than in ", basename(files[1]), ": ", basename(file))

  ilon_file <- unique(match_grid(vars[[1]]$lon, grid_lon, "lon"))
  if (any(lon_written[ilon_file])) stop("longitude already written by another band file: ", basename(file))
  n_cells <- n_cells + nrow(dplyr::distinct(vars[[1]], lon, lat))

  for (i in seq_len(nrow(var_info))) {
    name  <- var_info$name[i]
    extra <- var_info$extra_dim[i]
    df    <- vars[[name]]
    df    <- df[df$year %in% years, ]

    ilon  <- match_grid(df$lon, grid_lon, "lon")
    ilat  <- match_grid(df$lat, grid_lat, "lat")
    itime <- match(df$year, years)
    ix    <- if (is.na(extra)) NULL else if (extra == "sizeclass") {
      match(as.character(df$sizeclass), sizeclass_levels)
    } else {
      match(df$pft, pft_ids)
    }
    if (anyNA(ix)) stop("unknown ", extra, " in ", name, ": ", basename(file))

    for (il in unique(ilon)) {
      sel <- ilon == il
      arr <- array(NA_real_, dim = c(1, length(grid_lat), length(years), if (!is.na(extra)) extra_dim_length(extra)))
      arr[cbind(1L, ilat[sel], itime[sel], if (!is.na(extra)) ix[sel])] <- df[[name]][sel]
      RNetCDF::var.put.nc(ncs[[name]], name, arr, start = c(il, 1, 1, if (!is.na(extra)) 1), count = dim(arr))
    }
  }
  lon_written[ilon_file] <- TRUE
  message(sprintf("  %s: %i cells", basename(file), nrow(dplyr::distinct(vars[[1]], lon, lat))))
}

# commits of this project that the bands ran with (parameters: R/params_biomeEP.R; "-dirty": with uncommitted
# changes, the parameters are recorded in the band files of step 02)
purrr::walk(ncs, \(nc) RNetCDF::att.put.nc(nc, "NC_GLOBAL", "git_commit_DBEN_global", "NC_CHAR",
                                           paste(ifelse(is.na(commits), "unknown", commits), collapse = " ")))
purrr::walk(ncs, RNetCDF::close.nc)
message(sprintf("Wrote %i netCDF files to %s: %i cells in %i of %i longitude bands",
                length(files_out), settings$dir_out, n_cells, sum(lon_written), length(grid_lon)))
