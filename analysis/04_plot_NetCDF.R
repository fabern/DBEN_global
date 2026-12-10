# Plots the global netCDF files of one run <run> = <out>_<commit> of a D-BEN simulation <out> (D1, D3, D2, D2_<year>;
# analysis/03_gather_outputs.R: data/outputs_biomeEP/NetCDF/<run>/BiomeEP_<out>_<variable>.nc; R/run_name.R) as maps
# at selected years (the files are annual).
#
# Per variable:
#   BiomeEP_<out>_<variable>.png         one map per year: the total over PFTs or size classes (height: the tallest
#                                        PFT), with the area-weighted mean over the simulated cells in the panel title
#   BiomeEP_<out>_<variable>_by_pft.png  variables by PFT only: one map per year and PFT
# Fluxes are shown per year (kg C m-2 s-1 * 365 * 86400 s, the 365-day calendar of the simulations) instead of per
# second. All maps of a figure share one colour scale, capped at the 99th percentile of their values (larger values
# in the darkest colour): sequential, or diverging around 0 for variables with negative values (e.g. nbp).
# Grey: cells that were not simulated (_FillValue).
#
# Usage:  Rscript analysis/04_plot_NetCDF.R D1_bee0961                                     # from the project root
#         Rscript analysis/04_plot_NetCDF.R D1_bee0961 1901,1950,2000,2025 cveg,lai,gpp    # years and variables ("all")
#         Rscript analysis/04_plot_NetCDF.R D1 1901,2025 all <dir_in> [<dir_out>]  # other input/output directories,
#                                                       # e.g. <dir_in> = data/outputs_biomeEP_v0.1/NetCDF/D1
#                                                       # (or its parent .../NetCDF, then <run> is appended)
#         sbatch analysis/04_plot_NetCDF.sh D1_bee0961 [<years> [<variables>]]
# <run>: a run name <out>_<commit>, or <out> alone for runs before the naming by commit (e.g. D1).
# <dir_out> defaults to the directory NetCDF_plots/<run> next to NetCDF/, i.e. data/outputs_biomeEP/NetCDF_plots/<run>.

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})

source("R/run_name.R")   # sim_of_run()
args <- commandArgs(trailingOnly = TRUE)
arg  <- \(i, default) if (length(args) >= i && nzchar(args[i])) args[i] else default

settings <- list(
  run        = arg(1, NULL) %||% stop("give the run, e.g. D1_bee0961 (data/outputs_biomeEP/NetCDF/<run>/)"),
  years      = as.integer(strsplit(arg(2, "1901,1950,2000,2025"), ",")[[1]]),
  variables  = strsplit(arg(3, "all"), ",")[[1]],
  model_name = "BiomeEP",
  q_max      = 0.99,          # colour scales capped at this quantile of the values of a figure
  secs_year  = 365 * 86400    # fluxes per second -> per year (365-day calendar)
)
settings$sim     <- sim_of_run(settings$run)   # <out>, the D-BEN simulation: in the file names
settings$dir_in  <- sub("/+$", "", arg(4, file.path("data/outputs_biomeEP/NetCDF", settings$run)))
# <dir_in> may also be the NetCDF directory of all runs (step 03 writes to NetCDF/<run>)
if (basename(settings$dir_in) != settings$run && dir.exists(file.path(settings$dir_in, settings$run))) {
  settings$dir_in <- file.path(settings$dir_in, settings$run)
}
settings$dir_out <- arg(5, file.path(dirname(dirname(settings$dir_in)), "NetCDF_plots", basename(settings$dir_in)))
if (anyNA(settings$years)) stop("years must be integers separated by commas, e.g. 1901,1950,2000,2025")


# Input files ----
pattern <- paste0("^", settings$model_name, "_", settings$sim, "_(.+)\\.nc$")
files   <- list.files(settings$dir_in, pattern = pattern, full.names = TRUE)
if (length(files) == 0) stop("no netCDF files ", pattern, " in ", settings$dir_in, " (run analysis/03_gather_outputs.R)")
names(files) <- sub(pattern, "\\1", basename(files))
if (!identical(settings$variables, "all")) {
  missing <- setdiff(settings$variables, names(files))
  if (length(missing) > 0) stop("no netCDF file for: ", paste(missing, collapse = ", "),
                                "; available: ", paste(names(files), collapse = ", "))
  files <- files[settings$variables]
}
dir.create(settings$dir_out, recursive = TRUE, showWarnings = FALSE)
message(sprintf("%s: %i variables in %s, years %s, plots to %s", settings$sim, length(files), settings$dir_in,
                paste(settings$years, collapse = " "), settings$dir_out))


# Read the selected years of a variable ----
# Returns the values as array (lon, lat, year, pft or sizeclass; 1 without), with coordinates and attributes.
# The files are chunked by longitude with all years in a chunk (03_gather_outputs.R), so blocks of longitudes are
# read with all years and then subset, which decompresses each chunk once.
read_years <- function(file, name, years){
  nc <- RNetCDF::open.nc(file)
  on.exit(RNetCDF::close.nc(nc))
  get_att <- \(var, att) tryCatch(RNetCDF::att.get.nc(nc, var, att), error = \(e) NA_character_)

  dim_names <- vapply(RNetCDF::var.inq.nc(nc, name)$dimids, \(id) RNetCDF::dim.inq.nc(nc, id)$name, character(1))
  extra     <- setdiff(dim_names, c("lon", "lat", "time"))   # dimensions in RNetCDF order: lon, lat, time[, extra]
  lon  <- RNetCDF::var.get.nc(nc, "lon")
  lat  <- RNetCDF::var.get.nc(nc, "lat")
  time <- RNetCDF::var.get.nc(nc, "time")
  it   <- match(years, time)
  if (anyNA(it)) stop(name, ": years not in the file (", min(time), "-", max(time), "): ",
                      paste(years[is.na(it)], collapse = " "))
  n_extra <- if (length(extra) == 1) RNetCDF::dim.inq.nc(nc, extra)$length else 1L

  values   <- array(NA_real_, dim = c(length(lon), length(lat), length(it), n_extra))
  lon_block <- max(1L, floor(2e7 / (length(lat) * length(time) * n_extra)))   # ~160 MB per block
  for (l0 in seq(1, length(lon), by = lon_block)) {
    il <- l0:min(l0 + lon_block - 1, length(lon))
    x  <- RNetCDF::var.get.nc(nc, name, start = c(l0, 1, 1, if (length(extra) == 1) 1),
                              count = c(length(il), NA, NA, if (length(extra) == 1) NA),
                              collapse = FALSE)    # _FillValue -> NA
    dim(x) <- c(length(il), length(lat), length(time), n_extra)
    values[il, , , ] <- x[, , it, , drop = FALSE]
  }

  extra_labels <- if (identical(extra, "pft")) {
    flags <- get_att("pft", "flag_meanings")
    ids   <- RNetCDF::var.get.nc(nc, "pft")
    if (is.na(flags)) paste0("pft", ids) else paste0(ids, " ", strsplit(flags, " ")[[1]])
  } else NULL

  list(values = values, lon = lon, lat = lat, years = years, extra = if (length(extra) == 1) extra else NA_character_,
       extra_labels = extra_labels, units = get_att(name, "units"), long_name = get_att(name, "long_name"))
}


# Plotting ----
# area-weighted mean over the simulated cells (cell area ~ cos(lat))
mean_area <- \(value, lat) stats::weighted.mean(value, cos(lat * pi / 180))

# One scale for all maps of a figure: sequential from 0 (light) to the q_max quantile (dark), or diverging around 0
# with symmetric limits where there are negative values. Values beyond the limits get the end colours.
scale_fill_values <- function(values, label){
  upper <- stats::quantile(abs(values), settings$q_max, names = FALSE)
  if (!(upper > 0)) upper <- max(abs(values), 1e-12)
  guide <- guide_colourbar(title = label, title.position = "top")
  if (min(values) < 0) {
    scale_fill_gradient2(low = "#8c510a", mid = "grey95", high = "#01665e", midpoint = 0, limits = c(-upper, upper),
                         oob = scales::squish, na.value = NA, guide = guide)
  } else {
    scale_fill_distiller(palette = "Greens", direction = 1, limits = c(0, upper), oob = scales::squish, na.value = NA,
                         guide = guide)
  }
}

# geom_raster needs a regular grid: longitudes and latitudes (within the simulated range) without any simulated cell
# get one transparent (NA) cell each
add_grid_anchors <- function(df, lon, lat){
  lat     <- lat[lat >= min(df$lat) & lat <= max(df$lat)]
  anchors <- dplyr::bind_rows(tibble::tibble(lon = setdiff(lon, df$lon), lat = df$lat[1]),
                              tibble::tibble(lon = df$lon[1], lat = setdiff(lat, df$lat)))
  if (nrow(anchors) == 0) return(df)
  dplyr::bind_rows(df, dplyr::bind_cols(anchors, value = NA_real_,
                                       df[rep(1, nrow(anchors)), setdiff(names(df), c("lon", "lat", "value"))]))
}

plot_maps <- function(df, info, name, facets, title_suffix = "", with_mean = TRUE){
  grey <- if (name == "height") "Grey: not simulated or no trees of the PFT." else "Grey: not simulated."
  lat_range <- range(df$lat) + c(-1, 1) * 0.5 * abs(diff(info$lat[1:2]))   # the simulated latitudes
  ggplot(add_grid_anchors(df, info$lon, info$lat), aes(x = lon, y = lat, fill = value)) +
    geom_raster(na.rm = TRUE) +
    facets +
    scale_fill_values(df$value, paste0(name, " (", info$units, ")")) +
    coord_quickmap(xlim = c(-180, 180), ylim = lat_range, expand = FALSE) +
    labs(x = NULL, y = NULL,
         title = paste0(info$long_name, " (", name, ")", title_suffix, " - ", settings$model_name, " ",
                        settings$sim),
         caption = paste0(grey, if (with_mean) " Mean: area-weighted over the simulated cells.", "\n",
                          "Colour scale capped at the ", 100 * settings$q_max, "th percentile of the values shown. ",
                          basename(info$file))) +
    theme_bw(base_size = 10) +
    theme(panel.background = element_rect(fill = "grey75"), panel.grid = element_blank(),
          axis.text = element_text(size = 7), legend.position = "bottom",
          legend.key.width = grid::unit(3, "cm"), legend.key.height = grid::unit(0.3, "cm"),
          strip.background = element_rect(fill = "grey95"))
}

for (name in names(files)) {
  t0   <- Sys.time()
  info <- read_years(files[[name]], name, settings$years)
  info$file <- files[[name]]
  if (identical(info$units, "kg C m-2 s-1")) {
    info$values <- info$values * settings$secs_year
    info$units  <- "kg C m-2 yr-1"
  }

  # total over PFTs or size classes (height: the tallest PFT); NA where the cell was not simulated
  m <- matrix(info$values, ncol = dim(info$values)[4])
  total <- if (name == "height") {
    do.call(pmax, c(lapply(seq_len(ncol(m)), \(j) m[, j]), na.rm = TRUE))
  } else {
    s <- rowSums(m, na.rm = TRUE)
    s[rowSums(!is.na(m)) == 0] <- NA
    s
  }
  df <- tibble::as_tibble(expand.grid(lon = info$lon, lat = info$lat, year = info$years)) |>
    mutate(value = total) |>
    filter(!is.na(value))
  if (nrow(df) == 0) {
    warning(name, ": no simulated cells in the years ", paste(settings$years, collapse = " "))
    next
  }
  panel_titles <- df |>
    group_by(year) |>
    summarise(title = sprintf("%i (mean %.3g %s)", first(year), mean_area(value, lat), info$units), .groups = "drop")
  df <- mutate(df, panel = factor(panel_titles$title[match(year, panel_titles$year)], levels = panel_titles$title))

  aggregation <- if (is.na(info$extra)) "" else if (name == "height") ", tallest PFT" else
    paste0(", sum over ", if (info$extra == "pft") "PFTs" else "size classes")
  n_col <- min(2, length(settings$years))
  n_row <- ceiling(length(settings$years) / n_col)
  info_total <- info
  info_total$long_name <- sub(" by (PFT|size class)", "", info$long_name)   # the total is not by PFT
  p <- plot_maps(df, info_total, name, facet_wrap(~ panel, ncol = n_col), aggregation)
  file_png <- file.path(settings$dir_out, paste0(settings$model_name, "_", settings$sim, "_", name, ".png"))
  ggsave(file_png, p, width = 6 * n_col + 0.5, height = 2.9 * n_row + 1.6, dpi = 200)

  # by PFT
  if (identical(info$extra, "pft")) {
    df_pft <- tibble::as_tibble(expand.grid(lon = info$lon, lat = info$lat, year = info$years,
                                            pft = factor(info$extra_labels, levels = info$extra_labels))) |>
      mutate(value = as.vector(info$values)) |>
      filter(!is.na(value))
    n_pft <- length(info$extra_labels)
    p <- plot_maps(df_pft, info, name, facet_grid(year ~ pft), ", by PFT", with_mean = FALSE)
    ggsave(file.path(settings$dir_out, paste0(settings$model_name, "_", settings$sim, "_", name, "_by_pft.png")), p,
           width = max(8, 2.6 * n_pft + 1), height = 1.35 * length(settings$years) + 1.6, dpi = 200, limitsize = FALSE)
  }
  message(sprintf("  %-14s %s%s (%.0f s)", name, basename(file_png),
                  if (identical(info$extra, "pft")) " and _by_pft" else "",
                  as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
message("plots in ", settings$dir_out)
