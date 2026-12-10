# Diagnostic plots of single gridcells, used by analysis/02_run_simulations.R (with SAVE_RAW=1)
# Needs the functions of R/postprocess_output_for_AI4PEX_DBEN.R (sourced before this file).

# Colours of the PFTs, assigned in the order of params_species (the colour follows the PFT). Validated
# categorical palette for adjacent series (lines, stacked bars) on a white background. With more PFTs than
# colours: ggplot2's default hues.
pft_palette <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")

#' Plot the BiomeE output and the D-BEN outputs of one gridcell and save them as PNG files
#'
#' @param res_cell one row of the raw output, `runread_biomee_f(...) |> tidyr::unnest_wider(data)`,
#'                 with the full daily output (as stored with SAVE_RAW=1)
#' @param drivers_cell the drivers of this gridcell (one row; params_species gives the PFTs, params_siml the
#'                 spin-up years, which are marked in the annual plot)
#' @param out_DBEN D-BEN outputs of postprocess_output_for_AI4PEX_DBEN() that contain this cell
#' @param dir_plots output directory (created if needed)
#' @param prefix file name prefix, e.g. the simulation "D1"
#' @param label short name of the cell for the plot titles, e.g. "BCI" (the titles also give prefix and sitename)
#' @return named list of the plots, invisibly. Written to <dir_plots>/<prefix>_<sitename>_<plot>.png:
#'   plot0_spinup    annual BiomeE output, including the spin-up
#'   plot1_ann_sim   annual BiomeE output after the spin-up
#'   plot2_daily_sim daily BiomeE output
#'   plot3_DBEN      D-BEN outputs: by PFT over time, and by size class (stacked by tree PFT) averaged over 1996-2025
#' @examples
#' res_biomee <- readRDS("data/outputs_biomeEP/D1_<commit>/test/results_biomeEP_D1_LON_+007.750.rds")
#' out_DBEN   <- readRDS("data/outputs_biomeEP/D1_<commit>/test/DBEN-output_biomeEP_D1_LON_+007.750.rds")
#' drivers    <- set_params_biomee(readRDS("data/drivers_biomeEP/D1/drivers_biomeEP_D1_LON_+007.750.rds")) # R/params_biomeEP.R
#' plot_biomeEP_cell(res_biomee[1, ], drivers[match(res_biomee$sitename[1], drivers$sitename), ], out_DBEN,
#'                   dir_plots = "data/outputs_biomeEP/D1_<commit>/test/plots")
plot_biomeEP_cell <- function(res_cell, drivers_cell, out_DBEN, dir_plots, prefix = "", label = ""){
  stopifnot(nrow(res_cell) == 1, nrow(drivers_cell) == 1, res_cell$sitename == drivers_cell$sitename)
  site <- res_cell$sitename
  spinupyears <- drivers_cell$params_siml[[1]]$spinupyears
  dir.create(dir_plots, recursive = TRUE, showWarnings = FALSE)
  file_png <- \(name) file.path(dir_plots, paste0(prefix, if (prefix != "") "_", site, "_", name, ".png"))
  title    <- paste(c(prefix, label, site)[c(prefix, label, site) != ""], collapse = "  ")

  # PFTs of the gridcell (pft: index in params_species), their names and colours
  site_meta  <- get_biomee_site_meta(drivers_cell)
  pfts       <- site_meta$species[[1]]
  pft_colors <- stats::setNames(if (nrow(pfts) <= length(pft_palette)) pft_palette[seq_len(nrow(pfts))] else
                                  scales::hue_pal()(nrow(pfts)), pfts$pft_name)
  pft_factor <- \(pft) factor(pfts$pft_name[match(pft, pfts$pft)], levels = pfts$pft_name)
  # facet label: variable and units, facets in the order given
  facet_name <- \(name, units) paste0(name, "\n(", units, ")")

  # BiomeE annual output, with and without the spin-up
  spinup_date <- lubridate::make_date(year = spinupyears)
  plot1_annual <- res_cell$output_annual_tile[[1]] |> tibble::tibble() |>
    dplyr::mutate(date = lubridate::make_date(year = year)) |>      # TODO: homogenize Transp to Trsp, ...
    dplyr::select(date, year, CAI, LAI, Density, DBH, DBH12, NPP, GPP, Rh, Transp, Evap, plantC) |>
    tidyr::pivot_longer(!c(date, year)) |>
    ggplot2::ggplot(ggplot2::aes(x = date, y = value, color = name)) +
    ggplot2::geom_line() + ggplot2::facet_grid(name ~ ., scales = "free_y") + ggplot2::theme_bw() +
    ggplot2::labs(title = title)
  plot0_spinup <- plot1_annual +
    ggplot2::geom_vline(xintercept = spinup_date, color = "red", linetype = "dashed") +
    ggplot2::annotate(geom = "text", x = spinup_date, y = Inf, label = "spinup",
                      angle = 90, hjust = 1, vjust = -0.2, color = "red")
  plot1_sim <- plot1_annual + ggplot2::lims(x = c(spinup_date, NA))

  # BiomeE daily output
  plot2_daily <- res_cell$output_daily_tile[[1]] |> tibble::tibble() |>
    dplyr::mutate(date = lubridate::make_date(year = year) + lubridate::days(doy - 1)) |>
    dplyr::select(date, year, doy, Tk, Prcp, SoilWater, Transp, Evap, Runoff, LAI, GPP, NSC,
                  leafC, rootC, sapwoodC, heartwoodC, fastSOM, slowSOM) |>
    tidyr::pivot_longer(!c(date, year, doy)) |>
    ggplot2::ggplot(ggplot2::aes(x = date, y = value, color = name)) +
    ggplot2::geom_line() + ggplot2::facet_grid(name ~ ., scales = "free_y") + ggplot2::theme_bw() +
    ggplot2::labs(title = title)

  # D-BEN outputs of this gridcell
  out_DBEN_site <- purrr::map(out_DBEN, \(vars) purrr::map(vars, \(df) dplyr::filter(df, sitename == site)))

  # time series of the outputs by PFT
  plot3_DBEN_pft <- c(out_DBEN_site$POOLS[c("cveg", "lai", "BA")],
                      out_DBEN_site$FLUXES[c("gpp", "WBgrowth", "BAgrowth")]) |>
    purrr::imap(\(df, name) dplyr::transmute(df, year, pft = pft_factor(pft), value = .data[[name]],
                                             name = facet_name(name, attr(df, "units")))) |>
    dplyr::bind_rows() |>
    dplyr::mutate(name = factor(name, levels = unique(name))) |>
    dplyr::group_by(name, pft) |>
    dplyr::filter(any(!is.na(value) & value != 0)) |>   # absent PFTs: no line (all on top of each other at 0)
    dplyr::ungroup() |>
    ggplot2::ggplot(ggplot2::aes(x = year, y = value, color = pft)) +
    ggplot2::geom_line() + ggplot2::facet_grid(name ~ ., scales = "free_y", drop = FALSE) + ggplot2::theme_bw() +
    ggplot2::scale_color_manual(values = pft_colors, drop = FALSE) +
    ggplot2::labs(x = "year", y = NULL, color = "PFT",
                  subtitle = "PFTs that are 0 throughout are not drawn. BA, WBgrowth, BAgrowth: trees only")

  # the crucial (priority 3) size-class outputs, averaged over 1996-2025, stacked by tree PFT: the D-BEN
  # functions applied to the cohorts of each PFT (their sum is the D-BEN output)
  years_size <- 1996:2025
  cohorts    <- tidy_biomee_cohorts(res_cell, site_meta, years_size)
  tile_size  <- tidy_biomee_tile(res_cell, site_meta, years_size)
  site_years <- dplyr::distinct(tile_size, sitename, lon, lat, year)
  # years in which rsofun did not write all cohorts (the postprocessing has warned already)
  incomplete <- dplyr::filter(suppressWarnings(check_biomee_cohorts_complete(cohorts, tile_size)), incomplete)
  size_vars  <- list(nstem_size = build_nstem_size, cwood_size = build_cwood_size,
                     WBgrowth_size = build_WBgrowth_size, cmort = build_cmort, stemmort = build_stemmort)
  plot3_DBEN_size <- tidyr::expand_grid(p = pfts$pft[pfts$lifeform != 0], var = names(size_vars)) |>
    purrr::pmap(\(p, var) {
      df <- size_vars[[var]](dplyr::filter(cohorts, .data$pft == p), site_years)
      df |>
        dplyr::group_by(sizeclass) |>
        dplyr::summarise(value = mean(.data[[var]]), .groups = "drop") |>
        dplyr::mutate(pft = p, name = facet_name(var, attr(df, "units")))
    }) |>
    dplyr::bind_rows() |>
    dplyr::mutate(pft = pft_factor(pft), name = factor(name, levels = unique(name))) |>
    ggplot2::ggplot(ggplot2::aes(x = sizeclass, y = value, fill = pft)) +
    ggplot2::geom_col(color = "white", linewidth = 0.2) +
    ggplot2::facet_grid(name ~ ., scales = "free_y") + ggplot2::theme_bw() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90)) +
    ggplot2::scale_fill_manual(values = pft_colors, limits = pfts$pft_name, guide = "none") + # legend: plot above
    ggplot2::labs(x = "DBH size class (cm)", y = paste0("mean ", min(years_size), "-", max(years_size)),
                  subtitle = if (nrow(incomplete) > 0) sprintf(paste0(
                    "Incomplete in %i of %i years: rsofun writes at most 50 cohorts\n",
                    "(missing up to %.0f%% of stems, %.1f%% of plant C)"), nrow(incomplete), nrow(site_years),
                    100 * max(incomplete$missing_stems), 100 * max(incomplete$missing_C)))

  # time series on top of the size-class distributions
  plot3_DBEN <- patchwork::wrap_plots(plot3_DBEN_pft, plot3_DBEN_size, ncol = 1, heights = c(6, 5)) +
    patchwork::plot_annotation(title = title)

  ggplot2::ggsave(file_png("plot0_spinup"),    plot0_spinup, width = 3200, height = 2400, units = "px")
  ggplot2::ggsave(file_png("plot1_ann_sim"),   plot1_sim,    width = 3200, height = 2400, units = "px")
  ggplot2::ggsave(file_png("plot2_daily_sim"), plot2_daily,  width = 3200, height = 2400, units = "px")
  ggplot2::ggsave(file_png("plot3_DBEN"),      plot3_DBEN,   width = 2400, height = 4200, units = "px")

  invisible(list(plot0_spinup = plot0_spinup, plot1_ann_sim = plot1_sim,
                 plot2_daily_sim = plot2_daily, plot3_DBEN = plot3_DBEN))
}
