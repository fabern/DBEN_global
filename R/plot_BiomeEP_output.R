# Diagnostic plots of single gridcells, used by analysis/02_run_simulations.R (with SAVE_RAW=1)

#' Plot the BiomeE output and the D-BEN outputs of one gridcell and save them as PNG files
#'
#' @param res_cell one row of the raw output, `runread_biomee_f(...) |> tidyr::unnest_wider(data)`,
#'                 with the full daily output (as stored with SAVE_RAW=1)
#' @param out_DBEN D-BEN outputs of postprocess_output_for_AI4PEX_DBEN() that contain this cell
#' @param spinupyears number of spin-up years (params_siml$spinupyears), marked in the annual plot
#' @param dir_plots output directory (created if needed)
#' @param prefix file name prefix, e.g. the simulation "D1"
#' @return named list of the plots, invisibly. Written to <dir_plots>/<prefix>_<sitename>_<plot>.png:
#'   plot0_spinup    annual BiomeE output, including the spin-up
#'   plot1_ann_sim   annual BiomeE output after the spin-up
#'   plot2_daily_sim daily BiomeE output
#'   plot3_DBEN      D-BEN outputs: by PFT over time, and by size class averaged over 1996-2025
#' @examples
#' res_biomee <- readRDS("data/outputs_biomeEP/D1/test/results_biomeEP_D1_LON_+007.750.rds")
#' out_DBEN   <- readRDS("data/outputs_biomeEP/D1/test/DBEN-output_biomeEP_D1_LON_+007.750.rds")
#' plot_biomeEP_cell(res_biomee[1, ], out_DBEN, spinupyears = 1901, dir_plots = "data/outputs_biomeEP/D1/test/plots")
plot_biomeEP_cell <- function(res_cell, out_DBEN, spinupyears, dir_plots, prefix = ""){
  stopifnot(nrow(res_cell) == 1)
  site <- res_cell$sitename
  dir.create(dir_plots, recursive = TRUE, showWarnings = FALSE)
  file_png <- \(name) file.path(dir_plots, paste0(prefix, if (prefix != "") "_", site, "_", name, ".png"))

  # BiomeE annual output, with and without the spin-up
  spinup_date <- lubridate::make_date(year = spinupyears)
  plot1_annual <- res_cell$output_annual_tile[[1]] |> tibble::tibble() |>
    dplyr::mutate(date = lubridate::make_date(year = year)) |>      # TODO: homogenize Transp to Trsp, ...
    dplyr::select(date, year, CAI, LAI, Density, DBH, DBH12, NPP, GPP, Rh, Transp, Evap, plantC) |>
    tidyr::pivot_longer(!c(date, year)) |>
    ggplot2::ggplot(ggplot2::aes(x = date, y = value, color = name)) +
    ggplot2::geom_line() + ggplot2::facet_grid(name ~ ., scales = "free_y") + ggplot2::theme_bw()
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
    ggplot2::geom_line() + ggplot2::facet_grid(name ~ ., scales = "free_y") + ggplot2::theme_bw()

  # D-BEN outputs of this gridcell
  out_DBEN_site <- purrr::map(out_DBEN, \(vars) purrr::map(vars, \(df) dplyr::filter(df, sitename == site)))

  # the crucial (priority 3) size-class outputs, averaged over 1996-2025
  plot3_DBEN_size <- c(out_DBEN_site$POOLS[c("nstem_size", "cwood_size")],
                       out_DBEN_site$FLUXES[c("WBgrowth_size", "cmort", "stemmort")]) |>
    purrr::imap(\(df, name) df |>
                  dplyr::filter(year >= 1996) |>
                  dplyr::group_by(sizeclass) |>
                  dplyr::summarise(value = mean(.data[[name]])) |>
                  dplyr::mutate(name = paste0(name, "\n(", attr(df, "units"), ")"))) |>
    dplyr::bind_rows() |>
    ggplot2::ggplot(ggplot2::aes(x = sizeclass, y = value)) +
    ggplot2::geom_col() + ggplot2::facet_grid(name ~ ., scales = "free_y") + ggplot2::theme_bw() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90)) +
    ggplot2::labs(x = "DBH size class (cm)", y = "mean 1996-2025")

  # time series of the outputs by PFT
  plot3_DBEN_pft <- out_DBEN_site$FLUXES[c("gpp", "BAgrowth", "WBgrowth")] |>
    purrr::imap(\(df, name) df |>
                  dplyr::select(year, pft, value = dplyr::all_of(name)) |>
                  dplyr::mutate(name = paste0(name, "\n(", attr(df, "units"), ")"))) |>
    dplyr::bind_rows() |>
    ggplot2::ggplot(ggplot2::aes(x = year, y = value, color = as.factor(pft))) +
    ggplot2::geom_line() + ggplot2::facet_grid(name ~ ., scales = "free_y") + ggplot2::theme_bw() +
    ggplot2::labs(x = "year", y = NULL, color = "PFT")

  # time series on top of the size-class distributions
  plot3_DBEN <- patchwork::wrap_plots(plot3_DBEN_pft, plot3_DBEN_size, ncol = 1, heights = c(3, 5))

  ggplot2::ggsave(file_png("plot0_spinup"),    plot0_spinup, width = 3200, height = 2400, units = "px")
  ggplot2::ggsave(file_png("plot1_ann_sim"),   plot1_sim,    width = 3200, height = 2400, units = "px")
  ggplot2::ggsave(file_png("plot2_daily_sim"), plot2_daily,  width = 3200, height = 2400, units = "px")
  ggplot2::ggsave(file_png("plot3_DBEN"),      plot3_DBEN,   width = 2400, height = 3600, units = "px")

  invisible(list(plot0_spinup = plot0_spinup, plot1_ann_sim = plot1_sim,
                 plot2_daily_sim = plot2_daily, plot3_DBEN = plot3_DBEN))
}
