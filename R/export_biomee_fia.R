# Keep the D2 forest land units separate for comparison with FIA forest conditions.
export_biomee_fia <- function(res, drivers) {
  ps <- drivers$params_siml[[1L]]
  site <- drivers$site_info[[1L]]
  species <- drivers$params_species[[1L]]
  pfts <- which(species$lifeform != 0)

  purrr::map_dfr(c("primary", "secondary"), function(lu) {
    output <- res[[lu]][[1L]]
    tile <- output$output_annual_tile
    sim_year <- ps$spinupyears + seq_len(ps$nyeartrend)
    stopifnot(nrow(tile) == ps$spinupyears + ps$nyeartrend)
    tile <- tibble::tibble(sim_year, forest_fraction = dplyr::coalesce(tile$lu_fraction[sim_year], 0))
    cohorts <- output$output_annual_cohorts
    if (NROW(cohorts)) {
      carbon <- cohorts |>
        dplyr::filter(year %in% sim_year, PFT %in% pfts, DBH >= 2.54) |>
        # D-BEN uses 0.8 of wood C for aboveground wood. Use leaf C at annual maximum.
        dplyr::summarise(carbon = sum(density / 1e4 * (0.8 * (sapwoodC + heartwoodC) + leafC_max)),
                         .by = c(year, PFT)) |>
        dplyr::rename(sim_year = year, pft = PFT)
    } else {
      carbon <- tibble::tibble(sim_year = integer(), pft = integer(), carbon = numeric())
    }
    tidyr::expand_grid(sim_year = sim_year, pft = pfts) |>
      dplyr::left_join(tile, by = "sim_year") |>
      dplyr::left_join(dplyr::mutate(carbon, cohort_present = TRUE), by = c("sim_year", "pft")) |>
      dplyr::transmute(sitename = drivers$sitename, lon = site$lon, lat = site$lat,
                       year = sim_year - ps$spinupyears - 1L + ps$firstyeartrend,
                       land_unit = lu, forest_fraction, pft = species$species[pft],
                       carbon = dplyr::if_else(is.na(cohort_present) | forest_fraction == 0, 0, carbon))
  })
}
