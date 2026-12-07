# Converts the output of BiomeEP runs with several land units (LU; runread_biomee_f() with init_lu, see
# R/prepare_BiomeEP_drivers_LULUC.R) to the one-tile format of postprocess_output_for_AI4PEX_DBEN(): one row
# per site with output_annual_tile, output_annual_cohorts and output_daily_tile of the D-BEN forest, per unit
# forest area (protocol: forest outputs per forest area, not mixed with other land uses; forest_frac to upscale).
#
# The forest of a site and year is a weighted combination of LUs (weights sum to 1):
#   tile and daily outputs  weighted mean of the per-area values of the LUs
#   cohorts                 the cohorts of all LUs; the per-area columns (density, n_deadtrees, c_deadtrees)
#                           are scaled by the weight of their LU, the other columns are per tree
#   tile lu_fraction        forest_frac, the fraction of the land covered by the forest LUs
# Where no forest LU exists (forest_frac = 0), the per-forest-area outputs are 0.

#' D-BEN forest of a multi-LU BiomeEP run
#'
#' @param res output of runread_biomee_f() for drivers with init_lu (columns sitename, aggregated, <LU names>)
#' @param drivers the drivers of the run, same sites in the same order (params_siml for the calendar years)
#' @param forest "D1": LU primary (run D1D3);
#'               "D3": LU primary before year_clearcut, LU regrowth from year_clearcut on (run D1D3);
#'               "D2": LUs primary and secondary, weighted by their fractions (runs D2, D2_<year>)
#' @return tibble(sitename, output_daily_tile, output_annual_tile, output_annual_cohorts)
luluc_forest_output <- function(res, drivers, forest = c("D1", "D3", "D2"), year_clearcut = 1950){
  forest <- match.arg(forest)
  lus <- switch(forest, D1 = "primary", D3 = c("primary", "regrowth"), D2 = c("primary", "secondary"))
  stopifnot(all(lus %in% names(res)), identical(res$sitename, drivers$sitename))

  purrr::map_dfr(seq_len(nrow(res)), \(i) {
    ps     <- drivers$params_siml[[i]]
    out_lu <- lapply(stats::setNames(lus, lus), \(lu) res[[lu]][[i]])
    tiles  <- lapply(out_lu, \(o) o$output_annual_tile)
    # years of the annual tile output: row index (spin-up and transient). An LU that is empty in a year
    # (fraction 0) has NaN in all columns of that year, also in year (and doy of the daily output).
    year   <- seq_len(nrow(tiles[[1]]))
    stopifnot(all(vapply(tiles, nrow, integer(1)) == length(year)), length(year) == ps$spinupyears + ps$nyeartrend)
    cal_year <- year - ps$spinupyears - 1 + ps$firstyeartrend

    # weights w[year, LU] and forest fraction per year
    frac <- vapply(tiles, \(t) ifelse(is.finite(t$lu_fraction), t$lu_fraction, 0), numeric(length(year)))
    if (forest == "D1") {
      w <- matrix(1, length(year), 1)
      forest_frac <- rep(1, length(year))
    } else if (forest == "D3") {
      w <- cbind(as.numeric(cal_year < year_clearcut), as.numeric(cal_year >= year_clearcut))
      forest_frac <- rep(1, length(year))
    } else {
      forest_frac <- rowSums(frac)
      w <- frac / ifelse(forest_frac > 0, forest_frac, 1)
    }
    # weighted sum over LUs of a per-area quantity; LUs with weight 0 (e.g. empty, NaN outputs) do not count
    weighted <- function(values, weights) {      # values, weights: matrices [row, LU]
      rowSums(ifelse(weights > 0, values * weights, 0))
    }

    # tile
    tile <- tiles[[1]]
    tile$year <- year
    vars <- setdiff(names(tile)[vapply(tile, is.numeric, logical(1))], c("year", "lu_fraction"))
    for (v in vars) tile[[v]] <- weighted(vapply(tiles, \(t) t[[v]], numeric(length(year))), w)
    tile$lu_fraction <- forest_frac

    # cohorts
    cohorts <- purrr::map_dfr(seq_along(lus), \(j) {
      co <- out_lu[[j]]$output_annual_cohorts
      if (NROW(co) == 0) return(NULL)
      wj <- w[match(co$year, year), j]
      co <- co[wj > 0, ]; wj <- wj[wj > 0]
      dplyr::mutate(co, density = density * wj, n_deadtrees = n_deadtrees * wj, c_deadtrees = c_deadtrees * wj)
    })

    # daily output (only some LUs may have it, e.g. none with do_daily_diagnostics = FALSE)
    dailies <- lapply(out_lu, \(o) o$output_daily_tile)
    daily <- NULL
    if (all(vapply(dailies, \(d) NROW(d) == 365 * ps$nyeartrend, logical(1)))) {
      daily <- dailies[[1]]
      daily$year <- rep(ps$spinupyears + seq_len(ps$nyeartrend), each = 365)   # model years, as in the cohorts
      if ("doy" %in% names(daily)) daily$doy <- rep(seq_len(365), ps$nyeartrend)
      wd <- w[match(daily$year, year), , drop = FALSE]
      vars_d <- setdiff(names(daily)[vapply(daily, is.numeric, logical(1))], c("year", "doy"))
      for (v in vars_d) daily[[v]] <- weighted(vapply(dailies, \(d) d[[v]], numeric(nrow(daily))), wd)
    }

    tibble::tibble(sitename = res$sitename[i], output_daily_tile = list(daily),
                   output_annual_tile = list(tile), output_annual_cohorts = list(cohorts))
  })
}


#' Comments of the D-BEN variables whose description in R/postprocess_output_for_AI4PEX_DBEN.R is specific to
#' D1 (forest_frac, nbp), for the forest of a run with several LUs
#'
#' @param out output of postprocess_output_for_AI4PEX_DBEN()
#' @param forest as in luluc_forest_output(): "D1" (comments unchanged), "D3" or "D2"
#' @param year_clearcut D3: year of the clear-cut
#' @param year_start D2: first year with land-use change
set_comments_luluc <- function(out, forest, year_clearcut = 1950, year_start = 1700) {
  comment <- switch(forest,
    D1 = list(forest_frac = attr(out$POOLS$forest_frac, "comment"), nbp = attr(out$FLUXES$nbp, "comment")),
    D3 = list(forest_frac = paste("Fraction of the gridcell of the simulated land unit (D3: whole gridcell; until",
                                  year_clearcut - 1, "the forest that is clear-cut on 1 January", year_clearcut,
                                  "then the regrowth from bare ground)."),
              nbp = paste("NPP minus heterotrophic respiration (the wood removed by the clear-cut, which goes to the",
                          "product pools, is not included). Annual total divided by the seconds of a 365-day year.")),
    D2 = list(forest_frac = paste("Fraction of the gridcell covered by forest: primary plus secondary forest of",
                                  "LUH2-GCB2026 (primf + secdf, fractions of the land), as simulated with the LUH2",
                                  paste0("transitions from ", year_start, ". The other outputs are per unit forest area.")),
              nbp = paste("NPP minus heterotrophic respiration of the forest (wood harvest and land-use change",
                          "fluxes, i.e. the product pools, are not included). Annual total divided by the seconds",
                          "of a 365-day year.")))
  attr(out$POOLS$forest_frac, "comment") <- comment$forest_frac
  attr(out$FLUXES$nbp, "comment")        <- comment$nbp
  out
}
