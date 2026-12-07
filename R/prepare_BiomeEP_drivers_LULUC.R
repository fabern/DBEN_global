# Drivers of the land-use (LULUC) runs of BiomeEP, derived from the D1 drivers of a longitude band
# (used by analysis/02_run_simulations.R; see vignette("biomee_luluc", package = "rsofun")):
#
#   D1D3  D1 and D3 in one run. LU "primary" (fraction 1) is D1. On 1 Jan 1950, half of it moves to LU
#         "regrowth", which starts from the initial cohorts (seedlings, init_cohort) on the soil, litter and
#         water of the 1949 forest: D3. The wood of the moved area goes to the product pools, leaves, roots,
#         NSC and seeds to the litter. Moving area does not change the per-area state of the LU it leaves
#         (lu_tile_biomee: update_lu_fractions()), so "primary" stays exactly D1 (checked: identical cohort
#         and daily output), and the per-area outputs of both LUs do not depend on the fraction moved.
#         NOTE: a self-transition (clear-cut in place) of 100% cannot be used for D3: it sets all cohort
#         densities to 0 and does not re-seed, so the tile stays bare.
#
#   D2    Land-use change from LUH2-GCB2026 (data-raw/proc_luh2_DBEN.sh), as in TRENDY S3: spin-up with the
#         LU fractions of 1699 and the climate of 1901-1920 with the CO2 of 1700-1719, then 1700-2025 with
#         LUC (1700-1900: climate 1901-1920 recycled, CO2 of the year). With year_start = 1901 instead (run
#         D2_1901): spin-up with the LU fractions of 1900 and the D1 forcing (CO2 of 1901-1920), LUC 1901-2025.
#         NOTE: with kc_jmax = 0.58, the tropical forests die in a spin-up at ~278 ppm (GPP 0 where
#         mj <= kc_jmax; e.g. 7.75 E 4.75 N, -54.75 E -10.25 N), but not at the ~301 ppm of D1 and year_start 1901.
#         Three LUs:
#           primary   primary forest (primf)
#           secondary secondary forest (secdf); receives harvested primary forest (primf_harv) and
#                     abandoned non-forest land; secondary forest harvest (secmf_harv, secyf_harv) is a
#                     self-transition: the trees of all cohorts are thinned by the harvested fraction.
#                     Area it receives dilutes the cohorts (no separate young stand), and at least 1% of its
#                     trees remain each year, as BiomeE does not re-seed a LU that keeps area (luh2_luc_cell())
#           nonforest all other LUH2 states (primn, secdn, urban, crops, pastr, range); no trees
#         D-BEN outputs are per forest area (primary + secondary weighted by their fractions),
#         forest_frac = primary + secondary fraction of the land (see R/postprocess_output_LULUC.R).
#         NOTE rsofun 722d0c5: the LU presets ("urban", "cropland", ...) have no effect (prepare_init_lu()
#         recodes the string "preset" instead of the column, so every LU is vegetated). The nonforest LU is
#         kept free of trees by assigning the initial cohorts to the forest LUs only (init_cohort$lu_index).


# D1D3 ----

#' Drivers of the run D1D3: D1 drivers plus a transfer of `frac_regrowth` from LU "primary" to the
#' empty LU "regrowth" on 1 January of `year_clearcut`
build_drivers_D1D3 <- function(drivers_D1, year_clearcut = 1950, frac_regrowth = 0.5){
  drivers_D1 |>
    dplyr::mutate(
      init_lu     = list(tibble::tibble(name = c("primary", "regrowth"), fraction = c(1, 0))),
      luc_forcing = purrr::map(params_siml, \(ps) {
        k <- year_clearcut - ps$firstyeartrend + 1               # transient year index of year_clearcut
        stopifnot(k >= 1, k <= ps$nyeartrend)
        luc <- array(0, dim = c(2, 2, ps$nyeartrend))            # luc[from, to, transient year]
        luc[1, 2, k] <- frac_regrowth
        luc
      }))
}


# D2 ----

#' LUH2 states and transitions of one longitude band (written by data-raw/proc_luh2_DBEN.sh), from year0 on
#'
#' @return list(lat, p, s: matrices [lat, year] of the states, years_states, trans: array [lat, year, 5]
#'   with p2s, s2s, p2n, s2n, n2s, years_trans)
read_luh2_band <- function(file_states, file_trans, lon, year0){
  nc_s <- RNetCDF::open.nc(file_states); on.exit(RNetCDF::close.nc(nc_s), add = TRUE)
  nc_t <- RNetCDF::open.nc(file_trans);  on.exit(RNetCDF::close.nc(nc_t), add = TRUE)
  lons <- RNetCDF::var.get.nc(nc_s, "lon")
  ilon <- which(abs(lons - lon) < 1e-3)
  stopifnot(length(ilon) == 1)
  # calendar years of the time axis ("years since <first year>-1-1", one step per year)
  years_of <- \(nc) {
    units <- RNetCDF::att.get.nc(nc, "time", "units")
    stopifnot(grepl("^years since [0-9]+-1-1", units))
    as.integer(sub("^years since ([0-9]+)-.*", "\\1", units)) + round(RNetCDF::var.get.nc(nc, "time"))
  }
  get <- \(nc, v, k) RNetCDF::var.get.nc(nc, v, start = c(ilon, 1, k[1]), count = c(1, NA, length(k)),
                                         collapse = FALSE)[1, , , drop = TRUE]
  ys <- years_of(nc_s); ks <- which(ys >= year0)
  yt <- years_of(nc_t); kt <- which(yt >= year0)
  stopifnot(length(ks) > 1, length(kt) > 0, all(diff(ks) == 1), all(diff(kt) == 1), ys[ks[1]] == year0, yt[kt[1]] == year0)
  trans_vars <- c("p2s", "s2s", "p2n", "s2n", "n2s")
  trans <- simplify2array(lapply(stats::setNames(trans_vars, trans_vars), \(v) get(nc_t, v, kt)))   # [lat, year, var]
  list(lat = RNetCDF::var.get.nc(nc_s, "lat"),
       p = get(nc_s, "p", ks), s = get(nc_s, "s", ks), years_states = ys[ks],
       trans = trans, years_trans = yt[kt])
}

#' LU fractions and transitions of one cell for BiomeE: LUH2 states of the first year, then the LUH2
#' transitions, propagated in time. Transitions out of a LU are scaled down where they exceed its fraction
#' (rounding, and the aggregation to 0.5 deg), so that BiomeE never moves more than a LU has.
#' The secondary forest keeps at least `min_remain` of its trees: BiomeE thins all cohorts of a LU by the
#' fraction it loses (the harvest, a self-transition, included) and re-seeds a LU only when it was empty
#' (fraction 0), so a secondary forest that loses all its trees but keeps area (harvest of the whole LU, or
#' inflow from primary forest harvest or abandoned land) would stay without trees for good. This happens in
#' LUH2-GCB2026 (e.g. 7.75 E 4.75 N from 2010: harvest of ~93% of the secondary forest every year), in ~4% of
#' the cells with secondary forest. The harvest (s2s) is reduced first, so the LU fractions still follow LUH2.
#'
#' @param p0,s0 primary and secondary forest fraction of the land in the year before the first transient year
#' @param trans matrix [year, c("p2s", "s2s", "p2n", "s2n", "n2s")], fractions of the land per year
#' @param min_remain minimum fraction of the trees of the secondary forest that remains after a year's transitions
#' @return list(init: fractions of primary, secondary, nonforest; luc: array [from, to, year];
#'   frac: matrix [year, LU] of the fractions after each year's transitions)
luh2_luc_cell <- function(p0, s0, trans, min_remain = 0.01){
  f <- pmax(c(p0, s0, 1 - p0 - s0), 0); f <- f / sum(f)
  init <- f
  trans[!is.finite(trans)] <- 0
  ny  <- nrow(trans)
  luc <- array(0, dim = c(3, 3, ny))
  frac <- matrix(NA_real_, ny, 3)
  for (k in seq_len(ny)) {
    m <- matrix(0, 3, 3)                   # m[from, to]; 1 primary, 2 secondary, 3 nonforest
    m[1, 2] <- trans[k, "p2s"]; m[1, 3] <- trans[k, "p2n"]
    m[2, 2] <- trans[k, "s2s"]; m[2, 3] <- trans[k, "s2n"]
    m[3, 2] <- trans[k, "n2s"]
    out <- rowSums(m)                      # incl. the self-transition (harvest), which BiomeE counts as lost
    m <- m * ifelse(out > f, f / out, 1)
    # secondary forest: conversion to nonforest first, then harvest, together at most (1 - min_remain) of it
    keep_out <- (1 - min_remain) * f[2]
    m[2, 3] <- min(m[2, 3], keep_out)
    m[2, 2] <- min(m[2, 2], keep_out - m[2, 3])
    luc[, , k] <- m
    f <- pmax(f - rowSums(m) + colSums(m), 0)
    frac[k, ] <- f
  }
  list(init = init, luc = luc, frac = frac)
}

#' Prepend the years year_start to (first forcing year - 1) to a daily forcing: the climate of the first
#' `recycle` forcing years (1901-1920) is repeated, the CO2 is that of the year (df_co2)
extend_forcing_back <- function(forcing, df_co2, year_start, recycle = 20){
  year_forcing <- as.integer(format(forcing$date, "%Y"))
  year_first   <- min(year_forcing)
  if (year_start >= year_first) return(forcing)
  years_new  <- year_start:(year_first - 1)
  idx_source <- lapply(year_first + (years_new - year_start) %% recycle, \(ys) which(year_forcing == ys))
  pre <- forcing[unlist(idx_source), ]
  pre$date <- as.Date(paste0(rep(years_new, lengths(idx_source)), format(pre$date, "-%m-%d")))
  pre$co2  <- df_co2$co2[match(as.integer(format(pre$date, "%Y")), df_co2$year)]
  stopifnot(!anyNA(pre$co2))
  dplyr::bind_rows(pre, forcing)
}

#' Drivers of the runs D2 and D2_<year> for the cells of one band (cells without LUH2 data are dropped)
#'
#' @param drivers_D1 D1 drivers of the band
#' @param luh2 output of read_luh2_band() for this band, starting in year_start - 1
#' @param df_co2 data.frame(year, co2), annual global CO2 (ppm) from year_start
#' @return drivers with init_lu, luc_forcing, the init_cohort of both forest LUs, params_siml with
#'   firstyeartrend = year_start, and the forcing from year_start; attribute "luh2_check" with the
#'   LU fractions of the last year (propagated vs LUH2 states) per cell
build_drivers_D2 <- function(drivers_D1, luh2, df_co2, year_start = 1700){
  stopifnot(luh2$years_states[1] == year_start - 1, luh2$years_trans[1] == year_start - 1)
  lat  <- purrr::map_dbl(drivers_D1$site_info, \(x) x$lat)
  ilat <- vapply(lat, \(y) { i <- which(abs(luh2$lat - y) < 1e-3); if (length(i) == 1) i else NA_integer_ }, 1L)
  has_luh2 <- !is.na(ilat) & is.finite(luh2$p[cbind(pmax(ilat, 1), 1)]) & is.finite(luh2$s[cbind(pmax(ilat, 1), 1)])
  if (any(!has_luh2)) message(sprintf("D2: %i of %i cells without LUH2 data are not simulated", sum(!has_luh2), length(lat)))
  drivers <- drivers_D1[has_luh2, ]
  ilat    <- ilat[has_luh2]

  luc <- lapply(ilat, \(i) luh2_luc_cell(luh2$p[i, 1], luh2$s[i, 1], luh2$trans[i, , ]))
  ny  <- dim(luh2$trans)[2]
  drivers <- drivers |>
    dplyr::mutate(
      init_lu     = purrr::map(luc, \(x) tibble::tibble(name = c("primary", "secondary", "nonforest"), fraction = x$init)),
      luc_forcing = purrr::map(luc, \(x) x$luc),
      # initial cohorts in the forest LUs only (lu_index 0 would also put trees into the nonforest LU)
      init_cohort = purrr::map(init_cohort, \(ic) dplyr::bind_rows(dplyr::mutate(ic, lu_index = 1),
                                                                    dplyr::mutate(ic, lu_index = 2))),
      params_siml = purrr::map(params_siml, \(ps) utils::modifyList(ps, list(firstyeartrend = year_start, nyeartrend = ny))),
      forcing     = purrr::map(forcing, \(f) extend_forcing_back(f, df_co2, year_start)))
  stopifnot(all(purrr::map_int(drivers$forcing, nrow) == 365 * ny))

  # LU fractions in the last year: propagated transitions vs LUH2 states
  i_last <- match(luh2$years_trans[ny] + 1, luh2$years_states)
  attr(drivers, "luh2_check") <- tibble::tibble(
    sitename = drivers$sitename,
    primary_luh2   = luh2$p[cbind(ilat, i_last)], primary_sim   = purrr::map_dbl(luc, \(x) x$frac[ny, 1]),
    secondary_luh2 = luh2$s[cbind(ilat, i_last)], secondary_sim = purrr::map_dbl(luc, \(x) x$frac[ny, 2]))
  drivers
}
