# Post-processing of BiomeEP simulations (rsofun::runread_biomee_f) into the D-BEN Phase II (global)
# output variables.
# Protocol: data-raw/email_2026-09-17_10h36/Simulation_Protocol_D-BEN_global_08May26.docx
#           (V1.6.2, 2026-09-17), section "Output", Tables 1 and 2.
#
# The aim of the outputs below is to be able to intercompare and evaluate:
#   a. mortality rates by both stem and biomass metrics
#   b. relationships between productivity and mortality by ecosystem
#   c. relationships between size and mortality by ecosystem
#   d. forest structure by ecosystem
#
# General requirements of the protocol:
#   - netCDF, one file per variable: <model_name>_<variable_name>.nc (e.g. BiomeEP_cwood_size.nc), with
#     metadata and dimensions as in the example files (https://lu.box.com/s/6bwcz3lid8q7k974h4l21gslicwtccaw)
#   - annual values for the years 1901-2025
#   - all outputs per unit forest area (not mixed with other land-use types); forest_frac for upscaling
#   - size classes (sizeclass) by DBH (cm), each tree only in one class (e.g. <5 means 1.0-4.999), classes
#     that are not simulated are filled with zero:
#       <1, <5, <10, <15, <20, <30, <40, <50, <60, <70, <80, <90, <100, <115, <130, <150, <175, <200, <225, >=225
#   - cmort and stemmort split by mortality/turnover mechanism if possible (sum = total), only wood in C fluxes
#   - wood is reported above + below ground; D-BEN converts to above-ground wood with cwood * 0.8 (Ma et al. 2021)
#   - priority: 3 = crucial for D-BEN, 2 and 1 = optional
#     (variables marked in green in the protocol changed their definition since D-BEN Phase 1)
#
# Status: [x] implemented below, [~] implemented as approximation (see build_*()), [-] not available in BiomeEP
#
#   Table 1. Pools and structure        prio  units          dims (+ time, lat, lon)  BiomeEP
#   [x] cwood_size   wood C               3   kg C m-2       sizeclass   sapwood + heartwood (incl. branches, coarse roots)
#   [x] nstem_size   stem number          3   count ha-1     sizeclass
#   [x] forest_frac  forest fraction      2   -              -           lu_fraction (D1: 1, whole cell is natural vegetation)
#   [x] cwood        wood C               2   kg C m-2       pft
#   [~] cleaf        leaf C, annual max   2   kg C m-2       sizeclass   protocol units 'kg C m-2yr' are a typo
#   [x] cfroot       fine root C          2   kg C m-2       sizeclass   protocol table names it 'cleaf' (typo)
#   [x] cother       other vegetation C   2   kg C m-2       sizeclass   NSC + seeds
#   [x] cveg         vegetation C         1   kg C m-2       pft         all pools (= plantC)
#   [x] lai          leaf area index      1   m2 m-2         pft         end of year
#   [x] CA           crown area           1   m2 ha-1        pft
#   [x] BA           basal area           1   m2 ha-1        pft
#   [~] height       tree height          1   m              pft         ambiguous in protocol: long name '95th percentile
#                                                                        of tree height', notes 'critical tree height:
#                                                                        shortest tree in canopy layer' (both available)
#   [-] z0           roughness length     1   m              -           not simulated
#   [-] albedo       albedo               1   -              -           not simulated
#
#   Table 2. Fluxes                     prio  units          dims (+ time, lat, lon)  BiomeEP
#   [x] WBgrowth_size  gross wood growth  3   kg C m-2 yr-1  sizeclass   wood allocation (NPPwood) + wood of recruits
#   [x] WBgrowth       gross wood growth  3   kg C m-2 yr-1  pft         idem
#   [x] cmort          wood C mortality   3   kg C m-2 yr-1  sizeclass   total only (mechanisms not separable, see below)
#   [x] stemmort       stem mortality     3   count ha-1 yr-1 sizeclass  total only
#   [x] gpp            GPP                2   kg C m-2 s-1   pft         note: per second
#   [x] npp            NPP                2   kg C m-2 s-1   pft         note: per second
#   [x] nbp            NBP                2   kg C m-2 s-1   -           NPP - Rh (no fire, no harvest)
#   [-] cturnleaf      leaf turnover      2   kg C m-2 yr-1  sizeclass   not in rsofun output (only daily tile pools)
#   [-] cturnfroots    fine root turnover 2   kg C m-2 yr-1  sizeclass   not in rsofun output
#   [-] cturnother     other turnover     2   kg C m-2 yr-1  sizeclass   not in rsofun output
#   [x] BAgrowth       gross BA growth    1   m2 ha-1 yr-1   pft
#
#   (Removed from the previous (Phase 1) list in this file: cveg_size, AGB, BA_size, and Csap, Cheart, Cfroots,
#    Ccroots by PFT (now cwood, cleaf, cfroot, cother by size class), Cleafloss, Csaploss, Cheartloss, Cfroots,
#    Ccroots (now cturnleaf, cturnfroots, cturnother). GPP, NPP, NBP are now gpp, npp, nbp in kg C m-2 s-1.)
#
# [ ] TODO: write the netCDF files following the example files (dimension sizeclass, pft, time, lat, lon)
# [ ] TODO: cturnleaf, cturnfroots, cturnother: needs annual leaf/root turnover per cohort in rsofun output
# [ ] TODO: D2 (land use): select the forest LU tile and report per forest area, forest_frac from LU fractions
#
# How BiomeEP outputs map onto these variables (rsofun 722d0c5, src/*_biomee.mod.f90):
#   - output_annual_cohorts: one row per cohort and year. Pools per tree (kg C tree-1), density (tree ha-1),
#     DBH (cm), height (m), BA, dBA, Acrown, Aleaf (m2 tree-1), GPP, NPP, treeG (kg C tree-1 yr-1), fwood
#     (fraction of treeG allocated to wood). Written at the end of the year BEFORE mortality and reproduction;
#     summed over cohorts they equal output_annual_tile (checked).
#   - c_deadtrees (per cohort): C of all pools of the trees of the cohort killed at the end of the year
#     (kg C m-2 yr-1). deathrate accumulates the killed fractions of all kill events of a cohort (vegn_nat_mortality,
#     then kill_lowdensity_cohorts), so density * deathrate is wrong when a cohort is hit twice: dead stems are
#     computed as c_deadtrees / (C per tree), which is exact. The mortality mechanisms (method_mortality = "dbh":
#     background + size-dependent canopy and understory mortality; kill_lowdensity_cohorts) cannot be separated
#     from the outputs, so cmort and stemmort are totals.
#   - Recruitment: after mortality, mature canopy cohorts (cohort_can_reproduce()) turn their seeds into seedlings
#     with a fraction f_initialBSW of their C as sapwood (output_annual_tile$Seedling_C). The seedlings' NPPwood
#     is reset before it is reported, so their wood is added here (recruitC). Seedling DBH from the allometry
#     (< 1 cm with the current parameters).
#   - At most NCohortMax = 50 cohorts per year are reported; further (youngest) cohorts are missing from
#     output_annual_cohorts. check_biomee_cohorts_complete() warns about such years.
#   - year: rsofun labels years by simulation year, i.e. transient year i is reported as spinupyears + i.
#     Calendar year = year - spinupyears - 1 + firstyeartrend (checked against the forcing).


#' @example
#' res_biomee <- runread_biomee_f(drivers = drivers_biomee, makecheck = TRUE) |>
#'   tidyr::unnest_wider(data, simplify = FALSE)
#' out_DBEN <- postprocess_output_for_AI4PEX_DBEN(res_biomee, drivers_biomee)
#' out_DBEN$FLUXES$cmort
postprocess_output_for_AI4PEX_DBEN <- function(res_biomee, drivers_biomee, years = 1901:2025,
                                                   height_method = c("p95", "canopy_min")){
  site_meta <- get_biomee_site_meta(drivers_biomee)
  tile      <- tidy_biomee_tile(res_biomee, site_meta, years)
  # all simulated gridcell-years: outputs are reported for these, also where no trees are alive (as 0)
  site_years <- dplyr::distinct(tile, sitename, lon, lat, year)
  cohorts   <- tidy_biomee_cohorts(res_biomee, site_meta, years)
  check_biomee_cohorts_complete(cohorts, tile)
  # Grasses (lifeform 0) count only for cveg, lai, gpp, npp (and nbp), as in D-BEN Phase 1 (geco-bern/DBEN,
  # analysis/04_DBEN_variables.R): the size-class, wood, stem, crown and basal area outputs are for trees.
  trees     <- dplyr::filter(cohorts, lifeform != 0)
  pfts      <- sort(unique(unlist(purrr::map(site_meta$species, "pft"))))
  # PFT names (params_species$species), stored as attribute "pft_names" of the variables by PFT
  pft_names <- tidyr::unnest(dplyr::select(site_meta, species), species) |>
    dplyr::distinct(pft, pft_name) |>
    dplyr::arrange(pft)
  if (anyDuplicated(pft_names$pft)) stop("PFTs have different names across gridcells")
  add_pft_names <- \(df) {
    if ("pft" %in% names(df)) attr(df, "pft_names") <- stats::setNames(pft_names$pft_name, pft_names$pft)
    df
  }

  out <- list(
    "POOLS" = list(
      "cwood_size"    = build_cwood_size(trees, site_years),
      "nstem_size"    = build_nstem_size(trees, site_years),
      "forest_frac"   = build_forest_frac(tile),
      "cwood"         = build_cwood(trees, site_years, pfts),
      "cleaf"         = build_cleaf(trees, site_years, tile),
      "cfroot"        = build_cfroot(trees, site_years),
      "cother"        = build_cother(trees, site_years),
      "cveg"          = build_cveg(cohorts, site_years, pfts),
      "lai"           = build_lai(cohorts, site_years, pfts),
      "CA"            = build_CA(trees, site_years, pfts),
      "BA"            = build_BA(trees, site_years, pfts),
      "height"        = build_height(trees, site_years, pfts, method = height_method)
      # "z0", "albedo": not simulated
    ),
    "FLUXES" = list(
      "WBgrowth_size" = build_WBgrowth_size(trees, site_years),
      "WBgrowth"      = build_WBgrowth(trees, site_years, pfts),
      "cmort"         = build_cmort(trees, site_years),
      "stemmort"      = build_stemmort(trees, site_years),
      "gpp"           = build_gpp(cohorts, site_years, pfts),
      "npp"           = build_npp(cohorts, site_years, pfts),
      "nbp"           = build_nbp(tile),
      "BAgrowth"      = build_BAgrowth(trees, site_years, pfts)
      # "cturnleaf", "cturnfroots", "cturnother": not available, see TODO above
    )
  )
  purrr::map(out, \(vars) purrr::map(vars, add_pft_names))
}


# Size classes and constants ----

# <1cm, <5, <10, <15, <20, <30, <40, <50, <60, <70,< 80, <90, <100, <115, <130, <150, <175, <200,< 225, >=225
DBEN_size_classes_DBHcm <- c(0, 1, 5, 10, 15, 20, 30, 40, 50, 60, 70, 80, 90, 100, 115, 130, 150, 175, 200, 225, Inf)

#' @example
#' DBH_sample <- seq(0.999,5,by=0.001)[c(1,2,3,3999,4000,4001,4002)]
#' tibble(DBH = DBH_sample) |>
#'   mutate(DBH_class = DBEN_bin_DBHcm(DBH))
DBEN_bin_DBHcm <- function(x_cm){
  cut(x_cm, breaks = DBEN_size_classes_DBHcm, right = FALSE)
}
DBEN_sizeclasses <- DBEN_bin_DBHcm(utils::head(DBEN_size_classes_DBHcm, -1)) # all size classes (factor)

DBEN_secs_per_year <- 365 * 24 * 3600 # BiomeE years have 365 days


# Tidy BiomeEP outputs ----

# Per gridcell: coordinates, year labels, and parameters needed to post-process the outputs
get_biomee_site_meta <- function(drivers_biomee){
  drivers_biomee |>
    dplyr::transmute(
      sitename,
      lon            = purrr::map_dbl(site_info,   \(x) x$lon),
      lat            = purrr::map_dbl(site_info,   \(x) x$lat),
      spinupyears    = purrr::map_dbl(params_siml, \(x) x$spinupyears),
      firstyeartrend = purrr::map_dbl(params_siml, \(x) x$firstyeartrend),
      f_initialBSW   = purrr::map_dbl(params_tile, \(x) x$f_initialBSW),
      species        = purrr::map2(params_species, f_initialBSW, \(sp, f_initialBSW) tibble::tibble(
        pft          = seq_len(nrow(sp)),
        pft_name     = if ("species" %in% names(sp)) as.character(sp$species) else paste0("pft", pft),
        lifeform     = sp$lifeform,                                   # 0: grass, 1: tree
        seedlingsize = sp$seedlingsize,
        maturalage   = sp$maturalage,
        CNseed0      = sp$CNseed0,
        # DBH of a new seedling (cm), cf. dbh() in src/cohort_biomee.mod.f90 and alphaBM in interface_in_biosphere_biomee
        DBH_seedling = 100 * (pmax(0.0001, f_initialBSW * sp$seedlingsize) /
                                (sp$rho_wood * sp$taperfactor * pi/4 * sp$alphaHT))^(1/sp$thetaBM))))
}

# Relabel rsofun simulation years to calendar years and keep `years`
to_calendar_years <- function(df, site_meta, years){
  df |>
    dplyr::inner_join(dplyr::select(site_meta, sitename, lon, lat, spinupyears, firstyeartrend, f_initialBSW),
                      by = "sitename") |>
    dplyr::mutate(year = as.integer(round(year - spinupyears - 1 + firstyeartrend))) |>
    dplyr::filter(year %in% years) |>
    dplyr::select(-spinupyears, -firstyeartrend) |>
    dplyr::relocate(sitename, lon, lat, year)
}

# Annual tile output, plus the annual maximum of the daily leaf C (for cleaf)
tidy_biomee_tile <- function(res_biomee, site_meta, years){
  tile <- res_biomee |>
    dplyr::select(sitename, output_annual_tile) |>
    tidyr::unnest(output_annual_tile)
  # annual maximum of the daily leaf C, per site (unnesting the daily output of all sites of a band at once
  # would need several GB). No daily output (do_daily_diagnostics = FALSE): cleaf uses end-of-year leaf C.
  leafC_max <- if ("output_daily_tile" %in% names(res_biomee)) {
    res_biomee |>
      dplyr::transmute(sitename, leafC_max = purrr::map(output_daily_tile, \(daily) {
        if (is.null(daily) || nrow(daily) == 0) return(NULL)
        daily |>
          dplyr::group_by(year) |>
          dplyr::summarise(leafC_max = max(leafC), .groups = "drop")
      })) |>
      tidyr::unnest(leafC_max)
  } else {
    NULL
  }
  if (!is.null(leafC_max) && nrow(leafC_max) > 0) {
    tile <- dplyr::left_join(tile, leafC_max, by = c("sitename", "year"))
  } else {
    tile$leafC_max <- NA_real_
  }
  to_calendar_years(tile, site_meta, years)
}

# Annual cohort output, with derived per-cohort quantities
tidy_biomee_cohorts <- function(res_biomee, site_meta, years){
  # gridcells where all trees died have no cohort output (NULL)
  cohorts <- res_biomee |>
    dplyr::select(sitename, output_annual_cohorts) |>
    dplyr::filter(purrr::map_lgl(output_annual_cohorts, \(x) NROW(x) > 0)) |>
    tidyr::unnest(output_annual_cohorts)
  if (nrow(cohorts) == 0) { # no gridcell with trees: empty table with the columns used below
    cohorts <- tibble::as_tibble(c(list(sitename = character(0)),
                                   stats::setNames(rep(list(numeric(0)), length(biomee_cohort_columns)),
                                                   biomee_cohort_columns)))
  }
  cohorts |>
    to_calendar_years(site_meta, years) |>
    dplyr::mutate(pft = as.integer(PFT)) |>
    dplyr::left_join(tidyr::unnest(dplyr::select(site_meta, sitename, species), species),
                     by = c("sitename", "pft")) |>
    dplyr::mutate(
      sizeclass    = DBEN_bin_DBHcm(DBH),
      Cwood_tree   = sapwoodC + heartwoodC,                                 # kg C tree-1
      C_tree       = NSC + seedC + leafC + rootC + Cwood_tree,              # kg C tree-1
      nstem_dead   = dplyr::if_else(C_tree > 0, c_deadtrees / C_tree * 1e4, 0), # tree ha-1 yr-1
      NPPwood_tree = dplyr::if_else(treeG != 0, fwood * treeG, 0),          # kg C tree-1 yr-1 (fwood = NPPwood/treeG)
      # C of the seedlings recruited from the surviving trees of this cohort (kg C m-2), cf. cohort_can_reproduce()
      recruitC     = dplyr::if_else(
        layer == 1 & age > maturalage & seedC > seedlingsize & seedN > seedlingsize / CNseed0,
        (density - nstem_dead) / 1e4 * seedC, 0),
      sizeclass_seedling = DBEN_bin_DBHcm(DBH_seedling))
}

# columns of output_annual_cohorts (rsofun 722d0c5)
biomee_cohort_columns <- c(
  "year", "cID", "PFT", "layer", "density", "flayer", "DBH", "dDBH", "height", "age", "BA", "dBA", "Acrown",
  "Aleaf", "NSC", "NSN", "seedC", "leafC", "rootC", "sapwoodC", "heartwoodC", "treeG", "fseed", "fleaf",
  "froot", "fwood", "NPP", "GPP", "Rauto", "N_uptk", "N_fxed", "deathrate", "n_deadtrees", "c_deadtrees",
  "seedN", "leafN", "rootN", "sapwoodN", "heartwoodN")

# Warn if output_annual_cohorts misses cohorts (more than NCohortMax = 50 cohorts in a year). Returns, invisibly,
# per site-year the missing fractions of stems and plant C and whether the year is incomplete
check_biomee_cohorts_complete <- function(cohorts, tile, tol = 1e-4){
  chk <- cohorts |>
    dplyr::group_by(sitename, year) |>
    dplyr::summarise(stems = sum(density), plantC = sum(density / 1e4 * C_tree), .groups = "drop") |>
    dplyr::right_join(dplyr::select(tile, sitename, year, Density, plantC_tile = plantC),
                      by = c("sitename", "year")) |>
    dplyr::mutate(missing_stems = 1 - dplyr::coalesce(stems, 0) / Density,
                  missing_C     = 1 - dplyr::coalesce(plantC, 0)  / plantC_tile,
                  incomplete    = abs(missing_stems) > tol | abs(missing_C) > tol)
  bad <- dplyr::filter(chk, incomplete)
  if (nrow(bad) > 0) {
    warning(sprintf(paste0(
      "output_annual_cohorts misses cohorts (more than NCohortMax = 50 in rsofun) in %i of %i site-years: ",
      "up to %.1f%% of stems and %.2f%% of plant C. Size-class outputs are incomplete in these years: %s"),
      nrow(bad), nrow(chk), 100 * max(bad$missing_stems), 100 * max(bad$missing_C),
      paste(utils::head(paste(bad$sitename, bad$year), 10), collapse = ", ")),
      call. = FALSE)
  }
  invisible(chk)
}


# Helpers ----

# Expand df to all simulated gridcell-years (site_years) and all values of an extra dimension (...),
# so that gridcells and years without any trees (no cohort output) are reported too
complete_site_years <- function(df, site_years, ...){
  tidyr::expand_grid(site_years, ...) |>
    dplyr::left_join(dplyr::select(df, -dplyr::any_of(c("lon", "lat"))),
                     by = c("sitename", "year", names(list(...))))
}

# Sum a per-cohort quantity by size class; all size classes are reported (zero if empty)
sum_by_sizeclass <- function(cohorts, value, site_years){
  cohorts |>
    dplyr::group_by(sitename, year, sizeclass) |>
    dplyr::summarise(value = sum({{ value }}), .groups = "drop") |>
    complete_site_years(site_years, sizeclass = DBEN_sizeclasses) |>
    dplyr::mutate(value = dplyr::coalesce(value, 0))
}

# Sum a per-cohort quantity by PFT; all PFTs are reported (zero if absent)
sum_by_pft <- function(cohorts, value, site_years, pfts){
  cohorts |>
    dplyr::group_by(sitename, year, pft) |>
    dplyr::summarise(value = sum({{ value }}), .groups = "drop") |>
    complete_site_years(site_years, pft = pfts) |>
    dplyr::mutate(value = dplyr::coalesce(value, 0))
}

# Name the value column by the D-BEN variable and attach units, long name and an optional comment
# (comment: how BiomeEP computes it where this deviates from the protocol; written to the netCDF files)
DBEN_var <- function(df, name, units, long_name, comment = NULL){
  df <- dplyr::rename(df, !!name := value)
  attr(df, "units")     <- units
  attr(df, "long_name") <- long_name
  attr(df, "comment")   <- comment
  df
}

# Comments shared by several variables
DBEN_comment_wood        <- "Wood = sapwood + heartwood (stem, branches and coarse roots)."
DBEN_comment_pools       <- "End-of-year value, before mortality and recruitment."
DBEN_comment_WBgrowth    <- paste("Gross growth: C allocated to wood of the existing trees plus the wood of the seedlings",
                                  "recruited at the end of the year.")
DBEN_comment_mortality   <- paste("Total of all mortality processes in BiomeEP (background, size-dependent canopy and",
                                  "understory mortality, removal of cohorts with very low density), which cannot be",
                                  "separated in the model output.")
DBEN_comment_per_second  <- "Annual total divided by the seconds of a 365-day year."

weighted_quantile <- function(x, w, p){
  o  <- order(x)
  cw <- cumsum(w[o]) / sum(w)
  x[o][which(cw >= p)[1]]
}


# POOLS ----
# NOTE: all pools are end-of-year values before mortality (as output_annual_tile)

build_cwood_size <- function(cohorts, site_years){        # 3 cwood_size
  sum_by_sizeclass(cohorts, density / 1e4 * Cwood_tree, site_years) |>
    DBEN_var("cwood_size", "kg C m-2", "Carbon mass in (above- and below-ground) wood by size class",
             paste(DBEN_comment_wood, DBEN_comment_pools))}

build_nstem_size <- function(cohorts, site_years){        # 3 nstem_size
  sum_by_sizeclass(cohorts, density, site_years) |>
    DBEN_var("nstem_size", "count ha-1", "Stem number by size class", DBEN_comment_pools)}

build_forest_frac <- function(tile){          # 2 forest_frac
  # D1: one LU tile with lu_fraction = 1 (the whole gridcell is natural vegetation)
  tile |>
    dplyr::select(sitename, lon, lat, year, value = lu_fraction) |>
    DBEN_var("forest_frac", "-", "Fraction of gridcell covered by forest",
             "Fraction of the gridcell of the simulated land unit (D1: whole gridcell, natural vegetation).")}

build_cwood <- function(cohorts, site_years, pfts){       # 2 cwood
  sum_by_pft(cohorts, density / 1e4 * Cwood_tree, site_years, pfts) |>
    DBEN_var("cwood", "kg C m-2", "Carbon mass in (above- and below-ground) wood by PFT",
             paste(DBEN_comment_wood, DBEN_comment_pools))}

build_cleaf <- function(cohorts, site_years, tile){       # 2 cleaf (approximation)
  # Protocol: maximum during the year (deciduous PFTs have no leaves at the end of the year). BiomeEP reports
  # leaf C per cohort only at the end of the year, and the daily leaf C only per tile. Approximation: distribute
  # the annual maximum of the daily tile leaf C over the size classes in proportion to the end-of-year leaf C
  # (or to the crown area if there are no leaves at the end of the year). Exact if the end-of-year leaf C is the
  # annual maximum (evergreen stands); with deciduous PFTs among evergreens the deciduous leaves are attributed
  # to the size classes of the evergreen ones. The daily tile leaf C includes the leaves of grasses, which are
  # thereby attributed to the trees (cohorts: trees only).
  cohorts |>
    dplyr::group_by(sitename, year, sizeclass) |>
    dplyr::summarise(leafC = sum(density / 1e4 * leafC), crownarea = sum(density / 1e4 * Acrown),
                     .groups = "drop") |>
    complete_site_years(site_years, sizeclass = DBEN_sizeclasses) |>
    dplyr::mutate(leafC = dplyr::coalesce(leafC, 0), crownarea = dplyr::coalesce(crownarea, 0)) |>
    dplyr::left_join(dplyr::select(tile, sitename, year, leafC_max), by = c("sitename", "year")) |>
    dplyr::group_by(sitename, year) |>
    dplyr::mutate(weight = if (sum(leafC) > 0) leafC / sum(leafC)
                           else if (sum(crownarea) > 0) crownarea / sum(crownarea)
                           else 0 * leafC,                                       # no trees
                  value  = weight * dplyr::coalesce(leafC_max, sum(leafC))) |>
    dplyr::ungroup() |>
    dplyr::select(sitename, lon, lat, year, sizeclass, value) |>
    DBEN_var("cleaf", "kg C m-2", "Carbon mass in leaves by size class (maximum during the year)",
             paste("Approximation: annual maximum of the daily leaf C of the stand, distributed over the size classes",
                   "in proportion to the end-of-year leaf C of the trees (BiomeEP reports leaf C per tree only at the",
                   "end of the year). Exact for evergreen stands without grasses (the daily leaf C of the stand",
                   "includes the grass leaves)."))}

build_cfroot <- function(cohorts, site_years){            # 2 cfroot
  sum_by_sizeclass(cohorts, density / 1e4 * rootC, site_years) |>
    DBEN_var("cfroot", "kg C m-2", "Carbon mass in fine roots by size class", DBEN_comment_pools)}

build_cother <- function(cohorts, site_years){            # 2 cother
  # all vegetation C not in cwood, cleaf, cfroot: non-structural C and seeds
  sum_by_sizeclass(cohorts, density / 1e4 * (NSC + seedC), site_years) |>
    DBEN_var("cother", "kg C m-2", "Carbon mass in other vegetation pools by size class",
             paste("Non-structural carbon and seeds.", DBEN_comment_pools))}

build_cveg <- function(cohorts, site_years, pfts){        # 1 cveg
  # NOTE: = output_annual_tile$plantC = plabl + pseed + pleaf + proot + psapw + pwood
  sum_by_pft(cohorts, density / 1e4 * C_tree, site_years, pfts) |>
    DBEN_var("cveg", "kg C m-2", "Carbon mass in vegetation by PFT",
             paste("Wood, leaves, fine roots, non-structural carbon and seeds.", DBEN_comment_pools))}

build_lai <- function(cohorts, site_years, pfts){         # 1 lai
  sum_by_pft(cohorts, density / 1e4 * Aleaf, site_years, pfts) |>
    DBEN_var("lai", "m2 m-2", "Leaf area index by PFT", DBEN_comment_pools)}

build_CA <- function(cohorts, site_years, pfts){          # 1 CA
  sum_by_pft(cohorts, density * Acrown, site_years, pfts) |>
    DBEN_var("CA", "m2 ha-1", "Crown area by PFT", DBEN_comment_pools)}

build_BA <- function(cohorts, site_years, pfts){          # 1 BA
  sum_by_pft(cohorts, density * BA, site_years, pfts) |>
    DBEN_var("BA", "m2 ha-1", "Basal area by PFT", DBEN_comment_pools)}

build_height <- function(cohorts, site_years, pfts, method = c("p95", "canopy_min")){ # 1 height (ambiguous in protocol)
  # p95:        95th percentile of the height of all stems (protocol long name). NOTE: dominated by the
  #             numerous seedlings, e.g. ~1.3 m in Bern 2025 while the canopy is ~60 m tall.
  # canopy_min: height of the shortest tree in the canopy layer (protocol note "Critical tree height")
  # Absent PFTs are NA.
  method <- match.arg(method)
  cohorts |>
    dplyr::group_by(sitename, year, pft) |>
    dplyr::summarise(value = switch(method,
                                    p95        = weighted_quantile(height, density, 0.95),
                                    canopy_min = if (any(layer == 1)) min(height[layer == 1]) else NA_real_),
                     .groups = "drop") |>
    complete_site_years(site_years, pft = pfts) |>
    DBEN_var("height", "m", switch(method,
                                   p95        = "95th percentile of tree height by PFT",
                                   canopy_min = "Critical tree height: shortest tree in canopy layer by PFT"),
             switch(method,
                    p95        = "95th percentile of the height of all stems (weighted by stem number).",
                    canopy_min = "Height of the shortest tree in the canopy layer."))}


# FLUXES ----

build_WBgrowth_size <- function(cohorts, site_years){     # 3 WBgrowth_size
  # Gross growth: wood allocation of the existing trees (NPPwood, in their size class at the end of the year)
  # + wood of the trees recruited at the end of the year (in the size class of a seedling)
  dplyr::bind_rows(
    dplyr::transmute(cohorts, sitename, year, sizeclass,
                     value = density / 1e4 * NPPwood_tree),
    dplyr::transmute(cohorts, sitename, year, sizeclass = sizeclass_seedling,
                     value = f_initialBSW * recruitC)) |>
    sum_by_sizeclass(value, site_years) |>
    DBEN_var("WBgrowth_size", "kg C m-2 yr-1", "Woody (above- and below-ground) biomass growth by size class",
             paste(DBEN_comment_WBgrowth, "Existing trees in their size class at the end of the year, recruits in",
                   "the size class of a seedling (<1 cm)."))}

build_WBgrowth <- function(cohorts, site_years, pfts){    # 3 WBgrowth
  sum_by_pft(cohorts, density / 1e4 * NPPwood_tree + f_initialBSW * recruitC, site_years, pfts) |>
    DBEN_var("WBgrowth", "kg C m-2 yr-1", "Woody (above- and below-ground) biomass growth by PFT",
             DBEN_comment_WBgrowth)}

build_cmort <- function(cohorts, site_years){             # 3 cmort
  # wood C of the trees killed at the end of the year, total of all mortality mechanisms
  sum_by_sizeclass(cohorts, nstem_dead / 1e4 * Cwood_tree, site_years) |>
    DBEN_var("cmort", "kg C m-2 yr-1",
             "Carbon mass flux lost from (above- and below-ground) wood due to mortality by size class",
             paste("Wood C of the trees killed at the end of the year.", DBEN_comment_mortality))}

build_stemmort <- function(cohorts, site_years){          # 3 stemmort
  sum_by_sizeclass(cohorts, nstem_dead, site_years) |>
    DBEN_var("stemmort", "count ha-1 yr-1", "Stem number flux lost due to mortality by size class",
             paste("Trees killed at the end of the year.", DBEN_comment_mortality))}

build_gpp <- function(cohorts, site_years, pfts){         # 2 gpp
  sum_by_pft(cohorts, density / 1e4 * GPP / DBEN_secs_per_year, site_years, pfts) |>
    DBEN_var("gpp", "kg C m-2 s-1", "Carbon mass flux out of atmosphere due to gross primary production on land",
             DBEN_comment_per_second)}

build_npp <- function(cohorts, site_years, pfts){         # 2 npp
  sum_by_pft(cohorts, density / 1e4 * NPP / DBEN_secs_per_year, site_years, pfts) |>
    DBEN_var("npp", "kg C m-2 s-1", "Carbon mass flux out of atmosphere due to net primary production on land",
             DBEN_comment_per_second)}

build_nbp <- function(tile){                  # 2 nbp
  # GPP - Rauto - Rh (no fire, no harvest in D1); NaN as long as the soil parameters (K1, K2, ...) are NA
  tile |>
    dplyr::transmute(sitename, lon, lat, year, value = (NPP - Rh) / DBEN_secs_per_year) |>
    DBEN_var("nbp", "kg C m-2 s-1", "Carbon mass flux out of atmosphere due to net biospheric production on land",
             paste("NPP minus heterotrophic respiration (no fire or harvest simulated).", DBEN_comment_per_second))}

build_BAgrowth <- function(cohorts, site_years, pfts){    # 1 BAgrowth
  # dBA: basal area growth of each tree during the year (before mortality), i.e. gross growth
  sum_by_pft(cohorts, density * dBA, site_years, pfts) |>
    DBEN_var("BAgrowth", "m2 ha-1 yr-1", "Basal area growth by PFT",
             "Gross basal area growth of all trees during the year (before mortality), without recruits.")}
