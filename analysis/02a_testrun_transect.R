# Test run on a transect of 25 cells across the biomes, to check a setup before a global run of step 02:
# simulation D1 with the parameters of R/params_biomeEP.R (as step 02: set_params_biomee(), FLDCAP per cell from
# the whc of Stocker et al. 2023) and the rsofun of renv.lock, and the D-BEN postprocessing of step 02.
# The cells (`transect_cells` below) are those of the transect test of the rsofun branch DBEN_global_biogeography
# (analysis/DBEN_global_transect/transect_cells.csv).
#
# Usage, from the project root (renv), inside srun or with sbatch analysis/02a_testrun_transect.sh:
#   Rscript analysis/02a_testrun_transect.R <label> [--ref <label>] [--summary-only]
#   <label>         name of this run: outputs in data/outputs_biomeEP/transect/<label>/
#   --ref <label>   compare with an earlier run (its res.rds), in the tables and figures
#   --summary-only  only redo the tables and figures from the saved res.rds of <label>
# Environment: SLURM_CPUS_PER_TASK (cells in parallel; default 1), DIR_DRIVERS (D1 driver bands of step 01;
#   default data/drivers_biomeEP/D1). The cells are read once from the bands and cached in
#   data/outputs_biomeEP/transect/drivers_transect_D1.rds (read again when a band file is newer).
# Outputs in data/outputs_biomeEP/transect/<label>/:
#   summary.txt        the tables printed by this script: climate and soil, simulated state and fluxes (mean of
#                      the last 10 years), comparison with --ref, NaN check of the D-BEN outputs
#   summary_cells.csv  per cell: climate 1991-2020 of the forcing, simulated state and fluxes (mean of the last 10 years)
#   summary_pfts.csv   per cell and PFT: plant C (mean of the last 10 years)
#   transect.png       per cell: plant C by PFT, GPP, soil C and NBP (--ref: totals of the reference as points)
#   timeseries.png     per cell: plant C and soil C of the whole run, spin-up included (--ref: the reference in grey)
#   res.rds            rsofun output (without daily output), with the provenance of the run (attribute)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(rsofun)
})
source(here::here("R/params_biomeEP.R"))                      # set_params_biomee(), biomee_provenance()
source(here::here("R/lapply_pinned.R"))                       # lapply_pinned(): parallel, workers pinned to CPUs
source(here::here("R/postprocess_output_for_AI4PEX_DBEN.R"))  # D-BEN outputs, as in step 02

# Settings ----
args <- commandArgs(trailingOnly = TRUE)
summary_only <- "--summary-only" %in% args
args  <- setdiff(args, "--summary-only")
i_ref <- match("--ref", args)
ref   <- if (is.na(i_ref)) NA_character_ else args[i_ref + 1]
if (!is.na(i_ref)) args <- args[-c(i_ref, i_ref + 1)]
stopifnot(length(args) <= 1, is.na(i_ref) || !is.na(ref))
label   <- if (length(args) == 1) args[1] else "test"
ncores  <- max(as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", 1)), 1)
dir_drivers <- Sys.getenv("DIR_DRIVERS", here::here("data", "drivers_biomeEP", "D1"))
dir_base    <- here::here("data", "outputs_biomeEP", "transect")
dir_out     <- file.path(dir_base, label)
file_cache  <- file.path(dir_base, "drivers_transect_D1.rds")
dir.create(dir_out, recursive = TRUE, showWarnings = FALSE)
if (!is.na(ref) && !file.exists(file.path(dir_base, ref, "res.rds"))) stop("no run '", ref, "' in ", dir_base)

transect_cells <- tibble::tribble(
  ~label,           ~biome,                  ~lon,    ~lat,
  "Amazon",         "tropical rainforest",   -60.25,  -3.25,
  "Congo",          "tropical rainforest",    23.75,   0.25,
  "Borneo",         "tropical rainforest",   114.25,   0.75,
  "BCI",            "tropical moist forest", -79.75,   9.25,
  "Cerrado",        "savanna",               -47.75, -15.75,
  "Miombo",         "savanna",                28.25, -13.25,
  "N_Australia",    "savanna",               132.25, -14.25,
  "Sahel",          "dry savanna",             2.25,  13.25,
  "Sahara",         "desert",                  5.25,  25.25,
  "Atacama",        "desert",                -70.25, -24.25,
  "C_Australia",    "desert",                133.75, -23.75,
  "Gobi",           "semi-desert",           105.25,  42.25,
  "Kazakh_steppe",  "steppe",                 70.25,  50.25,
  "Kansas",         "grassland",             -98.25,  38.75,
  "Spain",          "mediterranean",          -3.75,  40.25,
  "California",     "mediterranean",        -120.25,  37.25,
  "SE_China",       "subtropical forest",    113.25,  26.25,
  "E_USA",          "temperate forest",      -84.25,  38.25,
  "Bern",           "temperate forest",        7.75,  46.75,
  "BIA",            "temperate forest",       23.75,  52.75,
  "FIN",            "boreal forest",          23.25,  62.25,
  "Canada_boreal",  "boreal forest",        -105.25,  55.25,
  "Yakutia",        "boreal forest",         129.75,  62.25,
  "Canada_tundra",  "tundra",               -100.25,  67.75,
  "Taymyr",         "tundra",                100.25,  72.25) |>
  mutate(sitename = sprintf("grid_LON_%+08.3f_LAT_%+08.3f", lon, lat))
species <- params_biomee$params_species$species

# Drivers of the transect cells (cached) ----
files_band <- file.path(dir_drivers, sprintf("drivers_biomeEP_D1_LON_%+08.3f.rds", sort(unique(transect_cells$lon))))
cache_ok   <- file.exists(file_cache) &&
  setequal(readRDS(file_cache)$sitename, transect_cells$sitename) &&
  all(file.mtime(files_band[file.exists(files_band)]) < file.mtime(file_cache))
if (!cache_ok) {
  if (!all(file.exists(files_band))) {
    stop("missing driver bands (run step 01, or set DIR_DRIVERS): ", paste(files_band[!file.exists(files_band)], collapse = " "))
  }
  message("reading the transect cells from ", length(files_band), " driver bands in ", dir_drivers)
  drivers_cells <- bind_rows(lapply(files_band, \(f) {
    band <- readRDS(f)
    cl   <- transect_cells$sitename[sprintf("drivers_biomeEP_D1_LON_%+08.3f.rds", transect_cells$lon) == basename(f)]
    if (!all(cl %in% band$sitename)) stop("cells not in ", basename(f), ": ", paste(setdiff(cl, band$sitename), collapse = " "))
    select(filter(band, sitename %in% cl), sitename, site_info, forcing)
  }))
  dir.create(dir_base, recursive = TRUE, showWarnings = FALSE)
  saveRDS(drivers_cells, file_cache)
}
drivers <- readRDS(file_cache)
drivers <- set_params_biomee(drivers[match(transect_cells$sitename, drivers$sitename), ])   # as step 02

# climate 1991-2020 of the forcing: annual mean, coldest and warmest month, GDD5, precipitation, VPD
climate <- drivers |>
  select(sitename, forcing) |>
  unnest(forcing) |>
  filter(date >= as.Date("1991-01-01"), date <= as.Date("2020-12-31")) |>
  mutate(year = as.integer(format(date, "%Y")), month = as.integer(format(date, "%m"))) |>
  group_by(sitename, year, month) |>
  summarise(gdd5 = sum(pmax(temp - 5, 0)), temp = mean(temp), prec = sum(rain) * 86400, vpd = mean(vpd),
            .groups = "drop") |>
  group_by(sitename, year) |>
  summarise(MAT = mean(temp), Tc = min(temp), Tw = max(temp), GDD5 = sum(gdd5), MAP = sum(prec), VPD = mean(vpd),
            .groups = "drop") |>
  group_by(sitename) |>
  summarise(across(c(MAT, Tc, Tw, GDD5, MAP, VPD), mean)) |>
  left_join(tibble(sitename = drivers$sitename,
                   whc = purrr::map_dbl(drivers$params_tile, "FLDCAP") * params_soil_whc$depth_mm),
            by = "sitename")

# Run ----
if (summary_only) {
  res <- readRDS(file.path(dir_out, "res.rds"))
} else {
  message(sprintf("transect '%s': %i cells on %i cores, rsofun %s", label, nrow(drivers), ncores,
                  substr(biomee_provenance()$rsofun, 1, 7)))
  t0  <- Sys.time()
  res <- lapply_pinned(seq_len(nrow(drivers)), \(i) {
    t <- system.time(r <- runread_biomee_f(drivers = drivers[i, ], makecheck = TRUE))[["elapsed"]]
    r <- unnest_wider(r, data, simplify = FALSE)
    r$output_daily_tile <- NULL
    r$elapsed_s <- t
    r
  }, ncores = ncores)
  failed <- vapply(res, \(r) inherits(r, "try-error") || is.null(r), logical(1))
  if (any(failed)) stop("failed cells: ", paste(drivers$sitename[failed], collapse = " "), "\n",
                        if (inherits(res[failed][[1]], "try-error")) res[failed][[1]])
  res <- bind_rows(res)
  attr(res, "provenance") <- biomee_provenance()
  saveRDS(res, file.path(dir_out, "res.rds"))
  message(sprintf("%i cells in %.1f min", nrow(res), as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}

# Summaries: mean of the last 10 years ----
summarise_run <- function(res) {
  last10 <- \(df) filter(df, year > max(year) - 10)
  tile <- res |>
    select(sitename, output_annual_tile) |>
    unnest(output_annual_tile) |>
    group_by(sitename) |>
    last10() |>
    summarise(GPP = mean(GPP), NPP = mean(NPP), Rh = mean(Rh), NBP = mean(NPP - Rh), plantC = mean(plantC),
              soilC = mean(soilC), LAI = mean(LAI), Transp = mean(Transp), Evap = mean(Evap), Runoff = mean(Runoff),
              .groups = "drop")
  cohorts <- res |> select(sitename, output_annual_cohorts) |> unnest(output_annual_cohorts)
  max_cohorts <- cohorts |> count(sitename, year) |> group_by(sitename) |> summarise(max_cohorts = max(n))
  pfts <- cohorts |>
    group_by(sitename) |>
    last10() |>
    ungroup() |>
    mutate(pft = species[PFT], C = density / 1e4 * (NSC + seedC + leafC + rootC + sapwoodC + heartwoodC)) |>
    group_by(sitename, pft) |>
    summarise(plantC = sum(C) / 10, .groups = "drop") |>
    complete(sitename = transect_cells$sitename, pft = species, fill = list(plantC = 0)) |>
    arrange(match(sitename, transect_cells$sitename), match(pft, species))
  dominant <- pfts |>
    group_by(sitename) |>
    summarise(dominant = if (sum(plantC) > 0) {
      o <- order(-plantC)[1:2]
      paste(sprintf("%s %.0f%%", sub("^PFT([0-9])_(.*)$", "\\2\\1", pft[o]), 100 * plantC[o] / sum(plantC))[plantC[o] > 0],
            collapse = ", ")
    } else "-", .groups = "drop")
  cells <- transect_cells |>
    left_join(tile, by = "sitename") |>
    left_join(dominant, by = "sitename") |>
    left_join(max_cohorts, by = "sitename") |>
    left_join(select(res, sitename, any_of("elapsed_s")), by = "sitename")
  list(cells = cells, pfts = pfts)
}
s <- summarise_run(res)
s$cells <- left_join(s$cells, climate, by = "sitename")
write.csv(mutate(select(s$cells, -sitename), across(where(is.numeric), \(x) signif(x, 4))),
          file.path(dir_out, "summary_cells.csv"), row.names = FALSE)
write.csv(mutate(left_join(s$pfts, select(transect_cells, sitename, label), by = "sitename"),
                 plantC = signif(plantC, 4)), file.path(dir_out, "summary_pfts.csv"), row.names = FALSE)
if (!is.na(ref)) {
  res_ref <- readRDS(file.path(dir_base, ref, "res.rds"))
  s_ref   <- summarise_run(res_ref)
}

# D-BEN outputs of step 02, from the D1 output (forest = all of the cell): NaN check
dben <- suppressWarnings(postprocess_output_for_AI4PEX_DBEN(res, drivers))
dben_vars  <- c(dben$POOLS, dben$FLUXES)   # one table per variable, its values in the column of its name
dben_check <- bind_rows(lapply(names(dben_vars), \(nm) {
  v <- dben_vars[[nm]][[nm]]
  tibble(variable = nm, n = length(v), n_nan = sum(is.na(v)), min = suppressWarnings(min(v, na.rm = TRUE)),
         max = suppressWarnings(max(v, na.rm = TRUE)))
}))

# Tables (to the console and summary.txt) ----
fmt <- function(df, digits) {   # numbers rounded to `digits` decimals per column (named vector), as text
  for (nm in intersect(names(digits), names(df))) df[[nm]] <- formatC(df[[nm]], format = "f", digits = digits[[nm]])
  as.data.frame(df)
}
provenance <- attr(res, "provenance")
options(width = 250)
sink(file.path(dir_out, "summary.txt"), split = TRUE)
cat(sprintf("Transect '%s': D1, %i cells; rsofun %s, DBEN_global %s\n", label, nrow(res),
            substr(provenance$rsofun %||% "?", 1, 7), provenance$git %||% "?"))
pb <- provenance$params_biomee %||% params_biomee   # parameters of the run (with --summary-only: not of the file)
p  <- pb$params_species
cat(sprintf("P-model: kphio %s, kphio_par_a %s, kphio_par_b %s, beta %s, kc_jmax %s; water: soilm_thetastar %s mm, soilm_betao %s\n",
            p$kphio[1], p$kphio_par_a[1], p$kphio_par_b[1], p$beta[1], p$kc_jmax[1], p$soilm_thetastar[1], p$soilm_betao[1]))
pt <- pb$params_tile
cat(sprintf("Soil: K1 %s, K2 %s, K_nitrogen %s, MLmixRatio %s, etaN %s\n", pt$K1, pt$K2, pt$K_nitrogen, pt$MLmixRatio, pt$etaN))

cat("\nClimate 1991-2020 (forcing) and soil: MAT, Tc, Tw (coldest, warmest month) deg C, GDD5, MAP mm yr-1, VPD Pa,",
    "\nwhc mm (FLDCAP * 2000 mm)\n")
print(fmt(select(s$cells, label, biome, lat, lon, MAT, Tc, Tw, GDD5, MAP, VPD, whc),
          c(lat = 2, lon = 2, MAT = 1, Tc = 1, Tw = 1, GDD5 = 0, MAP = 0, VPD = 0, whc = 0)), row.names = FALSE)

cat("\nSimulated, mean of the last 10 years: GPP, NPP, Rh, NBP (NPP - Rh) kg C m-2 yr-1; plant C, soil C kg C m-2;",
    "\nLAI; Transp, Evap, Runoff mm yr-1; dominant PFTs (share of plant C); most cohorts in a year; run time s\n")
print(fmt(select(s$cells, label, GPP, NPP, Rh, NBP, plantC, soilC, LAI, Transp, Evap, Runoff, dominant, max_cohorts,
                 any_of("elapsed_s")),
          c(GPP = 2, NPP = 2, Rh = 2, NBP = 3, plantC = 1, soilC = 1, LAI = 2, Transp = 0, Evap = 0, Runoff = 0,
            elapsed_s = 0)), row.names = FALSE)
# cells whose rsofun output turns NaN (spin-up included): first simulation year and the variables NaN in it
for (k in seq_len(nrow(res))) {
  a <- res$output_annual_tile[[k]][, c("GPP", "NPP", "Rauto", "Rh", "plantC", "NSC", "soilC", "Transp")]
  bad <- which(rowSums(is.na(a)) > 0)
  if (length(bad) > 0) {
    cat(sprintf("NOTE: NaN in the rsofun output of %s from simulation year %i (%s)\n",
                transect_cells$label[match(res$sitename[k], transect_cells$sitename)],
                res$output_annual_tile[[k]]$year[bad[1]], paste(names(a)[is.na(unlist(a[bad[1], ]))], collapse = ", ")))
  }
}

if (!is.na(ref)) {
  cat(sprintf("\nComparison with '%s' (rsofun %s, DBEN_global %s): reference -> this run, mean of the last 10 years\n",
              ref, substr(attr(res_ref, "provenance")$rsofun %||% "?", 1, 7), attr(res_ref, "provenance")$git %||% "?"))
  arrow <- \(a, b, d) sprintf("%s -> %s", formatC(a, format = "f", digits = d), formatC(b, format = "f", digits = d))
  rel   <- \(a, b) ifelse(abs(a) > 1e-6, sprintf("%+.0f%%", 100 * (b / a - 1)), ifelse(abs(b) > 1e-6, "new", "-"))
  cmp <- s$cells |>
    select(sitename, label, GPP, plantC, soilC, NBP, LAI, dominant) |>
    left_join(select(s_ref$cells, sitename, GPP_r = GPP, plantC_r = plantC, soilC_r = soilC, NBP_r = NBP, LAI_r = LAI,
                     dominant_r = dominant), by = "sitename") |>
    transmute(label, dGPP = rel(GPP_r, GPP), dplantC = rel(plantC_r, plantC), GPP = arrow(GPP_r, GPP, 2),
              plantC = arrow(plantC_r, plantC, 1), soilC = arrow(soilC_r, soilC, 1), NBP = arrow(NBP_r, NBP, 3),
              LAI = arrow(LAI_r, LAI, 2), dominant = paste(dominant_r, "->", dominant)) |>
    relocate(dGPP, .after = GPP) |>
    relocate(dplantC, .after = plantC)
  print(as.data.frame(cmp), row.names = FALSE, right = FALSE)
}

cat("\nD-BEN outputs (postprocessing of step 02, all years and cells): values, NaN/NA, range (height: NA for absent PFTs)\n")
print(mutate(as.data.frame(dben_check), across(c(min, max), \(x) formatC(x, format = "g", digits = 4))), row.names = FALSE)
nan_vars <- setdiff(dben_check$variable[dben_check$n_nan > 0], "height")
if (length(nan_vars) > 0) cat("NOTE: NaN/NA in", paste(nan_vars, collapse = ", "), "\n")
sink()

# Figures ----
pft_palette <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
pft_colors  <- stats::setNames(pft_palette[seq_along(species)], species)
cell_levels <- rev(paste0(transect_cells$label, " (", transect_cells$biome, ")"))
cell_name   <- \(sitename) factor(paste0(transect_cells$label, " (", transect_cells$biome, ")")[match(sitename, transect_cells$sitename)],
                                  levels = cell_levels)
title <- paste0("Transect '", label, "'", if (!is.na(ref)) paste0(" (points: '", ref, "')"),
                ", mean of the last 10 years; rsofun ", substr(provenance$rsofun %||% "?", 1, 7),
                ", DBEN_global ", provenance$git %||% "?")
bar_panel <- function(var, xlab, fill = "grey45") {
  d <- mutate(s$cells, cell = cell_name(sitename))
  g <- ggplot(d, aes(x = .data[[var]], y = cell)) + geom_col(fill = fill) + geom_vline(xintercept = 0, linewidth = 0.2) +
    labs(x = xlab, y = NULL) + theme_bw() + theme(axis.text.y = element_blank())
  if (!is.na(ref)) g <- g + geom_point(data = mutate(s_ref$cells, cell = cell_name(sitename)), shape = 1, size = 1.8)
  g
}
p_c <- s$pfts |>
  filter(plantC > 0) |>
  mutate(cell = cell_name(sitename), pft = factor(pft, levels = species)) |>
  ggplot(aes(x = plantC, y = cell, fill = pft)) +
  geom_col(color = "white", linewidth = 0.2) +
  scale_fill_manual(values = pft_colors, drop = FALSE) +
  scale_y_discrete(drop = FALSE) +
  labs(x = "plant C (kg C m-2)", y = NULL, fill = "PFT") +
  theme_bw()
if (!is.na(ref)) p_c <- p_c + geom_point(data = mutate(s_ref$cells, cell = cell_name(sitename)), aes(x = plantC, y = cell),
                                         inherit.aes = FALSE, shape = 1, size = 1.8)
p <- patchwork::wrap_plots(p_c, bar_panel("GPP", "GPP (kg C m-2 yr-1)"), bar_panel("soilC", "soil C (kg C m-2)", "#8c6d31"),
                           bar_panel("NBP", "NBP (kg C m-2 yr-1)", "#3b7d3b"),
                           nrow = 1, widths = c(3, 1, 1, 1), guides = "collect") +
  patchwork::plot_annotation(title = title)
ggsave(file.path(dir_out, "transect.png"), p, width = 4000, height = 2000, units = "px")

series <- function(res, run) {
  res |>
    select(sitename, output_annual_tile) |>
    unnest(output_annual_tile) |>
    select(sitename, year, `plant C` = plantC, `soil C` = soilC) |>
    pivot_longer(c(`plant C`, `soil C`), names_to = "pool", values_to = "C") |>
    mutate(run = run)
}
ts <- bind_rows(series(res, label), if (!is.na(ref)) series(res_ref, ref)) |>
  mutate(cell = factor(transect_cells$label[match(sitename, transect_cells$sitename)], levels = transect_cells$label),
         run = factor(run, levels = c(label, if (!is.na(ref)) ref)))
p_ts <- ggplot(ts, aes(x = year, y = C, color = pool, linetype = run, alpha = run)) +
  geom_line(linewidth = 0.3) +
  geom_vline(xintercept = params_biomee$params_siml$spinupyears, linewidth = 0.2, linetype = 3) +
  facet_wrap(~cell, scales = "free_y", ncol = 5) +
  scale_color_manual(values = c(`plant C` = "#008a17", `soil C` = "#8c6d31")) +
  scale_linetype_manual(values = stats::setNames(c("solid", "dashed")[seq_along(levels(ts$run))], levels(ts$run))) +
  scale_alpha_manual(values = stats::setNames(c(1, 0.5)[seq_along(levels(ts$run))], levels(ts$run))) +
  labs(x = "simulation year (dotted: end of the spin-up)", y = "kg C m-2", color = NULL, linetype = NULL, alpha = NULL,
       title = paste0("Transect '", label, "'", if (!is.na(ref)) paste0(" (dashed: '", ref, "')"), "; rsofun ",
                      substr(provenance$rsofun %||% "?", 1, 7), ", DBEN_global ", provenance$git %||% "?")) +
  theme_bw() + theme(legend.position = "bottom")
ggsave(file.path(dir_out, "timeseries.png"), p_ts, width = 3600, height = 3000, units = "px")
message("outputs in ", dir_out)
