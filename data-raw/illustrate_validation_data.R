#!/usr/bin/env Rscript
# Observations used to tune BiomeEP on the 50-cell D1 transect.
# From the project root, run Rscript data-raw/illustrate_validation_data.R
# Optional arguments are the run folder (or its basename) and output folder.
# Only base R and grid are needed. Input tables are written by
# analysis/02a_testrun_transect.R and R/compare_transect_observations.R.
#
# ForC v4.0 (Anderson-Teixeira et al. 2016, 2018, doi:10.5281/zenodo.13647060),
# FluxDataKit v3.4.2 (doi:10.5281/zenodo.14808331), ORNL DAAC NPP Multi-Biome
# (doi:10.3334/ORNLDAAC/1352) and USDA Forest Service FIA. The input tables
# already apply the site filters, unit conversions and nearest-cell matching.

library(grid)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 2L) stop("Usage: illustrate_validation_data.R [run] [output_dir]")
root <- file.path("data", "outputs_biomeEP")
run <- if (length(args)) args[1] else "029_840c89d"
src <- if (dir.exists(run)) run else file.path(root, "transect", run)
out <- if (length(args) == 2L) args[2] else file.path(root, "transect", "validation_data")

read_comparison <- function(file, columns) {
  path <- file.path(src, file)
  if (!file.exists(path)) stop("Missing transect output: ", path)
  tab <- read.csv(path, check.names = FALSE)
  if (!all(columns %in% names(tab))) stop("Unexpected column names in ", path)
  tab[columns]
}

# Use only measured values for the illustrations. The 'scored' field records
# exclusions such as Lägern ET from 009 onwards, so this also works for 005.
obs <- read_comparison("obs_comparison.csv",
                       c("label", "biome_group", "source", "variable", "obs", "scored"))
fia <- read_comparison("fia_comparison.csv", c("label", "pft", "obs_share", "n_plots"))
cells <- read_comparison("summary_cells.csv", "label")
obs$source <- sub(" .*", "", obs$source)
stopifnot(!anyDuplicated(cells$label), all(obs$label %in% cells$label),
          all(is.finite(obs$obs)), !anyNA(obs$scored))
dir.create(out, recursive = TRUE, showWarnings = FALSE)

ink <- "#142F41"
slate <- "#415B6A"
colours <- c(ForC = "#00756C", FluxDataKit = "#286CB0", ORNL = "#A45B12", FIA = "#764D91")

# Draw in points with the origin at the top left. Use 3 pixels per point to
# keep the type and grid crisp at presentation size.
figure <- function(file, width, height, draw) {
  png(file.path(out, file), width = width * 3, height = height * 3, res = 216,
      bg = "white", type = if (capabilities("cairo")) "cairo" else getOption("bitmapType"))
  on.exit(dev.off())
  grid.newpage()
  pushViewport(viewport(xscale = c(0, width), yscale = c(height, 0)))
  draw()
  popViewport()
}

label <- function(x, y, string, size, colour = ink, bold = FALSE, align = "left") {
  grid.text(string, x, y, default.units = "native", just = c(align, "centre"),
            gp = gpar(fontsize = size, fontfamily = "sans", col = colour,
                      fontface = if (bold) "bold" else "plain"))
}
bar <- function(x, y, w, h, colour) {
  grid.rect(x, y, width = w, height = h, just = c("left", "centre"),
            default.units = "native", gp = gpar(fill = colour, col = NA))
}

# Four examples per source. Scales start at zero and are independent because
# the units differ. Rio Mayo has no estimate of total NPP (one component only).
targets <- list(
  ForC = list("Aboveground biomass", "kg C m⁻²", "AGB", 25, "%.1f",
              c("Borneo", "Amazon", "Canada_boreal", "Bonanza_Creek")),
  FluxDataKit = list("Evapotranspiration", "mm yr⁻¹", "ET", 1400, "%.0f",
                     c("Paracou", "Morgan_Monroe", "Bartlett", "Imnavait")),
  ORNL = list("Net primary production", "kg C m⁻² yr⁻¹", "NPP", 1.1, "%.2f",
              c("Kade", "Walker_Branch", "Jadraas", "Toolik_Lake")),
  FIA = list("Deciduous tree share", "% of aboveground tree C", "TmD", 100, "%.0f%%",
             c("West_Virginia", "Vermont", "San_Juan", "Niwot_Ridge"))
)
titles <- c(ForC = "ForC", FluxDataKit = "FluxDataKit", ORNL = "ORNL DAAC", FIA = "US FIA")
figure("validation_targets.png", 880, 290, function() {
  for (i in seq_along(targets)) {
    source <- names(targets)[i]
    cfg <- targets[[i]]
    if (source == "FIA") {
      d <- fia[fia$pft == cfg[[3]], ]
      values <- 100 * d$obs_share
    } else {
      d <- obs[obs$source == source & obs$variable == cfg[[3]], ]
      values <- d$obs
    }
    sites <- cfg[[6]]
    values <- values[match(sites, d$label)]
    if (anyDuplicated(d$label) || anyNA(values) || any(values < 0 | values > cfg[[4]])) {
      stop("Check sites and scale for ", source, " in ", src)
    }
    sites[sites == "Canada_boreal"] <- "Boreal Canada"
    sites[sites == "Jadraas"] <- "Jädraås"
    x <- (i - 1) * 225
    col <- colours[[source]]
    bar(x, 3, 205, 3, col)
    label(x, 25, titles[[source]], 18, col, TRUE)
    label(x, 50, cfg[[1]], 13.5, bold = TRUE)
    label(x, 69, cfg[[2]], 12, slate)
    y <- seq(104, 260, by = 52)
    label(x, y, gsub("_", " ", sites), 13)
    label(x + 205, y, sprintf(cfg[[5]], values), 13.5, col, TRUE, "right")
    bar(x, y + 16, 205, 7, "#EAF0F2")
    bar(x, y + 16, 205 * values / cfg[[4]], 7, col)
  }
})

# One observation is a cell, source and variable combination. FIA shares are
# checked separately because the inventory includes managed and younger stands.
sc <- obs[obs$scored & obs$obs > 0, ]
counts <- table(sc$biome_group, factor(sc$source, levels = names(colours)[1:3]))
stopifnot(sum(counts) == nrow(sc))
counts <- counts[order(rowSums(counts), decreasing = TRUE), , drop = FALSE]
total <- rowSums(counts)
biomes <- c("temperate forest" = "Temperate forest", "boreal forest" = "Boreal forest",
            "tropical forest" = "Tropical forest", "savanna" = "Savanna",
            "desert, semi-desert" = "Desert / semi-desert", "grassland, steppe" = "Grassland / steppe",
            "mediterranean" = "Mediterranean", "tundra" = "Tundra")
stopifnot(all(rownames(counts) %in% names(biomes)))
figure("validation_coverage.png", 550, 332, function() {
  starts <- c(0, 136, 329)
  for (i in seq_along(starts)) {
    bar(starts[i], 16, 11, 11, colours[i])
    label(starts[i] + 18, 16, sprintf("%s  %d", titles[i], sum(counts[, i])), 13, bold = TRUE)
  }
  y <- seq(55, 309, length.out = length(total))
  label(0, y, biomes[rownames(counts)], 13)
  x <- rep(156, length(y))
  for (i in seq_len(ncol(counts))) {
    w <- counts[, i] * 349 / max(total)
    bar(x, y, w, 18, colours[i])
    x <- x + w
  }
  label(x + 9, y, total, 14, bold = TRUE)
})
message(sprintf("%s: %d cells, %d with observations, %d scored comparisons in %d cells, %d FIA plots.",
                basename(src), nrow(cells), length(unique(obs$label)), nrow(sc),
                length(unique(sc$label)), sum(fia$n_plots[fia$pft == "TmD"])))
message("Figures written to ", out)
