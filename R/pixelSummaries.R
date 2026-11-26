## Per-pixel summaries of GMCS predictions.
##
## Each year the cohort-level predictions in `sim$gmcsPredictions` are collapsed to one value per
## pixelGroup, matched to pixels through `pixelGroupMap`, and added to running sums (pixelGroups are
## re-made as the simulation proceeds, so they cannot be averaged across years; pixels can).
## Units: growth is a % of the growth predicted under the climate normal (100 = no change);
## mortality is the change in mortality (g/m2/yr) relative to the climate normal.
## The mortality modifier is the LandR mortality applied (including the climate effect) as a % of the LandR
## mortality without the climate effect, as a ratio of sums over cohorts and years (100 = no change).


#' Study area label
#'
#' @param x the `.studyAreaName` parameter.
#' @return `x`, or `"unnamed study area"` if it is missing.
#' @keywords internal
.studyAreaLabel <- function(x) {
  if (length(x) != 1 || is.na(x) || !nzchar(x)) "unnamed study area" else as.character(x)
}

#' Value for a label, or "not recorded"
#'
#' @param x a parameter value.
#' @return a single string.
#' @keywords internal
.labelOrUnknown <- function(x) {
  if (length(x) != 1 || is.na(x) || !nzchar(as.character(x))) "not recorded" else as.character(x)
}

## Stored with the GCM and SSP, which this module only records and never uses
.climateLabelNote <- paste("climateGCM and climateSSP are labels only (gmcsSummary parameters, expected to match",
                           "canClimateData); gmcsSummary does not use them to select climate data")

#' Add run metadata columns to a summary table
#'
#' @param dt a `data.table`, modified by reference.
#' @param params the module parameters (`P(sim)`).
#' @return `dt`, invisibly.
#' @keywords internal
.addRunMeta <- function(dt, params) {
  dt[, `:=`(runName = .labelOrUnknown(params$.runName),
            studyAreaName = .studyAreaLabel(params$.studyAreaName),
            climateGCM = .labelOrUnknown(params$climateGCM),
            climateSSP = .labelOrUnknown(params$climateSSP),
            summaryInterval = params$summaryInterval)]
  invisible(dt)
}

#' Label stating the study area, years and climate scenario, for figure subtitles
#'
#' @param studyAreaName the `.studyAreaName` parameter.
#' @param years the simulation years summarised.
#' @param gcm,ssp the `climateGCM` and `climateSSP` parameters (labels only).
#' @param interval the `summaryInterval` parameter.
#' @param runName the `.runName` parameter; shown first if given.
#' @return a single string.
#' @keywords internal
.runLabel <- function(studyAreaName, years, gcm = NA, ssp = NA, interval = 1, runName = NA) {
  yr <- if (length(years)) paste(range(years), collapse = "-") else "no years"
  if (!is.null(interval) && !is.na(interval) && interval > 1) yr <- paste0(yr, " (every ", interval, " yr)")
  run <- if (length(runName) == 1 && !is.na(runName) && nzchar(runName)) paste0("Run: ", runName, " | ") else ""
  paste0(run, "Study area: ", .studyAreaLabel(studyAreaName), " | ", yr,
         " | climate: ", .labelOrUnknown(gcm), " SSP", .labelOrUnknown(ssp),
         " | results apply to this study area and scenario only")
}

## Maximum panel columns in multi-panel figures; more makes the text too small to read
.maxPanelCols <- 3

#' Size of a faceted ggplot figure
#'
#' @param n number of panels.
#' @param ncol number of columns (at most `.maxPanelCols`).
#' @param panelW,panelH panel width and height (inches).
#' @param extraH extra height for titles and the x-axis title.
#' @return a list with `ncol`, `width` and `height`.
#' @keywords internal
.facetSize <- function(n, ncol = .maxPanelCols, panelW = 4.3, panelH = 3, extraH = 1.3) {
  ncol <- max(1L, min(ncol, n))
  list(ncol = ncol, width = panelW * ncol + 1.5, height = panelH * ceiling(n / ncol) + extraH)
}

#' Biomass-weighted mean
#'
#' Falls back to the unweighted mean when the weights sum to zero.
#'
#' @param x numeric values.
#' @param w non-negative weights.
#' @return a single number.
#' @keywords internal
.wmean <- function(x, w) {
  sw <- sum(w)
  if (is.na(sw) || sw <= 0) mean(x) else sum(x * w) / sw
}

#' Age class definitions
#'
#' @param ageClassBreaks ascending ages (years) that separate age classes. Classes include their lower
#'   bound, so `c(50, 120)` gives `<50`, `50-120` (50 up to, not including, 120) and `120+`.
#' @return a list with `breaks` (for `cut`), `labels` (for plot titles) and `names` (layer name suffixes).
#' @keywords internal
.ageClassDefs <- function(ageClassBreaks) {
  b <- sort(unique(ageClassBreaks))
  stopifnot(length(b) >= 1, all(is.finite(b)), all(b > 0))
  n <- length(b)
  mid <- if (n > 1) list(paste0(b[-n], "-", b[-1]), paste0(b[-n], "to", b[-1])) else list(NULL, NULL)
  list(breaks = c(-Inf, b, Inf),
       labels = c(paste0("<", b[1]), mid[[1]], paste0(b[n], "+")),
       names = paste0("age_", c(paste0("lt", b[1]), mid[[2]], paste0(b[n], "plus"))))
}

#' Names of the layers in the per-pixel rasters
#'
#' @param species character vector of species codes.
#' @inheritParams .ageClassDefs
#' @return a named list of character vectors: `overall`, `speciesGrowth`, `speciesMortality`,
#'   `ageGrowth`, `ageMortality`, and the overall + species + age-class layers of
#'   `mortBase` (LandR mortality without the climate effect) and `mortApplied` (with it).
#' @keywords internal
.pixelLayerNames <- function(species, ageClassBreaks) {
  ac <- .ageClassDefs(ageClassBreaks)
  allLevels <- function(prefix) c(prefix, paste0(prefix, "_", species), paste0(prefix, "_", ac$names))
  list(overall = c("growth", "mortality"),
       speciesGrowth = paste0("growth_", species),
       speciesMortality = paste0("mortality_", species),
       ageGrowth = paste0("growth_", ac$names),
       ageMortality = paste0("mortality_", ac$names),
       mortBase = allLevels("mortBase"),
       mortApplied = allLevels("mortApplied"))
}

#' Collapse cohort predictions to one row per pixelGroup
#'
#' Growth is the biomass-weighted mean of `growthPred`. LandR.CS gives every cohort of a species in a
#' pixelGroup the same `growthPred`, so the weighting only matters when combining species or age
#' classes. Mortality is the sum of `mortPred` (g/m2), i.e. the stand-level (or species-level, or
#' age-class-level) total. Only cohorts that were modelled should be supplied.
#'
#' If `mortLandR` (the mortality Biomass_core applied, which already includes `mortPred`) is present,
#' sums of the applied mortality and of the mortality without the climate effect are returned too. The
#' latter is `max(0, mortLandR - mortPred)`, which is exact unless Biomass_core floored mortality at 0
#' or capped it at `B + aNPPAct` (both rare).
#'
#' @param dt cohort-level predictions with `pixelGroup`, `speciesCode`, `age`, `B`, `growthPred`, `mortPred`,
#'   and optionally `mortLandR`.
#' @inheritParams .ageClassDefs
#' @return a `data.table` with `pixelGroup` and one column per layer (see `.pixelLayerNames()`);
#'   columns are missing for species or age classes that are absent.
#' @keywords internal
.pixelGroupStats <- function(dt, ageClassBreaks = c(50, 120)) {
  ac <- .ageClassDefs(ageClassBreaks)
  dt <- data.table::as.data.table(dt)
  if (!"mortLandR" %in% names(dt)) dt[, mortLandR := NA_real_]
  dt <- dt[, .(pixelGroup, speciesCode, age, B, growthPred, mortPred, mortLandR)]
  if (!nrow(dt)) return(data.table::data.table(pixelGroup = integer()))
  dt[, ageClass := cut(age, breaks = ac$breaks, labels = ac$names, right = FALSE)]
  dt[, mortBase := pmax(0, mortLandR - mortPred)]
  summ <- function(groupBy) dt[, .(growth = .wmean(growthPred, B), mortality = sum(mortPred),
                                   mortBase = sum(mortBase), mortApplied = sum(mortLandR)), by = groupBy]
  vv <- c("growth", "mortality", "mortBase", "mortApplied")

  overall <- summ("pixelGroup")
  sp <- data.table::dcast(summ(c("pixelGroup", "speciesCode")), pixelGroup ~ speciesCode,
                          value.var = vv, sep = "_")
  age <- data.table::dcast(summ(c("pixelGroup", "ageClass")), pixelGroup ~ ageClass,
                           value.var = vv, sep = "_")
  Reduce(function(a, b) merge(a, b, by = "pixelGroup", all = TRUE), list(overall, sp, age))
}

#' Set up the running per-pixel sums
#'
#' @param pixelGroupMap the `SpatRaster` of pixelGroups. Pixels with a pixelGroup now are tracked.
#' @param species character vector of all species codes (layers are fixed for the whole simulation).
#' @inheritParams .ageClassDefs
#' @return a list holding the tracked `cells`, and per-cell, per-layer running sums (`sum`) and the
#'   number of years with a value (`n`).
#' @keywords internal
.initPixelAccum <- function(pixelGroupMap, species, ageClassBreaks) {
  cells <- which(!is.na(terra::values(pixelGroupMap, mat = FALSE)))
  layers <- unlist(.pixelLayerNames(species, ageClassBreaks), use.names = FALSE)
  dn <- list(NULL, layers)
  list(cells = cells, layers = layers, species = species, ageClassBreaks = ageClassBreaks,
       sum = matrix(0, length(cells), length(layers), dimnames = dn),
       n = matrix(0L, length(cells), length(layers), dimnames = dn),
       years = numeric())
}

#' Add one year of pixelGroup statistics to the running per-pixel sums
#'
#' @param acc the list made by `.initPixelAccum()`.
#' @param pixelGroupMap the current `SpatRaster` of pixelGroups.
#' @param stats output of `.pixelGroupStats()` for the current year.
#' @param year the simulation year.
#' @return `acc`, updated.
#' @keywords internal
.updatePixelAccum <- function(acc, pixelGroupMap, stats, year) {
  pg <- terra::values(pixelGroupMap, mat = FALSE)
  untracked <- sum(!is.na(pg)) - sum(!is.na(pg[acc$cells]))
  if (untracked > 0)
    warning("gmcsSummary: ", untracked, " pixel(s) have a pixelGroup in ", year,
            " but did not in the first summarized year, and are not included in the per-pixel maps",
            call. = FALSE)
  stats <- data.table::copy(stats)
  for (nm in setdiff(acc$layers, names(stats))) data.table::set(stats, j = nm, value = NA_real_)
  vals <- as.matrix(stats[match(pg[acc$cells], stats$pixelGroup), acc$layers, with = FALSE])
  ok <- !is.na(vals)
  vals[!ok] <- 0
  acc$sum <- acc$sum + vals
  acc$n <- acc$n + ok
  acc$years <- c(acc$years, year)
  acc
}

#' Build the per-pixel rasters from the running sums
#'
#' @inheritParams .updatePixelAccum
#' @return a list of `SpatRaster`s: `overall` (growth, mortality), `speciesGrowth`, `speciesMortality`,
#'   `ageGrowth`, `ageMortality` (each the mean over the years with a value; `NA` where there
#'   was none), `mortModifier` (100 * sum of applied / sum of no-climate LandR mortality, over cohorts and
#'   years; layers `mortMod`, `mortMod_<species>`, `mortMod_<ageClass>`) and `yearsN` (the number of years
#'   with a value, for every accumulated layer).
#' @keywords internal
.finalizePixelMaps <- function(acc, pixelGroupMap) {
  toRaster <- function(v, l) {
    full <- rep(NA_real_, terra::ncell(pixelGroupMap))
    full[acc$cells] <- v
    r <- terra::rast(pixelGroupMap)
    terra::values(r) <- full
    names(r) <- l
    r
  }
  mkRaster <- function(layers, asMean) {
    terra::rast(lapply(layers, function(l) {
      v <- if (asMean) {
        x <- acc$sum[, l] / acc$n[, l]
        x[acc$n[, l] == 0L] <- NA_real_
        x
      } else as.numeric(acc$n[, l])
      toRaster(v, l)
    }))
  }
  nm <- .pixelLayerNames(acc$species, acc$ageClassBreaks)
  meanGroups <- c("overall", "speciesGrowth", "speciesMortality", "ageGrowth", "ageMortality")
  out <- lapply(nm[meanGroups], mkRaster, asMean = TRUE)
  out$mortModifier <- terra::rast(unname(Map(function(base, applied) {
    b <- acc$sum[, base]
    v <- 100 * acc$sum[, applied] / b
    v[acc$n[, base] == 0L | !(b > 0)] <- NA_real_
    toRaster(v, sub("^mortBase", "mortMod", base))
  }, nm$mortBase, nm$mortApplied)))
  out$yearsN <- mkRaster(acc$layers, asMean = FALSE)
  out
}

#' Draw maps into the current plot layout
#'
#' The colour scale is centred (growth on 100, mortality change on 0) and shared by all layers, so
#' that layers of one measure are comparable.
#'
#' @param r a `SpatRaster` whose layers share units.
#' @param center value at the middle of the colour scale.
#' @param titles one title per layer, which should include the units (they are not repeated in a legend title,
#'   as a legend title collides with long plot titles).
#' @param rev reverse the palette (so that red means *more* of the measure).
#' @keywords internal
.drawMaps <- function(r, center, titles, rev = FALSE) {
  {
    # 1st-99th percentile, so a few extreme pixels (e.g. ratios with a near-zero denominator) don't wash out
    # the scale; values beyond it get the end colours (fill_range)
    q <- stats::quantile(terra::values(r, mat = FALSE), c(0.01, 0.99), na.rm = TRUE, names = FALSE)
    m <- suppressWarnings(max(abs(q - center), na.rm = TRUE))
    if (!is.finite(m) || m == 0) m <- 1
    range <- center + c(-m, m)
    pal <- grDevices::hcl.colors(100, "RdBu", rev = rev)
  }
  # NA (no data) is drawn grey, so it is distinguishable from the white of "no climate effect"
  for (i in seq_len(terra::nlyr(r)))
    terra::plot(r[[i]], range = range, fill_range = TRUE, col = pal, colNA = "grey80",
                main = titles[i], cex.main = 0.9)
}

#' Save the per-pixel maps as figures
#'
#' Growth and mortality have different units, so every panel title states its units.
#' Mortality-change maps are stand-level totals (g/m2/yr summed over cohorts), not per-cohort means.
#' Layers with no data (e.g., species that never occur in the study area) are left out.
#'
#' @param maps output of `.finalizePixelMaps()`.
#' @inheritParams .updatePixelAccum
#' @param outDir directory for the figures.
#' @param caption text written across the top of every figure (e.g., from `.runLabel()`).
#' @return the file paths, invisibly.
#' @keywords internal
.plotPixelMaps <- function(maps, acc, outDir, caption = NULL) {
  growthUnits <- "% of climate-normal growth"
  mortUnits <- "g/m2/yr vs climate normal"
  ac <- .ageClassDefs(acc$ageClassBreaks)
  hasData <- function(r) as.numeric(terra::global(r, "notNA")[[1]]) > 0
  levelLabels <- c("All cohorts", acc$species, paste("Age", ac$labels))

  # panel size follows the study area's shape, so tall, narrow areas don't leave most of each panel blank
  asp <- terra::nrow(maps$overall) / terra::ncol(maps$overall)
  pw <- 3.6
  ph <- min(9, max(3.5, pw * asp * 0.8 + 1))
  openPng <- function(file, nr, nc) {
    grDevices::png(file, width = pw * nc, height = ph * nr + 0.4, units = "in", res = 150)
    graphics::par(mfrow = c(nr, nc), mar = c(2, 2, 3.2, 4.5), cex.axis = 0.8, oma = c(0, 0, 1.6, 0))
  }
  addCaption <- function() if (!is.null(caption)) graphics::mtext(caption, side = 3, outer = TRUE, line = 0.3, cex = 0.9)
  panels <- function(file, r, labels, center, rev, ncols = .maxPanelCols) {
    keep <- hasData(r)
    if (!any(keep)) return(NULL)
    r <- r[[which(keep)]]
    nc <- min(ncols, terra::nlyr(r))
    nr <- ceiling(terra::nlyr(r) / nc)
    openPng(file, nr, nc)
    on.exit(grDevices::dev.off())
    .drawMaps(r, center, labels[keep], rev)
    addCaption()
    file
  }
  gT <- function(what) paste0(what, "\nGrowth (", growthUnits, ")")
  mT <- function(what) paste0(what, "\nMortality change (", mortUnits, ")")
  modT <- function(what) paste0(what, "\nMortality (% of LandR mortality without climate effect)")

  files <- character()
  if (any(hasData(maps$overall))) {
    f <- file.path(outDir, "map_overall.png")
    openPng(f, 1, 3)
    .drawMaps(maps$overall[["growth"]], 100, gT("Mean, all cohorts"))
    .drawMaps(maps$overall[["mortality"]], 0, mT("Mean stand-level total"), rev = TRUE)
    .drawMaps(maps$mortModifier[["mortMod"]], 100, modT("All cohorts"), rev = TRUE)
    addCaption()
    grDevices::dev.off()
    files <- c(files, f)
  }
  nAge <- length(ac$labels)
  modSpp <- seq_len(1 + length(acc$species))  # overall + species; age-class layers go to map_ageClass.png
  files <- c(files,
    panels(file.path(outDir, "map_species_growth.png"), maps$speciesGrowth,
           gT(acc$species), 100, FALSE),
    panels(file.path(outDir, "map_species_mortality.png"), maps$speciesMortality,
           mT(paste(acc$species, "(species total)")), 0, TRUE),
    panels(file.path(outDir, "map_mortality_modifier.png"), maps$mortModifier[[modSpp]],
           modT(levelLabels[modSpp]), 100, TRUE))

  # all age-class maps in one figure: one row per measure, one column per age class. Each row has its own
  # colour scale, because the measures have different units
  ageRows <- list(list(r = maps$ageGrowth, t = gT(paste("Age", ac$labels)), center = 100, rev = FALSE),
                  list(r = maps$ageMortality, t = mT(paste("Age", ac$labels, "(class total)")), center = 0, rev = TRUE),
                  list(r = maps$mortModifier[[length(modSpp) + seq_len(nAge)]], t = modT(paste("Age", ac$labels)),
                       center = 100, rev = TRUE))
  ageRows <- Filter(function(x) any(hasData(x$r)), ageRows)
  if (length(ageRows)) {
    f <- file.path(outDir, "map_ageClass.png")
    openPng(f, length(ageRows), nAge)
    for (x in ageRows) {
      # draw every column, so the rows stay aligned even if an age class has no data
      for (i in seq_len(nAge)) {
        if (hasData(x$r[[i]])) .drawMaps(x$r[[i]], x$center, x$t[i], x$rev) else graphics::plot.new()
      }
    }
    addCaption()
    grDevices::dev.off()
    files <- c(files, f)
  }
  invisible(files)
}

#' Per-species climate bounds from the PSP training data
#'
#' @param psp the PSP model data (one row per plot measurement), with a species column and climate columns.
#' @param vars climate variables to bound.
#' @param probs lower and upper quantiles that define the training range.
#' @param speciesCol name of the species column in `psp`.
#' @return a `data.table` with `speciesCode`, `var`, `lo`, `hi`; species `".all"` holds the bounds over all
#'   species, used for species absent from the PSP data.
#' @keywords internal
.climateBounds <- function(psp, vars, probs = c(0.01, 0.99), speciesCol = "Species") {
  psp <- data.table::as.data.table(psp)
  vars <- intersect(vars, names(psp))
  one <- function(d, sp) data.table::rbindlist(lapply(vars, function(v) {
    q <- stats::quantile(as.numeric(d[[v]]), probs, na.rm = TRUE, names = FALSE)
    data.table::data.table(speciesCode = sp, var = v, lo = q[1], hi = q[2])
  }))
  data.table::rbindlist(c(lapply(split(psp, by = speciesCol), function(d) one(d, as.character(d[[speciesCol]][1]))),
                          list(one(psp, ".all"))))
}

#' Weighted quantiles
#'
#' Interpolates on the cumulative weights; `NA` values and zero weights are dropped (unweighted if all are zero).
#'
#' @param x numeric values.
#' @param w non-negative weights.
#' @param probs probabilities.
#' @return numeric vector, one value per `probs`.
#' @keywords internal
.wquantile <- function(x, w, probs) {
  ok <- !is.na(x) & !is.na(w) & w >= 0
  x <- x[ok]; w <- w[ok]
  if (!length(x)) return(rep(NA_real_, length(probs)))
  if (sum(w) <= 0) w <- rep(1, length(x)) else { x <- x[w > 0]; w <- w[w > 0] }
  if (length(x) == 1L) return(rep(x, length(probs)))
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- (cumsum(w) - w / 2) / sum(w)
  stats::approx(cw, x, xout = probs, rule = 2, ties = "ordered")$y
}

#' Position of cohort climate within each species' training range
#'
#' Rescales each climate variable so that the species' lower bound is 0% and its upper bound 100%
#' (values outside the training range fall below 0 or above 100). Species without their own bounds
#' use the `".all"` bounds.
#'
#' @param dt cohort-level predictions with `speciesCode`, `B` and the climate columns in `bounds`.
#' @param bounds output of `.climateBounds()`.
#' @param probs quantiles to report.
#' @return a `data.table` with `speciesCode` (including `"All species"`), `var`, and one column per quantile
#'   (`q05`, `q25`, ...), biomass-weighted.
#' @keywords internal
.climateRangeQuantiles <- function(dt, bounds, probs = c(0.05, 0.25, 0.5, 0.75, 0.95)) {
  sp <- as.character(dt$speciesCode)
  sp[!sp %in% unique(bounds$speciesCode)] <- ".all"
  long <- data.table::rbindlist(lapply(unique(bounds$var), function(v) {
    b <- bounds[var == v]
    i <- match(sp, b$speciesCode)
    data.table::data.table(speciesCode = as.character(dt$speciesCode), var = v, B = as.numeric(dt$B),
                           pct = 100 * (as.numeric(dt[[v]]) - b$lo[i]) / (b$hi[i] - b$lo[i]))
  }))
  qn <- sprintf("q%02d", round(100 * probs))
  summ <- function(d, by) d[, stats::setNames(as.list(.wquantile(pct, B, probs)), qn), by = by]
  out <- rbind(summ(long, c("speciesCode", "var")),
               summ(long, "var")[, speciesCode := "All species"], use.names = TRUE)
  out[, var := factor(var, levels = unique(bounds$var))]
  out[]
}

#' Plot cohort climate relative to the PSP training range
#'
#' One panel per climate variable; y is the position within each species' training range (0-100% is
#' inside it). Writes two figures: one line per species (annual medians, smoothed), and all species pooled
#' (annual medians, with 25-75% and 5-95% ribbons, smoothed).
#'
#' @param rq `data.table` of `.climateRangeQuantiles()` output, with a `year` column.
#' @param outDir directory for the figures.
#' @param probsLabel label of the quantiles that define the training range, for the y-axis title.
#' @param caption figure subtitle (e.g., from `.runLabel()`).
#' @return the file paths, invisibly.
#' @keywords internal
.plotClimateRange <- function(rq, outDir, probsLabel = "1st-99th", caption = NULL) {
  yLab <- paste0("Position within PSP training range (%; 0-100 = ", probsLabel, " percentile)")
  band <- ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = 100, alpha = 0.12, fill = "grey30")
  nYrs <- length(unique(rq$year))
  fs <- .facetSize(length(unique(rq$var)))
  smooth <- function(...) if (nYrs >= 5) ggplot2::geom_smooth(..., method = "loess", formula = y ~ x, se = FALSE)
  base <- list(band, ggplot2::geom_hline(yintercept = c(0, 100), linetype = "dashed", colour = "grey40"),
               ggplot2::facet_wrap(~var, scales = "free_y", ncol = fs$ncol), ggplot2::theme_minimal(),
               ggplot2::labs(x = "Year", y = yLab, subtitle = caption))

  f1 <- file.path(outDir, "climateRange_bySpecies.png")
  p1 <- ggplot2::ggplot(rq[speciesCode != "All species"], ggplot2::aes(year, q50, colour = speciesCode)) +
    base + ggplot2::geom_point(size = 0.6, alpha = 0.4) + smooth(linewidth = 0.8) +
    ggplot2::labs(title = "Biomass-weighted median climate of modelled cohorts, by species", colour = NULL)
  ggplot2::ggsave(f1, p1, width = fs$width + 1.5, height = fs$height, dpi = 150) # + legend

  f2 <- file.path(outDir, "climateRange_allSpecies.png")
  p2 <- ggplot2::ggplot(rq[speciesCode == "All species"], ggplot2::aes(year)) + base +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = q05, ymax = q95), alpha = 0.15, fill = "steelblue") +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = q25, ymax = q75), alpha = 0.3, fill = "steelblue") +
    ggplot2::geom_point(ggplot2::aes(y = q50), size = 0.6) + smooth(ggplot2::aes(y = q50), colour = "black") +
    ggplot2::labs(title = paste("Climate of modelled cohorts relative to their species' training range",
                                "(biomass-weighted; ribbons 25-75% and 5-95%)"))
  ggplot2::ggsave(f2, p2, width = fs$width, height = fs$height, dpi = 150)
  invisible(c(f1, f2))
}
