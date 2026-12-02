## Multi mode: summarise the saved outputs of several replicates (one `rep<NN>` folder each, under
## `simOutputPath`), as fireSense_summary and NRV_summary do. Files are found with `outputsDF` (row-bound
## `outputs(sim)` of the replicates) if supplied, else by searching `simOutputPath`; replicates are identified
## with SpaDES.core's dirnamesFromSet() and repFiles().

## the files each replicate's single mode saves, which multi mode reads
.multiTables <- c(byYear = "gmcsSummaryByYear.csv", byYearSpecies = "gmcsSummaryByYearSpecies.csv")
.multiMaps <- c(overall = "gmcsMapOverall.tif", speciesGrowth = "gmcsMapSpeciesGrowth.tif",
                speciesMortality = "gmcsMapSpeciesMortality.tif", mortModifier = "gmcsMapMortModifier.tif")

#' Locate each replicate's output folder
#'
#' @param files paths of the replicates' files (e.g. `outputsDF$file`), or `character()` to search `simOutputPath`.
#' @param simOutputPath folder holding the `rep<NN>` folders.
#' @param reps replicate numbers.
#' @return a named character vector of replicate folders, names the replicate numbers.
#' @keywords internal
.repDirs <- function(files, simOutputPath, reps) {
  pattern <- paste(c(.multiTables, .multiMaps), collapse = "|")
  if (!length(files))
    files <- as.character(fs::dir_ls(simOutputPath, regexp = pattern, recurse = 1, type = "file"))
  files <- grep(pattern, files, value = TRUE)
  if (!length(files)) stop("gmcsSummary (multi): no replicate outputs under ", simOutputPath)
  dirs <- SpaDES.core::dirnamesFromSet(files, reps, leafOnly = FALSE)
  missing <- setdiff(as.character(reps), names(dirs))
  if (length(missing)) stop("gmcsSummary (multi): no outputs for replicate(s) ", paste(missing, collapse = ", "),
                            " under ", simOutputPath)
  dirs[as.character(reps)]
}

#' Read and combine the replicates' tables
#'
#' @param repDirs output of `.repDirs()`.
#' @param file one of `.multiTables`.
#' @return a `data.table` of all replicates, with a `rep` column.
#' @keywords internal
.readRepTables <- function(repDirs, file) {
  f <- SpaDES.core::repFiles(repDirs, file)
  missing <- !file.exists(f)
  if (any(missing)) stop("gmcsSummary (multi): missing ", paste(f[missing], collapse = ", "))
  data.table::rbindlist(parallel::mclapply(seq_along(f), function(i) {
    data.table::fread(f[i])[, rep := as.integer(names(repDirs)[i])]
  }), use.names = TRUE, fill = TRUE)
}

#' Spread across replicates of the annual summaries
#'
#' @param dt output of `.readRepTables()`.
#' @param by grouping columns besides `year` (e.g. `speciesCode`).
#' @param vars summary columns.
#' @return a `data.table` with, per group, year and variable, the mean and the 5th, 50th and 95th percentiles
#'   across replicates, and the number of replicates.
#' @keywords internal
.acrossReps <- function(dt, by = character(), vars = c("median_growthPred", "median_mortPred", "mean_growthPred",
                                                       "mean_mortPred", "mortModifier")) {
  vars <- intersect(vars, names(dt))
  long <- data.table::melt(dt, id.vars = c("rep", "year", by), measure.vars = vars, variable.name = "variable")
  long[, .(mean = mean(value, na.rm = TRUE), q05 = stats::quantile(value, 0.05, na.rm = TRUE, names = FALSE),
           q50 = stats::quantile(value, 0.5, na.rm = TRUE, names = FALSE),
           q95 = stats::quantile(value, 0.95, na.rm = TRUE, names = FALSE), nReps = data.table::uniqueN(rep)),
       by = c(by, "year", "variable")]
}

#' Mean and SD across replicates of the per-pixel maps
#'
#' @param repDirs output of `.repDirs()`.
#' @param file one of `.multiMaps`.
#' @return a list of two `SpatRaster`s, `mean` and `sd`, with the layers of the replicates' maps.
#' @keywords internal
.mapsAcrossReps <- function(repDirs, file) {
  f <- SpaDES.core::repFiles(repDirs, file)
  f <- f[file.exists(f)]
  if (!length(f)) return(NULL)
  rs <- lapply(f, terra::rast)
  lays <- Reduce(intersect, lapply(rs, names))
  out <- lapply(c(mean = "mean", sd = "sd"), function(fun) {
    r <- terra::rast(lapply(lays, function(l) terra::app(terra::rast(lapply(rs, `[[`, l)), fun = fun, na.rm = TRUE)))
    names(r) <- lays
    r
  })
  out
}

#' Time-series figures across replicates
#'
#' Ribbons show the 5-95% spread across replicates; the line is the median across replicates.
#'
#' @param acr output of `.acrossReps()` (by year), with `variable`.
#' @param accSp output of `.acrossReps(by = "speciesCode")`.
#' @param outDir folder for the figures.
#' @param caption subtitle.
#' @return the file paths.
#' @keywords internal
.plotAcrossReps <- function(acr, accSp, outDir, caption) {
  labs <- c(median_growthPred = "Growth (% of climate-normal growth), median over cohorts",
            median_mortPred = "Mortality change (g/m2/yr vs climate normal), median over cohorts",
            mortModifier = "Mortality (% of LandR mortality without climate effect)")
  keep <- names(labs)
  ref <- c(median_growthPred = 100, median_mortPred = 0, mortModifier = 100)
  base <- function(d) {
    d <- d[variable %in% keep]
    d[, label := factor(labs[as.character(variable)], levels = labs)]
    d[, ref := ref[as.character(variable)]]
    d
  }
  a <- base(data.table::copy(acr))
  p1 <- ggplot2::ggplot(a, ggplot2::aes(year)) +
    ggplot2::geom_hline(ggplot2::aes(yintercept = ref), linetype = "dashed", colour = "grey40") +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = q05, ymax = q95), alpha = 0.25, fill = "steelblue") +
    ggplot2::geom_line(ggplot2::aes(y = q50)) +
    ggplot2::facet_wrap(~label, scales = "free_y", ncol = 1) +
    ggplot2::labs(x = "Year", y = NULL, title = paste0("Across ", max(a$nReps), " replicates (median, 5-95%)"),
                  subtitle = caption) +
    ggplot2::theme_minimal()
  f1 <- file.path(outDir, "multi_ModelsOverTime.png")
  ggplot2::ggsave(f1, p1, width = 9, height = 9, dpi = 150)
  files <- f1
  for (v in c("median_growthPred", "median_mortPred")) {
    s <- data.table::copy(accSp)[variable == v]
    if (!nrow(s)) next
    sz <- .facetSize(length(unique(s$speciesCode)))
    p <- ggplot2::ggplot(s, ggplot2::aes(year)) +
      ggplot2::geom_hline(yintercept = ref[[v]], linetype = "dashed", colour = "grey40") +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = q05, ymax = q95), alpha = 0.25, fill = "steelblue") +
      ggplot2::geom_line(ggplot2::aes(y = q50)) +
      ggplot2::facet_wrap(~speciesCode, scales = "free_y", ncol = sz$ncol) +
      ggplot2::labs(x = "Year", y = labs[[v]], subtitle = caption,
                    title = paste0("By species, across ", max(s$nReps), " replicates (median, 5-95%)")) +
      ggplot2::theme_minimal()
    f <- file.path(outDir, paste0("multi_species_", sub("median_", "", v), ".png"))
    ggplot2::ggsave(f, p, width = sz$width, height = sz$height, dpi = 150)
    files <- c(files, f)
  }
  files
}

#' Multi mode: summarise the replicates
#'
#' @param sim the simList.
#' @return the simList, with `gmcsAcrossReps`, `gmcsAcrossRepsSpecies` and the files registered.
#' @keywords internal
InitMulti <- function(sim) {
  outRoot <- P(sim)$simOutputPath
  files <- if (NROW(sim$outputsDF)) sim$outputsDF$file else character()
  repDirs <- .repDirs(files, outRoot, P(sim)$reps)
  message("gmcsSummary (multi): ", length(repDirs), " replicates under ", outRoot)
  byYear <- .readRepTables(repDirs, .multiTables[["byYear"]])
  byYearSp <- .readRepTables(repDirs, .multiTables[["byYearSpecies"]])
  sim$gmcsAcrossReps <- .acrossReps(byYear)
  sim$gmcsAcrossRepsSpecies <- .acrossReps(byYearSp, by = "speciesCode")
  for (d in c("gmcsAcrossReps", "gmcsAcrossRepsSpecies")) .addRunMeta(sim[[d]], P(sim))

  figDir <- reproducible::checkPath(file.path(outRoot, "figures", currentModule(sim)), create = TRUE)
  caption <- .runLabel(P(sim)$.studyAreaName, byYear$year, P(sim)$climateScenario, P(sim)$summaryInterval,
                       paste0(P(sim)$.runName, " (", length(repDirs), " reps)"))
  out <- c(file.path(outRoot, "gmcsAcrossReps.csv"), file.path(outRoot, "gmcsAcrossRepsSpecies.csv"))
  data.table::fwrite(sim$gmcsAcrossReps, out[1])
  data.table::fwrite(sim$gmcsAcrossRepsSpecies, out[2])
  out <- c(out, .plotAcrossReps(sim$gmcsAcrossReps, sim$gmcsAcrossRepsSpecies, figDir, caption))
  for (nm in names(.multiMaps)) {
    m <- .mapsAcrossReps(repDirs, .multiMaps[[nm]])
    if (is.null(m)) next
    for (stat in names(m)) {
      f <- file.path(outRoot, sub("\\.tif$", paste0("_", stat, "AcrossReps.tif"), .multiMaps[[nm]]))
      terra::metags(m[[stat]]) <- c(studyAreaName = .studyAreaLabel(P(sim)$.studyAreaName),
                                    climateScenario = .labelOrUnknown(P(sim)$climateScenario),
                                    reps = paste(names(repDirs), collapse = ","),
                                    statistic = paste(stat, "across replicates of each replicate's mean over years"))
      terra::writeRaster(m[[stat]], f, overwrite = TRUE)
      out <- c(out, f)
    }
  }
  registerOutputs(out, sim)
}
