defineModule(sim, list(
  name = "gmcsSummary",
  description = "Summarize and plot GMCS mortality and growth predictions produced by Biomass_core",
  keywords = c("LandR", "LandR.CS", "GMCS"),
  authors = c(
    person("Jonathan", "Van Elslander", email = "jonathan.vanelslander@nrcan-rncan.gc.ca", role = c("aut", "cre")),
    person(c("Ian", "MS"), "Eddy", email = "ian.eddy@nrcan-rncan.gc.ca", role = "ctb")
  ),
  childModules = character(0),
  version = list(gmcsSummary = "0.4.0"),
  timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year",
  citation = list("citation.bib"),
  documentation = list("README.md", "gmcsSummary.Rmd"),
  loadOrder = list(after = c("Biomass_core")),
  reqdPkgs = list(
    ## dirnamesFromSet() named by replicate id, repFiles(), registerOutputs()
    "PredictiveEcology/SpaDES.core@development (>= 3.2.1.9077)",
    "data.table",
    "fs",
    "ggplot2",
    "parallel",
    "reproducible",
    "terra"
  ),
  parameters = rbind(
    #defineParameter("paramName", "paramClass", value, min, max, "parameter description"),
    defineParameter(".studyAreaName", "character", NA_character_, NA, NA,
                    desc = paste("Name of the study area (and scenario) the results refer to. Added as a column to every",
                                 "summary table, as metadata to the rasters, and as a subtitle to every figure, so results",
                                 "are not mistaken for a different (or larger) area. Usually set in `.globals`.")),
    defineParameter(".runName", "character", NA_character_, NA, NA,
                    desc = paste("Name of the run (e.g. study area, climate scenario and replicate), as used by",
                                 "Biomass_core and gmcsDataPrep. Recorded in the summary tables, raster metadata and",
                                 "figure subtitles. Usually set in `.globals`; the run's outputs are expected in a",
                                 "folder of this name.")),
    defineParameter("mode", "character", "single", NA, NA,
                    desc = paste("'single': run within a simulation, summarising each year and saving the tables, maps",
                                 "and figures at `end(sim)`.",
                                 "'multi': summarise the saved outputs of several replicates (`reps`, in `rep<NN>`",
                                 "folders under `simOutputPath`) in tables, maps (mean and SD across replicates) and",
                                 "figures.")),
    defineParameter("climateScenario", "character", NA_character_, NA, NA,
                    desc = paste("LABELLING ONLY: the climate scenario, GCM and SSP, e.g. 'CNRM-ESM2-1_SSP370', as in",
                                 "fireSense_summary. Recorded in the tables, raster metadata and figure subtitles; it does",
                                 "not select or change any climate data.")),
    defineParameter("reps", "integer", 1L:10L, 1L, NA,
                    desc = paste("Replicate numbers to summarize (multi mode). Files are read with `mclapply`;",
                                 "set `options(mc.cores = )` to run in parallel.")),
    defineParameter("simOutputPath", "character", outputPath(sim), NA, NA,
                    desc = paste("Directory holding the replicate output directories (`rep<NN>`), and where multi-mode",
                                 "tables, maps and figures are written. Not part of the event cache key."),
                    cacheKey = FALSE),
    defineParameter(".neverCache", "character", c("init", "Summarizing", "save_single"), NA, NA,
                    desc = "Events that are never cached: they read or write files."),
    defineParameter("summaryInterval", "numeric", 1, 1, NA,
                    desc = paste("Years between summaries. Summaries (tables, per-pixel means, climate ranges) use",
                                 "the years start, start + summaryInterval, ..., up to end; e.g. 10 in a long run",
                                 "averages one year in ten rather than every year.")),
    defineParameter("plotYears", "numeric", NA, NA, NA,
                    desc = "Years to include in the summary plots. NA uses all available years."),
    defineParameter("ageClassBreaks", "numeric", c(50, 120), 1, NA,
                    desc = paste("Ages (years) that separate the age classes used in the per-pixel age-class maps.",
                                 "Classes include their lower bound, so the default gives <50, 50-120 and 120+.")),
    defineParameter("climateRangeProbs", "numeric", c(0.01, 0.99), 0, 1,
                    desc = paste("Lower and upper quantiles of each species' PSP training data (`PSPmodelData`) that",
                                 "define its climate range (0 and 100% in the climate-range figures). Species absent",
                                 "from the PSP data use the range over all species."))
  ),
  inputObjects = bindrows(
    #expectsInput("objectName", "objectClass", "input object description", sourceURL, ...),
    expectsInput(objectName = "outputsDF", objectClass = "data.table",
                 desc = paste("Optional; multi mode. `outputs(sim)` of all replicates, row-bound. Its `file` column",
                              "locates the replicates' tables and maps. If missing, `simOutputPath` is searched.")),
    expectsInput(objectName = "gmcsPredictions", objectClass = "list",
                 desc = paste("Raw cohort-level GMCS predictions produced by Biomass_core.",
                              "Note that these predictions are capped by default and thus",
                              "likely obfuscate outliers and errors in the data.",
                              "Units: `growthPred` is a % of the growth predicted under the climate normal;",
                              "`mortPred` is the change in mortality (g/m2) per YEAR relative to the climate normal,",
                              "because the models are fitted to annual rates. Run Biomass_core with a 1-year time step.")),
    expectsInput(objectName = "pixelGroupMap", objectClass = "SpatRaster",
                 desc = paste("Raster of pixelGroups from Biomass_core, used to place the cohort-level",
                              "predictions on the landscape.")),
    expectsInput(objectName = "cohortData", objectClass = "data.table",
                 desc = paste("Cohort data from Biomass_core. Its `mortality` column (which already includes",
                              "`mortPred`) is used for the mortality-modifier maps.")),
    expectsInput(objectName = "PSPmodelData", objectClass = "data.table",
                 desc = paste("PSP data used to fit the GMCS models (gmcsDataPrep); defines each species' climate",
                              "range for the climate-range figures. If absent, they are not made."))
  ),
  outputObjects = bindrows(
    createsOutput(objectName = "gmcsSummaryByYear", objectClass = "data.table",
                  desc = paste("Year-level summaries of GMCS predictions.")),
    createsOutput(objectName = "gmcsSummaryByYearSpecies", objectClass = "data.table",
                  desc = paste("Species-by-year summaries of GMCS predictions.")),
    
    createsOutput(objectName = "GMCS summary figures", objectClass = "png",
                  desc = paste("Time-series and species-faceted summary plots of median",
                               "GMCS mortality and growth predictions.")),
    createsOutput(objectName = "gmcsPixelAccum", objectClass = "list",
                  desc = "Running per-pixel sums of the annual predictions (internal)."),
    createsOutput(objectName = "gmcsMapOverall", objectClass = "SpatRaster",
                  desc = paste("Per-pixel mean over years of growth (% of the growth predicted under the climate normal)",
                               "and mortality (change in g/m2/yr relative to the climate normal); layers `growth`, `mortality`.")),
    createsOutput(objectName = "gmcsMapSpeciesGrowth", objectClass = "SpatRaster",
                  desc = "Per-pixel mean annual growth (% of normal), one layer per species."),
    createsOutput(objectName = "gmcsMapSpeciesMortality", objectClass = "SpatRaster",
                  desc = "Per-pixel mean annual mortality change (g/m2/yr vs normal), one layer per species."),
    createsOutput(objectName = "gmcsMapAgeGrowth", objectClass = "SpatRaster",
                  desc = "Per-pixel mean annual growth (% of normal), one layer per age class (see `ageClassBreaks`)."),
    createsOutput(objectName = "gmcsMapAgeMortality", objectClass = "SpatRaster",
                  desc = "Per-pixel mean annual mortality change (g/m2/yr vs normal), one layer per age class."),
    createsOutput(objectName = "gmcsMapMortModifier", objectClass = "SpatRaster",
                  desc = paste("Per-pixel mortality applied (incl. the climate effect) as a % of LandR mortality without",
                               "it: 100 * sum over cohorts and years of applied / no-climate mortality. Layers `mortMod`,",
                               "`mortMod_<species>`, `mortMod_<ageClass>`.")),
    createsOutput(objectName = "gmcsClimateBounds", objectClass = "data.table",
                  desc = "Per-species climate bounds (from `PSPmodelData`) that define the training range."),
    createsOutput(objectName = "gmcsClimateRange", objectClass = "data.table",
                  desc = paste("Biomass-weighted quantiles (q05-q95) of modelled cohorts' climate, as a % of their",
                               "species' training range (0-100 = inside), by year, species (and `All species`) and",
                               "climate variable. Saved as CSV and plotted.")),
    createsOutput(objectName = "gmcsAcrossReps", objectClass = "data.table",
                  desc = paste("Multi mode: by year and summary variable, the mean and 5th, 50th and 95th percentiles",
                               "across replicates. Saved as `gmcsAcrossReps.csv` in `simOutputPath`.")),
    createsOutput(objectName = "gmcsAcrossRepsSpecies", objectClass = "data.table",
                  desc = "Multi mode: as `gmcsAcrossReps`, by species. Saved as `gmcsAcrossRepsSpecies.csv`."),
    createsOutput(objectName = "gmcsMapYearsN", objectClass = "SpatRaster",
                  desc = "Number of years contributing to each layer of the per-pixel means, same layer names.")
  )
))


doEvent.gmcsSummary <- function(sim, eventTime, eventType) {
  switch(
    eventType,
    init = {
      if (P(sim)$mode == "single") {
        # mortPred is an annual rate (g/m2/yr); a longer simulation time unit would under-state mortality
        if (!identical(tolower(sub("s$", "", timeunit(sim))), "year"))
          warning("gmcsSummary: the simulation time unit is '", timeunit(sim), "', but GMCS growth and mortality ",
                  "predictions are annual rates (mortality in g/m2/yr); the summaries and maps assume 1-year steps.",
                  call. = FALSE)
        sim <- scheduleEvent(sim, start(sim), module = "gmcsSummary", eventType = "Summarizing", eventPriority = .last())
        ## later priority than the final Summarizing event, so the last year is included
        sim <- scheduleEvent(sim, end(sim), module = "gmcsSummary", eventType = "save_single", eventPriority = .last() + 1)
      } else if (P(sim)$mode == "multi") {
        ## NOTE: don't load simLists -- slow and unreliable; the replicates' saved files are read instead
        sim <- InitMulti(sim)
      } else {
        stop("gmcsSummary: `mode` must be 'single' or 'multi'")
      }
    },
    
    Summarizing = {
      
      if (is.null(sim$gmcsPredictions) || length(sim$gmcsPredictions) == 0) {
        stop("sim$gmcsPredictions not found or empty.")
      }
      
      gmcs_dt <- data.table::rbindlist(sim$gmcsPredictions,
                                       fill = TRUE, use.names = TRUE, idcol = "predictionGroup")
      
      stopifnot(all(c("pixelGroup", "speciesCode", "age", "B", "growthPred", "mortPred",
                      "pred_currentGrowth") %in% names(gmcs_dt)))
      gmcs_dt[, year := time(sim)]

      # Cohorts younger than `gmcsMinAge` are not modelled (LandR.CS fixes them at growth 100, mortality 0);
      # keeping them would dilute every summary below
      gmcs_dt <- gmcs_dt[!is.na(pred_currentGrowth)]

      # Mortality actually applied by Biomass_core (includes mortPred), for the mortality-modifier maps
      if (!is.null(sim$cohortData) && "mortality" %in% names(sim$cohortData)) {
        cdMort <- data.table::as.data.table(sim$cohortData)[, .(pixelGroup, speciesCode, age, mortLandR = mortality)]
        gmcs_dt <- cdMort[gmcs_dt, on = c("pixelGroup", "speciesCode", "age"), mult = "first"]
      }

      # Climate outside each species' PSP training range
      if (is.null(sim$gmcsClimateBounds) && !is.null(sim$PSPmodelData)) {
        climVars <- intersect(names(gmcs_dt), names(sim$PSPmodelData))
        climVars <- setdiff(climVars, c("pixelGroup", "speciesCode", "age", "B", "year", "standBiomass"))
        climVars <- climVars[vapply(climVars, function(v) is.numeric(gmcs_dt[[v]]), logical(1))]
        sim$gmcsClimateBounds <- .climateBounds(sim$PSPmodelData, climVars, P(sim)$climateRangeProbs)
      }
      if (!is.null(sim$gmcsClimateBounds)) {
        rq <- .climateRangeQuantiles(gmcs_dt, sim$gmcsClimateBounds)
        rq[, year := time(sim)]
        .addRunMeta(rq, P(sim))
        sim$gmcsClimateRange <- data.table::rbindlist(list(sim$gmcsClimateRange, rq), use.names = TRUE)
      }

      # Summary by year (all species together)
      # growth: % of the growth predicted under the climate normal (biomass-weighted mean; median unweighted)
      # mortality: change in mortality relative to the normal, g/m2/yr, per cohort
      year_summary <- gmcs_dt[, .(
        climateYear = climateYear[1],
        n_cohorts = .N,
        mean_mortPred = mean(mortPred, na.rm = TRUE),
        median_mortPred = stats::median(mortPred, na.rm = TRUE),
        mean_growthPred = .wmean(growthPred, B),
        median_growthPred = stats::median(growthPred, na.rm = TRUE),
        mortModifier = if (is.null(gmcs_dt$mortLandR)) NA_real_ else
          100 * sum(mortLandR, na.rm = TRUE) / sum(pmax(0, mortLandR - mortPred), na.rm = TRUE)),
        by = year]
      .addRunMeta(year_summary, P(sim))
      
      if (is.null(sim$gmcsSummaryByYear)) {
        sim$gmcsSummaryByYear <- year_summary
      } else {
        sim$gmcsSummaryByYear <- data.table::rbindlist(list(sim$gmcsSummaryByYear, year_summary), fill = TRUE)
      }
      
      # Summary by species (per year)
      species_summary <- gmcs_dt[, .(
        climateYear = climateYear[1],
        n_cohorts = .N,
        mean_mortPred = mean(mortPred, na.rm = TRUE),
        median_mortPred = stats::median(mortPred, na.rm = TRUE),
        mean_growthPred = .wmean(growthPred, B),
        median_growthPred = stats::median(growthPred, na.rm = TRUE),
        mortModifier = if (is.null(gmcs_dt$mortLandR)) NA_real_ else
          100 * sum(mortLandR, na.rm = TRUE) / sum(pmax(0, mortLandR - mortPred), na.rm = TRUE)),
        by = .(speciesCode, year)]
      .addRunMeta(species_summary, P(sim))
      
      if (is.null(sim$gmcsSummaryByYearSpecies)) {
        sim$gmcsSummaryByYearSpecies <- species_summary
      } else {
        sim$gmcsSummaryByYearSpecies <- data.table::rbindlist(list(sim$gmcsSummaryByYearSpecies, species_summary), fill = TRUE)
      }
      
      # Per-pixel running sums: pixelGroups are re-made as the simulation proceeds, so each year's values
      # are placed on pixels now and averaged over years at the end
      if (is.null(sim$pixelGroupMap)) stop("sim$pixelGroupMap not found.")
      if (is.null(sim$gmcsPixelAccum)) {
        spp <- if (is.factor(gmcs_dt$speciesCode)) levels(gmcs_dt$speciesCode) else sort(unique(gmcs_dt$speciesCode))
        sim$gmcsPixelAccum <- .initPixelAccum(sim$pixelGroupMap, spp, P(sim)$ageClassBreaks)
      }
      sim$gmcsPixelAccum <- .updatePixelAccum(sim$gmcsPixelAccum, sim$pixelGroupMap,
                                              .pixelGroupStats(gmcs_dt, P(sim)$ageClassBreaks), time(sim))

      if (time(sim) + P(sim)$summaryInterval <= end(sim)) {
        sim <- scheduleEvent(sim, time(sim) + P(sim)$summaryInterval, module = "gmcsSummary",
                             eventType = "Summarizing", eventPriority = .last())
      }
    },
    
    save_single = {

      outDir <- figurePath(sim)
      if (!dir.exists(outDir)) dir.create(outDir, recursive = TRUE)
      
      if (is.null(sim$gmcsSummaryByYear) ||
          is.null(sim$gmcsSummaryByYearSpecies)) {
        stop(
          "Required GMCS summary objects not found in simList.\n",
          "Ensure gmcsSummary Summarizing event ran successfully."
        )
      }
      
      yearDT <- data.table::as.data.table(sim$gmcsSummaryByYear)
      spDT   <- data.table::as.data.table(sim$gmcsSummaryByYearSpecies)
      f_tables <- file.path(outputPath(sim), .multiTables)
      data.table::fwrite(yearDT, f_tables[1])
      data.table::fwrite(spDT, f_tables[2])
      sim <- registerOutputs(f_tables, sim)
      ## every figure states the study area and years, so results are not generalised beyond them
      runLabel <- .runLabel(P(sim)$.studyAreaName, yearDT$year, P(sim)$climateScenario,
                            P(sim)$summaryInterval, P(sim)$.runName)
      
      if (!is.na(P(sim)$plotYears)[1]) {
        yearDT <- yearDT[year %in% P(sim)$plotYears]
        spDT   <- spDT[year %in% P(sim)$plotYears]
      }
      
      ## time series show medians only (means are in the CSV tables)
      plotDataMedian <- data.table::melt(yearDT, id.vars = "year",
                                         measure.vars = c("median_mortPred", "median_growthPred"),
                                         variable.name = "Metric", value.name = "Value"
      )
      plotDataMedian[, Metric := fifelse(Metric == "median_mortPred", "Mortality change per cohort (g/m2/yr vs climate normal)",
                                   "Growth (% of climate-normal growth)")]
      
      p_time_median <- ggplot(plotDataMedian, aes(x = year, y = Value, colour = Metric, group = Metric)) +
        geom_line(linewidth = 1) +
        geom_point(size = 2) +
        facet_wrap(~Metric, scales = "free_y") +
        labs(subtitle = runLabel, title = "Median Mortality and Growth Predictions",
             x = "Year",
             y = NULL) +
        theme_minimal() +
        theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
              axis.text.x = element_text(angle = 45, hjust = 1),
              legend.position="none")
      
      ggsave(file.path(outDir, "ModelsOverTime_median.png"),
             p_time_median, width = 10, height = 6, dpi = 150)
      
      ## median by species
      spSize <- .facetSize(length(unique(spDT$speciesCode)))
      p_mort_median <- ggplot(spDT, aes(x = year, y = median_mortPred, colour = speciesCode, group = speciesCode)) +
        geom_line() +
        geom_point() +
        facet_wrap(~speciesCode, scales = "free_y", ncol = spSize$ncol) +
        labs(subtitle = runLabel, title = "Median GMCS Mortality Predictions by Species",
             x = "Year",
             y = "median per-cohort mortality change (g/m2/yr vs climate normal)") +
        theme_minimal() +
        theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
              axis.text.x = element_text(angle = 45, hjust = 1),
              legend.position="none")
      
      ggsave(file.path(outDir, "species_median_Mortality.png"),
             p_mort_median, width = spSize$width, height = spSize$height, dpi = 150)
      
      p_growth_median <- ggplot(spDT, aes(x = year, y = median_growthPred, colour = speciesCode, group = speciesCode)) +
        geom_line() +
        geom_point() +
        facet_wrap(~speciesCode, scales = "free_y", ncol = spSize$ncol) +
        labs(subtitle = runLabel, title = "Median GMCS Growth Predictions by Species",
             x = "Year",
             y = "median growth (% of climate-normal growth)") +
        theme_minimal() +
        theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
              axis.text.x = element_text(angle = 45, hjust = 1),
              legend.position="none")
      
      ggsave(file.path(outDir, "species_median_Growth.png"),
             p_growth_median, width = spSize$width, height = spSize$height, dpi = 150)
      sim <- registerOutputs(file.path(outDir, c("ModelsOverTime_median.png", "species_median_Mortality.png",
                                                 "species_median_Growth.png")), sim)

      ## per-pixel maps: mean over years of the annual predictions
      if (is.null(sim$gmcsPixelAccum)) stop("No per-pixel summaries found; the Summarizing event must run first.")
      maps <- .finalizePixelMaps(sim$gmcsPixelAccum, sim$pixelGroupMap)
      sim$gmcsMapOverall <- maps$overall
      sim$gmcsMapSpeciesGrowth <- maps$speciesGrowth
      sim$gmcsMapSpeciesMortality <- maps$speciesMortality
      sim$gmcsMapAgeGrowth <- maps$ageGrowth
      sim$gmcsMapAgeMortality <- maps$ageMortality
      sim$gmcsMapMortModifier <- maps$mortModifier
      sim$gmcsMapYearsN <- maps$yearsN
      for (nm in c("Overall", "SpeciesGrowth", "SpeciesMortality", "AgeGrowth", "AgeMortality",
                   "MortModifier", "YearsN")) {
        terra::metags(sim[[paste0("gmcsMap", nm)]]) <- c(
          runName = .labelOrUnknown(P(sim)$.runName),
          studyAreaName = .studyAreaLabel(P(sim)$.studyAreaName),
          years = paste(range(sim$gmcsPixelAccum$years), collapse = "-"),
          summaryInterval = as.character(P(sim)$summaryInterval),
          climateScenario = .labelOrUnknown(P(sim)$climateScenario),
          climateLabelNote = .climateLabelNote)
        f_map <- file.path(outputPath(sim), paste0("gmcsMap", nm, ".tif"))
        terra::writeRaster(sim[[paste0("gmcsMap", nm)]], f_map, overwrite = TRUE)
        sim <- registerOutputs(f_map, sim)
      }
      sim <- registerOutputs(.plotPixelMaps(maps, sim$gmcsPixelAccum, outDir, caption = runLabel), sim)
      if (!is.null(sim$gmcsClimateRange)) {
        rq <- data.table::as.data.table(sim$gmcsClimateRange)
        if (!is.na(P(sim)$plotYears)[1]) rq <- rq[year %in% P(sim)$plotYears]
        f_rq <- file.path(outputPath(sim), "gmcsClimateRange.csv")
        data.table::fwrite(rq, f_rq)
        sim <- registerOutputs(f_rq, sim)
        sim <- registerOutputs(.plotClimateRange(rq, outDir, paste0(100 * P(sim)$climateRangeProbs, collapse = "-"),
                                                 caption = runLabel), sim)
      }
    },
    
    warning(paste("Undefined event type:",
                  current(sim)[1, "eventType"],
                  "in module gmcsSummary"))
  )
  invisible(sim)
}