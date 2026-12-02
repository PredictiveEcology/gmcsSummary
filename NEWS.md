# gmcsSummary 0.4.0

- `mode` parameter, as in fireSense_summary and NRV_summary: 'single' (default) runs within a simulation and saves the
  tables, maps and figures at `end(sim)` (event `save_single`, formerly `Plotting`), registering every file with
  `registerOutputs()`; 'multi' summarises the saved outputs of several replicates (`reps`, in `rep<NN>` folders under
  `simOutputPath`, found via `outputsDF` or by searching): tables of the median and 5-95% spread across replicates
  (`gmcsAcrossReps`, `gmcsAcrossRepsSpecies`), maps of the mean and SD across replicates, and figures
- `climateGCM` and `climateSSP` are replaced by one label, `climateScenario` (e.g. 'CNRM-ESM2-1_SSP370'), as in
  fireSense_summary
- requires SpaDES.core >= 3.2.1.9077 (`dirnamesFromSet()`, `repFiles()`, `registerOutputs()`)

# gmcsSummary 0.0.2

- new parameter `.runName` (as in Biomass_core and gmcsDataPrep): recorded in the tables (`runName` column), raster
  metadata and figure subtitles
- multi-panel figures (maps, species time series, climate ranges) use at most 3 columns, with figure height
  scaled to the number of rows
- time-series figures show medians only; `ModelsOverTime_mean.png`, `species_mean_Growth.png` and
  `species_mean_Mortality.png` are no longer made (means remain in the summary tables)
- new parameters `climateGCM` and `climateSSP`, for labelling only (set them in `.globals` so they match
  canClimateData): recorded in the tables, raster metadata (with a note that they are labels only) and figure subtitles
- new parameter `summaryInterval` (default 1): years between summaries, e.g. 10 for long runs
- the study area (`.studyAreaName`) is recorded with every result: a `studyAreaName` column in
  `gmcsSummaryByYear`, `gmcsSummaryByYearSpecies` and `gmcsClimateRange`; raster metadata (`studyAreaName`, `years`);
  and a subtitle on every figure stating the study area, the years, and that results apply to this study area only.
  The year and species summaries are now also saved as CSV
- age-class maps (growth, mortality change, mortality modifier) are combined in one figure, `map_ageClass.png`
  (one row per measure), replacing `map_ageClass_growth.png` and `map_ageClass_mortality.png`; map panels are sized
  to the study area's shape and use 4 columns; NA pixels are grey, so they are distinct from "no change" (white)
- mortality-modifier maps (`gmcsMapMortModifier`): the mortality Biomass_core applied, as a % of the LandR mortality
  without the climate effect (ratio of sums over cohorts and years); overall, by species and by age class. Also
  `mortModifier` in the year and species summaries
- climate-range figures: for each climate variable, the biomass-weighted quantiles of modelled cohorts' climate as a %
  of their species' PSP training range (0-100% = inside; `climateRangeProbs`, default 1st-99th percentiles of
  `PSPmodelData`), by year. One panel per variable; one figure by species, one pooled with ribbons. Data in
  `gmcsClimateRange` (also saved as CSV)
- annual summaries now use only modelled cohorts (those at or above `gmcsMinAge`) and weight growth by biomass; the
  year and species summaries also record `climateYear` and the number of cohorts
- per-pixel maps of the mean (over years) growth and mortality, built each year by matching `gmcsPredictions` to
  `pixelGroupMap`: overall, by species, and by age class (parameter `ageClassBreaks`), plus the number of years behind each
  value; saved as GeoTIFFs and figures
- units are stated in every plot: growth is a % of the growth predicted under the climate normal, mortality is the
  change in g/m2/yr relative to the climate normal
- `Plotting` now runs after the final `Summarizing` event, so the last year is included

# gmcsSummary 0.0.1 (08 April 2026)

- initial module version
