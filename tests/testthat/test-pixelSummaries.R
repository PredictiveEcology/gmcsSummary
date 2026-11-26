## Helpers are internal; load them directly so the tests also work outside an installed package
source(file.path("..", "..", "R", "pixelSummaries.R"))

mkCohorts <- function() {
  data.table::data.table(
    pixelGroup = c(1L, 1L, 1L, 2L),
    speciesCode = factor(c("Pice_gla", "Pice_gla", "Popu_tre", "Pice_gla"), levels = c("Pice_gla", "Popu_tre")),
    age = c(30L, 130L, 60L, 30L),
    B = c(100L, 300L, 200L, 50L),
    growthPred = c(80L, 80L, 120L, 50L),
    mortPred = c(10, 30, 20, 5))
}

test_that("age classes include their lower bound and can be customised", {
  expect_equal(.ageClassDefs(c(50, 120))$labels, c("<50", "50-120", "120+"))
  expect_equal(.ageClassDefs(c(20, 60, 100))$names, c("age_lt20", "age_20to60", "age_60to100", "age_100plus"))
  expect_equal(.ageClassDefs(30)$labels, c("<30", "30+"))
  expect_equal(as.character(cut(c(49, 50, 119, 120), .ageClassDefs(c(50, 120))$breaks,
                                labels = .ageClassDefs(c(50, 120))$names, right = FALSE)),
               c("age_lt50", "age_50to120", "age_50to120", "age_120plus"))
})

test_that("pixelGroup statistics: growth is biomass-weighted, mortality is a total", {
  st <- .pixelGroupStats(mkCohorts(), c(50, 120))
  pg1 <- st[pixelGroup == 1]
  expect_equal(pg1$growth, weighted.mean(c(80, 80, 120), c(100, 300, 200)))
  expect_equal(pg1$mortality, 60)
  # per species: the Pice_gla cohorts share one growth value; their mortality is summed
  expect_equal(pg1$growth_Pice_gla, 80)
  expect_equal(pg1$mortality_Pice_gla, 40)
  expect_equal(pg1$mortality_Popu_tre, 20)
  # per age class
  expect_equal(pg1$mortality_age_lt50, 10)
  expect_equal(pg1$mortality_age_50to120, 20)
  expect_equal(pg1$mortality_age_120plus, 30)
  expect_true(is.na(st[pixelGroup == 2, growth_Popu_tre]))
})

test_that("per-pixel means are taken over years with data, and absent species stay NA", {
  pgm <- terra::rast(nrows = 2, ncols = 2, vals = c(1, 1, 2, NA))
  acc <- .initPixelAccum(pgm, c("Pice_gla", "Popu_tre"), c(50, 120))
  st1 <- .pixelGroupStats(mkCohorts(), c(50, 120))
  c2 <- mkCohorts(); c2[, growthPred := growthPred + 10L]
  st2 <- .pixelGroupStats(c2[pixelGroup == 1], c(50, 120)) # pixelGroup 2 has no data in year 2
  acc <- .updatePixelAccum(acc, pgm, st1, 2020)
  acc <- .updatePixelAccum(acc, pgm, st2, 2021)
  maps <- .finalizePixelMaps(acc, pgm)

  expect_equal(names(maps$overall), c("growth", "mortality"))
  expect_equal(names(maps$ageGrowth), c("growth_age_lt50", "growth_age_50to120", "growth_age_120plus"))
  v <- terra::values(maps$overall[["growth"]], mat = FALSE)
  y1 <- weighted.mean(c(80, 80, 120), c(100, 300, 200))
  y2 <- weighted.mean(c(90, 90, 130), c(100, 300, 200))
  expect_equal(v[1:2], rep((y1 + y2) / 2, 2))
  expect_equal(v[3], 50)               # pixelGroup 2: only year 1
  expect_true(is.na(v[4]))             # no pixelGroup
  yn <- terra::values(maps$yearsN[["growth"]], mat = FALSE)
  expect_equal(yn[1:4], c(2, 2, 1, NA))
  # Popu_tre is absent from pixelGroup 2 in both years
  expect_true(is.na(terra::values(maps$speciesGrowth[["growth_Popu_tre"]], mat = FALSE)[3]))
})

test_that("pixels that gain a pixelGroup after the first year are reported", {
  pgm1 <- terra::rast(nrows = 1, ncols = 2, vals = c(1, NA))
  pgm2 <- terra::rast(nrows = 1, ncols = 2, vals = c(1, 2))
  acc <- .initPixelAccum(pgm1, c("Pice_gla", "Popu_tre"), 50)
  expect_warning(.updatePixelAccum(acc, pgm2, .pixelGroupStats(mkCohorts(), 50), 2021), "did not in the first")
})

test_that("mortality modifier is a ratio of sums of applied to no-climate LandR mortality", {
  pgm <- terra::rast(nrows = 1, ncols = 2, vals = c(1, 2))
  cc <- mkCohorts()
  # applied LandR mortality includes mortPred
  cc[, mortLandR := c(110, 130, 220, 55)]
  acc <- .initPixelAccum(pgm, c("Pice_gla", "Popu_tre"), c(50, 120))
  acc <- .updatePixelAccum(acc, pgm, .pixelGroupStats(cc, c(50, 120)), 2020)
  maps <- .finalizePixelMaps(acc, pgm)
  v <- terra::values(maps$mortModifier[["mortMod"]], mat = FALSE)
  expect_equal(v[1], 100 * (110 + 130 + 220) / (100 + 100 + 200))
  expect_equal(v[2], 100 * 55 / 50)
  expect_equal(terra::values(maps$mortModifier[["mortMod_Popu_tre"]], mat = FALSE)[1], 110)
  expect_true(is.na(terra::values(maps$mortModifier[["mortMod_Popu_tre"]], mat = FALSE)[2]))
})

test_that("no-climate mortality is floored at zero and the modifier is NA without LandR mortality", {
  cc <- mkCohorts()[1]
  cc[, mortLandR := 0]
  st <- .pixelGroupStats(cc, 50)
  expect_equal(st$mortBase, 0)
  pgm <- terra::rast(nrows = 1, ncols = 1, vals = 1)
  acc <- .updatePixelAccum(.initPixelAccum(pgm, "Pice_gla", 50), pgm, st, 2020)
  expect_true(is.na(terra::values(.finalizePixelMaps(acc, pgm)$mortModifier[["mortMod"]], mat = FALSE)))
  # without mortLandR the stats still work
  expect_true(all(is.na(.pixelGroupStats(mkCohorts(), 50)$mortApplied)))
})

test_that("climate bounds are per species, with an all-species fallback", {
  psp <- data.table::data.table(Species = rep(c("Pice_gla", "Popu_tre"), each = 101),
                                MAT = c(0:100, 50:150))
  b <- .climateBounds(psp, c("MAT", "notThere"), probs = c(0, 1))
  expect_equal(b[speciesCode == "Pice_gla", c(lo, hi)], c(0, 100))
  expect_equal(b[speciesCode == ".all", c(lo, hi)], c(0, 150))
})

test_that("weighted quantiles honour weights and drop NA", {
  expect_equal(.wquantile(c(1, 2, 3), c(1, 1, 1), 0.5), 2)
  expect_equal(.wquantile(c(1, 2, 3, NA), c(0, 0, 10, 5), c(0.05, 0.5, 0.95)), c(3, 3, 3))
  expect_true(.wquantile(c(0, 10), c(9, 1), 0.5) < 5)
  expect_true(all(is.na(.wquantile(NA_real_, 1, c(0.1, 0.9)))))
})

test_that("climate is rescaled to the species training range, with a pooled row", {
  bounds <- data.table::data.table(speciesCode = c("Pice_gla", ".all"), var = "MAT", lo = c(0, -10), hi = c(10, 10))
  dt <- data.table::data.table(speciesCode = factor(c("Pice_gla", "Pice_gla", "Abie_las")),
                               B = c(1, 1, 1), MAT = c(5, 15, 0))
  rq <- .climateRangeQuantiles(dt, bounds, probs = c(0, 0.5, 1))
  expect_equal(sort(unique(rq$speciesCode)), c("Abie_las", "All species", "Pice_gla"))
  expect_equal(rq[speciesCode == "Abie_las", q50], 50)         # uses the .all bounds: (0 - -10) / 20
  expect_equal(rq[speciesCode == "Pice_gla", c(q00, q100)], c(50, 150))
  expect_equal(rq[speciesCode == "All species", q100], 150)
})

test_that("climate-range figures are written", {
  rq <- data.table::rbindlist(lapply(2020:2026, function(y) data.table::data.table(
    speciesCode = c("Pice_gla", "All species"), var = factor("MAT"), q05 = -10, q25 = 20, q50 = 50 + y - 2020,
    q75 = 80, q95 = 120, year = y)))
  td <- tempfile(); dir.create(td)
  f <- .plotClimateRange(rq, td)
  expect_true(all(file.exists(f)))
})

test_that("study area labels are explicit and never blank", {
  expect_equal(.studyAreaLabel("Eastern_Continental_Ranges207"), "Eastern_Continental_Ranges207")
  expect_equal(.studyAreaLabel(NA_character_), "unnamed study area")
  expect_equal(.studyAreaLabel(""), "unnamed study area")
  lab <- .runLabel("ECR207", c(2022, 2020, 2060))
  expect_match(lab, "ECR207")
  expect_match(lab, "2020-2060")
  expect_match(lab, "this study area and scenario only")
  expect_match(lab, "climate: not recorded")
  lab2 <- .runLabel("ECR207", 2020:2100, "CNRM-ESM2-1", 370, 10)
  expect_match(lab2, "CNRM-ESM2-1 SSP370")
  expect_match(lab2, "every 10 yr")
  dt <- data.table::data.table(x = 1)
  .addRunMeta(dt, list(.studyAreaName = "A", climateGCM = "G", climateSSP = 370, summaryInterval = 10,
                       .runName = "A_G_370_rep01"))
  expect_equal(dt[, c(runName, studyAreaName, climateGCM, climateSSP)], c("A_G_370_rep01", "A", "G", "370"))
  expect_match(.runLabel("A", 2020, "G", 370, runName = "A_G_370_rep01"), "^Run: A_G_370_rep01 \\| Study area: A")
  expect_false(grepl("Run:", .runLabel("A", 2020)))
  expect_equal(dt$summaryInterval, 10)
})

test_that("map figures accept a caption", {
  pgm <- terra::rast(nrows = 2, ncols = 2, vals = c(1, 1, 2, NA))
  acc <- .initPixelAccum(pgm, c("Pice_gla", "Popu_tre"), c(50, 120))
  cc <- mkCohorts(); cc[, mortLandR := c(110, 130, 220, 55)]
  acc <- .updatePixelAccum(acc, pgm, .pixelGroupStats(cc, c(50, 120)), 2020)
  td <- tempfile(); dir.create(td)
  f <- .plotPixelMaps(.finalizePixelMaps(acc, pgm), acc, td, caption = .runLabel("ECR207", 2020))
  expect_true(all(file.exists(f)))
  expect_true("map_ageClass.png" %in% basename(f))
})

test_that("faceted figures have at most 3 columns", {
  expect_equal(.facetSize(12)$ncol, 3)
  expect_equal(.facetSize(2)$ncol, 2)
  expect_equal(.facetSize(12, ncol = 5)$ncol, 5)  # explicit override still possible
  expect_gt(.facetSize(12)$height, .facetSize(3)$height)
})
