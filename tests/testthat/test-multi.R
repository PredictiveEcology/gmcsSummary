## Multi mode on toy replicate folders: the files single mode saves, read back and combined.

writeToyRep <- function(root, rep, shift = 0, pad = "%02d") {
  d <- file.path(root, sprintf(paste0("rep", pad), rep))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  yrs <- 2020:2022
  data.table::fwrite(data.table::data.table(year = yrs, median_growthPred = 100 + shift + seq_along(yrs),
                                            median_mortPred = shift, mortModifier = 110 + shift),
                     file.path(d, "gmcsSummaryByYear.csv"))
  data.table::fwrite(data.table::data.table(speciesCode = rep(c("Pice_mar", "Abie_bal"), each = 3), year = rep(yrs, 2),
                                            median_growthPred = 100 + shift, median_mortPred = shift),
                     file.path(d, "gmcsSummaryByYearSpecies.csv"))
  r <- terra::rast(nrows = 2, ncols = 2, vals = 100 + shift)
  r <- c(r, r - 100); names(r) <- c("growth", "mortality")
  terra::writeRaster(r, file.path(d, "gmcsMapOverall.tif"), overwrite = TRUE)
  d
}

test_that("replicate folders are found by searching, and missing replicates fail clearly", {
  root <- withr::local_tempdir()
  for (i in 1:3) writeToyRep(root, i)
  dirs <- .repDirs(character(), root, 1:3)
  expect_equal(names(dirs), c("1", "2", "3"))
  expect_true(all(endsWith(dirs, sprintf("rep%02d", 1:3))))
  ## rep1 must not match rep10 etc.
  writeToyRep(root, 10)
  expect_equal(unname(basename(.repDirs(character(), root, c(1, 10)))), c("rep01", "rep10"))
  expect_error(.repDirs(character(), root, c(1, 4)), "replicate\\(s\\) 4")
})

test_that("replicates are found from outputsDF too", {
  root <- withr::local_tempdir()
  d <- vapply(1:2, function(i) writeToyRep(root, i), character(1))
  files <- file.path(d, "gmcsSummaryByYear.csv")
  expect_equal(unname(.repDirs(files, "/nowhere", 1:2)), d)
})

test_that("tables are combined across replicates: median and 5-95% spread", {
  root <- withr::local_tempdir()
  for (i in 1:5) writeToyRep(root, i, shift = i)
  dirs <- .repDirs(character(), root, 1:5)
  t <- .readRepTables(dirs, "gmcsSummaryByYear.csv")
  expect_equal(sort(unique(t$rep)), 1:5)
  a <- .acrossReps(t)
  g <- a[variable == "median_growthPred" & year == 2020]
  expect_equal(g$q50, 100 + 3 + 1)
  expect_equal(g$nReps, 5L)
  expect_lt(g$q05, g$q50); expect_gt(g$q95, g$q50)
  sp <- .acrossReps(.readRepTables(dirs, "gmcsSummaryByYearSpecies.csv"), by = "speciesCode")
  expect_setequal(unique(sp$speciesCode), c("Pice_mar", "Abie_bal"))
})

test_that("maps: mean and SD across replicates, layer by layer", {
  root <- withr::local_tempdir()
  for (i in 1:3) writeToyRep(root, i, shift = i * 10)
  m <- .mapsAcrossReps(.repDirs(character(), root, 1:3), "gmcsMapOverall.tif")
  expect_named(m, c("mean", "sd"))
  expect_equal(names(m$mean), c("growth", "mortality"))
  expect_equal(unique(terra::values(m$mean[["growth"]], mat = FALSE)), 120)
  expect_equal(unique(terra::values(m$sd[["growth"]], mat = FALSE)), 10)
  expect_null(.mapsAcrossReps(.repDirs(character(), root, 1:3), "gmcsMapMortModifier.tif"))
})

test_that("figures across replicates are written", {
  root <- withr::local_tempdir()
  for (i in 1:3) writeToyRep(root, i, shift = i)
  dirs <- .repDirs(character(), root, 1:3)
  a <- .acrossReps(.readRepTables(dirs, "gmcsSummaryByYear.csv"))
  sp <- .acrossReps(.readRepTables(dirs, "gmcsSummaryByYearSpecies.csv"), by = "speciesCode")
  f <- .plotAcrossReps(a, sp, root, caption = "test")
  expect_true(all(file.exists(f)))
  expect_length(f, 3L)
})
