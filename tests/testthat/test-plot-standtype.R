testthat::test_that("stand types are matched by label, even with reordered or absent levels", {
  e <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)

  input <- factor(c("spruce", "jack pine", "spruce", NA), levels = c("spruce", "jack pine"))
  result <- e$recodeDrainagePlotStandtype(input)
  testthat::expect_identical(as.character(result), c("spruce", "jackpine", "spruce", NA))
  testthat::expect_identical(result, e$recodeDrainagePlotStandtype(stats::relevel(input, "jack pine")))
  testthat::expect_identical(
    as.character(e$recodeDrainagePlotStandtype(c("Poorly-drained spruce", "Well-drained spruce"))),
    rep("spruce", 2)
  )
  testthat::expect_error(e$recodeDrainagePlotStandtype(c("spruce", "birch")), "Unrecognized.*birch")
})

testthat::test_that("bundled plots retain their original stand-type mapping", {
  testthat::skip_if_not_installed("terra")
  e <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)
  plotFile <- testthat::test_path("..", "..", "data", "plotData.csv")
  raw <- utils::read.csv(plotFile)
  legacyNames <- c("conifer mix", "deciduous", "deciduous-conifer mix", "jack pine", "larch", "non-forest", "spruce")
  legacyLabels <- c("conimix", "deci", "mixed", "jackpine", "larch", "nonforested", "spruce")
  expected <- legacyLabels[match(raw$standtype, legacyNames)]
  points <- e$getAndcleanPlotData(plotFile, "EPSG:3978")

  testthat::expect_false(anyNA(expected))
  testthat::expect_identical(as.character(points$standtype), expected)
  testthat::expect_identical(
    levels(points$standtype), c("deci", "mixed", "conimix", "jackpine", "larch", "spruce", "nonforested")
  )
})
