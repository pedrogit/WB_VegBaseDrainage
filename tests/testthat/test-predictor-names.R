testthat::test_that("predictor names do not depend on raster filenames or search diagnostics", {
  testthat::skip_if_not_installed("terra")
  helpers <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), helpers)
  raster <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 400,
                        ymin = 0, ymax = 400, crs = "EPSG:3857")
  terra::values(raster) <- 250
  names(raster) <- "plotAndPixelGroupAreaDem_TWI"
  points <- terra::vect(data.frame(x = c(150, 250), y = c(150, 250),
    plot = c("a", "b"), drainage = c("poor", "well"), distance = c(7, 8)),
    geom = c("x", "y"), crs = terra::crs(raster))
  for (radius in c(0, 1)) {
    actual <- helpers$extractDrainagePredictors(points,
      list(twi = raster, downslope_dist = raster, aspect = raster), radius)
    testthat::expect_identical(names(actual), c(names(points), "twi", "downslope_dist", "aspect"))
    testthat::expect_equal(as.data.frame(actual)[c("twi", "downslope_dist", "aspect")],
      data.frame(twi = c(250, 250), downslope_dist = c(250, 250), aspect = c(250, 250)))
    testthat::expect_equal(actual$distance, points$distance)
  }
  testthat::expect_identical(names(raster), "plotAndPixelGroupAreaDem_TWI")
  testthat::expect_identical(names(points), c("plot", "drainage", "distance"))
  testthat::expect_error(helpers$extractDrainagePredictors(points, list(twi = NULL)), "one raster layer")
  testthat::expect_error(helpers$extractDrainagePredictors(points, list(raster)), "predictor names")
})
