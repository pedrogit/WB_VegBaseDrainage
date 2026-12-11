testthat::test_that("Whitebox cannot silently reuse or replace output on failure", {
  testthat::skip_if_not_installed("terra")
  e <- new.env()
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)
  dir <- withr::local_tempdir()
  dem <- file.path(dir, "dem.tif")
  output <- file.path(dir, "aspect.tif")
  r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 2,
                   crs = "EPSG:3978", vals = 1:4)
  terra::writeRaster(r, dem)
  terra::writeRaster(r, output)
  original <- tools::md5sum(output)
  testthat::expect_error(e$cacheableWhiteboxFct(function(dem, output) NULL,
                                               dem = dem, output = output), "missing.*aspect")
  testthat::expect_error(e$cacheableWhiteboxFct(function(dem, output) "Elapsed Time: NA [did not run]",
                                               dem = dem, output = output), "failed.*aspect")
  testthat::expect_error(e$cacheableWhiteboxFct(function(dem, output) file.create(output),
                                               dem = dem, output = output), "empty.*aspect")
  testthat::expect_error(e$cacheableWhiteboxFct(function(dem, output) writeLines("invalid", output),
                                               dem = dem, output = output), "unreadable.*aspect")
  testthat::expect_error(e$cacheableWhiteboxFct(function(dem, output) {
    terra::writeRaster(terra::shift(r, dx = 1), output)
    NULL
  }, dem = dem, output = output), "incompatible grid.*aspect")
  testthat::expect_identical(tools::md5sum(output), original)
  result <- e$cacheableWhiteboxFct(function(dem, output) {
    terra::writeRaster(r + 1, output)
    invisible(NULL)
  }, dem = dem, output = output, cacheable_input = "not passed to tool")
  testthat::expect_equal(as.vector(terra::values(result)), 2:5)
  testthat::expect_setequal(list.files(dir), c("dem.tif", "aspect.tif"))
})

testthat::test_that("downstream Whitebox tools use the verified cached source", {
  testthat::skip_if_not_installed("terra")
  e <- new.env()
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)
  dir <- withr::local_tempdir()
  paths <- file.path(dir, paste0(c("dem", "filled", "slope", "flow", "twi", "cached"), ".tif"))
  r <- terra::rast(nrows = 2, ncols = 2, vals = 1:4)
  for (path in paths[c(1, 2, 6)]) terra::writeRaster(r, path)
  e$Cache <- function(FUN, fun_name, output, cachePath, userTags, ...) {
    if (fun_name == "wbt_fill_depressions") return(terra::rast(paths[6]))
    inputs <- list(...)
    testthat::expect_identical(unname(unlist(inputs[c("dem", "input")])), paths[6])
    terra::writeRaster(r, output)
  }
  e$wbt_wetness_index <- function(sca, slope, output) {
    terra::writeRaster(r, output)
    invisible(NULL)
  }
  result <- do.call(e$generateTWIMap, c(list(dem = "fingerprint"), as.list(paths[1:5]), list(cachePath = dir)))
  testthat::expect_true(file.exists(terra::sources(result)))
  unlink(paths[6])
  testthat::expect_error(e$whiteboxRasterFile(paths[6], "cached result", paths[1]), "missing")
})
