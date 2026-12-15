testthat::test_that("DEM modes resolve to the intended source and verification policies", {
  e <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)
  testthat::expect_identical(e$resolveMRDEMMode(), e$resolveMRDEMMode("reuse"))
  modes <- c("refresh", "reuse", "localOnly", "localVerify", "localTrusted")
  for (mode in modes) {
    p <- e$resolveMRDEMMode(mode)
    testthat::expect_identical(p$localOnly, startsWith(mode, "local"))
    testthat::expect_identical(
      p$registered,
      mode %in% c("localVerify", "localTrusted")
    )
    testthat::expect_identical(p$reverify, mode == "localVerify")
    testthat::expect_equal(p$purge, if (mode == "refresh") 7 else 0)
  }
  for (bad in list(NULL, NA, "", "local", "REUSE", 1, c("reuse", "refresh"))) {
    testthat::expect_error(e$resolveMRDEMMode(bad), "MRDEMMode must be one of")
  }
})

testthat::test_that("MRDEM buffering uses whole x and y initialization cells", {
  testthat::skip_if_not_installed("terra")
  e <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)
  testthat::expect_equal(e$resolveMRDEMBufferCells(), 50)
  testthat::expect_equal(e$resolveMRDEMBufferCells(NULL), 50)
  testthat::expect_equal(e$resolveMRDEMBufferCells(0), 0)
  grid <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 480,
                      ymin = 0, ymax = 480, crs = "EPSG:3005")
  testthat::expect_equal(unname(as.vector(e$bufferMRDEMStudyExtent(grid))),
                         c(-12000, 12480, -12000, 12480))
  testthat::expect_equal(unname(as.vector(e$bufferMRDEMStudyExtent(grid, NULL))),
                         c(-12000, 12480, -12000, 12480))
  testthat::expect_equal(unname(as.vector(e$bufferMRDEMStudyExtent(grid, 63))),
                         c(-15120, 15600, -15120, 15600))
  rect <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 480,
                      ymin = 0, ymax = 480, crs = "EPSG:3005")
  testthat::expect_equal(unname(as.vector(e$bufferMRDEMStudyExtent(rect, 2L))),
                         c(-480, 960, -960, 1440))
  # Linear units need not be metres: no conversion is needed for grid cells.
  feet <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 200,
                      ymin = 0, ymax = 100, crs = "EPSG:2227")
  testthat::expect_equal(unname(as.vector(e$bufferMRDEMStudyExtent(feet, 1))),
                         c(-100, 300, -50, 150))
  for (crs in c("", "EPSG:4326", "EPSG:4978")) {
    terra::crs(grid) <- crs
    testthat::expect_equal(as.vector(e$bufferMRDEMStudyExtent(grid, 0)),
                           as.vector(terra::ext(grid)))
    testthat::expect_error(e$bufferMRDEMStudyExtent(grid, 1), "projected initialization grid")
  }
  for (bad in list(-1, 0.1, NA_real_, Inf, -Inf, NaN, "1", TRUE, 1i,
                   numeric(), c(1, 2), matrix(1))) {
    testthat::expect_error(e$resolveMRDEMBufferCells(bad), "MRDEMBufferCells.*whole number")
  }
})

testthat::test_that("DEM preparation dispatches every mode to its intended cache path", {
  testthat::skip_if_not_installed("terra")
  root <- Sys.getenv("PA_SCRATCH_DIR")
  testthat::skip_if(!nzchar(root), "Set PA_SCRATCH_DIR for filesystem tests")
  folder <- tempfile("mode-test-", tmpdir = root)
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  terra::writeRaster(
    terra::rast(nrows = 2, ncols = 2, vals = 1:4),
    file.path(folder, "mrdem-30-dtm.tif")
  )
  e <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)
  branch <- NULL
  walk <- function(x) {
    if (
      is.call(x) &&
        identical(x[[1L]], as.name("if")) &&
        identical(x[[2L]], quote(demPolicy$localOnly))
    ) {
      branch <<- x
    }
    if (is.call(x) || is.expression(x)) {
      for (i in seq_along(x)) {
        if (!identical(x[[i]], quote(expr = ))) walk(x[[i]])
      }
    }
  }
  walk(parse(testthat::test_path("..", "..", "WB_VegBasedDrainage.R")))
  testthat::expect_type(branch, "language")
  e$getPaths <- function() list(cachePath = folder)
  e$extractURL <- function(...) "https://example.invalid/dem.tif"
  e$prepInputs <- function(...) {
    stop("Network preparation must not execute in this test")
  }
  e$demCropArea <- NULL
  e$plotAndPixelGroupAreaDemPath <- file.path(folder, "prepared.tif")
  e$userTags <- "test"
  e$fingerprintLocalDEM <- function(path, reverify) {
    e$verified <- reverify
    list(checksum = "test")
  }
  e$Cache <- function(FUN, ...) {
    e$cachedFunction <- FUN
    e$cachedArguments <- list(...)
    "cached-result"
  }
  for (mode in c(
    "refresh",
    "reuse",
    "localOnly",
    "localVerify",
    "localTrusted"
  )) {
    e$sim <- list()
    e$demPolicy <- e$resolveMRDEMMode(mode)
    eval(branch, e)
    testthat::expect_identical(e$sim$MRDEMMap, "cached-result")
    if (mode %in% c("refresh", "reuse")) {
      testthat::expect_identical(e$cachedFunction, e$prepInputs)
      testthat::expect_equal(
        e$cachedArguments$purge,
        if (mode == "refresh") 7 else 0
      )
    } else if (mode == "localOnly") {
      testthat::expect_identical(e$cachedFunction, reproducible::postProcessTo)
      testthat::expect_s4_class(e$cachedArguments$from, "SpatRaster")
    } else {
      testthat::expect_identical(e$cachedFunction, e$processFingerprintedDEM)
      testthat::expect_identical(e$verified, mode == "localVerify")
      testthat::expect_type(e$cachedArguments$sourcePathRaw, "raw")
    }
  }
  unlink(file.path(folder, "mrdem-30-dtm.tif"))
  for (mode in c("localOnly", "localVerify", "localTrusted")) {
    e$demPolicy <- e$resolveMRDEMMode(mode)
    testthat::expect_error(eval(branch, e), "Local-only MRDEM file is missing")
  }
})
