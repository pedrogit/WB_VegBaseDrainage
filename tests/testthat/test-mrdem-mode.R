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
  e$plotAndPixelGroupArea <- e$plotAndPixelGroupAreaRast <- NULL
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
