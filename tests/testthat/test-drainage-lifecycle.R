# Offline lifecycle tests; no downloads, caret fitting or external modules needed.
drainageTestEnv <- function() {
  testthat::skip_if_not_installed("terra")
  e <- new.env(parent = globalenv())
  e$defineModule <- function(...) invisible(NULL)
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)
  sys.source(testthat::test_path("..", "..", "WB_VegBasedDrainage.R"), e)
  e$drainageHasClassifier <- function(sim) FALSE
  e$currentModule <- function(sim) "WB_VegBasedDrainage"
  e$suppliedElsewhere <- function(nm, sim) !is.null(sim[[nm]])
  e$P <- function(sim) {
    list(
      searchDistInPixelNb = 1,
      WB_VegBasedDrainageTimeStep = NA_real_,
      MRDEMMode = "reuse",
      MRDEMBufferCells = 0
    )
  }
  # Main input preparation also uses these unqualified terra functions.
  for (nm in c("ext", "crs", "vect")) {
    e[[nm]] <- getExportedValue("terra", nm)
  }
  e
}

drainageTestInputs <- function(e) {
  r <- terra::rast(
    nrows = 2,
    ncols = 2,
    xmin = 0,
    xmax = 200,
    ymin = 0,
    ymax = 200,
    crs = "EPSG:3005",
    vals = c(6, 4, 1, NA)
  )
  sim <- list(
    WB_HartJohnstoneForestClassesMap = r,
    WB_VegBasedDrainageModel = drainageTestModel(e)
  )
  for (nm in e$drainagePredictorMaps()) {
    sim[[nm]] <- terra::init(r, 1)
    names(sim[[nm]]) <- paste0("incoming_", nm)
  }
  sim
}

# Metadata-only fixture for tests that do not invoke model prediction.
drainageTestModel <- function(e) {
  structure(list(modelType = "Classification", coefnames = names(e$drainagePredictorMaps())),
            class = c("suppliedModel", "train"))
}

testthat::test_that("drainage interval defaults and invalid values are explicit", {
  e <- drainageTestEnv()
  testthat::expect_equal(e$resolveDrainageInterval(), 10)
  testthat::expect_equal(e$resolveDrainageInterval(NA_real_, 0.5), 0.5)
  testthat::expect_equal(e$resolveDrainageInterval(NA_real_, NULL, 0.25), 0.25)
  testthat::expect_equal(
    e$resolveDrainageInterval(NA_real_, NULL, NA_real_),
    10
  )
  testthat::expect_error(e$resolveDrainageInterval(1, 0.5), "must match")
  testthat::expect_error(e$resolveDrainageInterval(1, NULL, 0.25), "must match")
  for (bad in list(NULL, numeric(), c(1, 2), 0, -1, Inf, NaN, "1", TRUE)) {
    testthat::expect_error(e$resolveDrainageInterval(bad), "finite positive")
  }
  testthat::expect_error(e$resolveDrainageInterval(NA_real_, 0), "positive")
  testthat::expect_error(
    e$resolveDrainageInterval(NA_real_, NULL, Inf),
    "positive"
  )
})

testthat::test_that("standalone supplied model needs neither plots nor downloads", {
  e <- drainageTestEnv()
  sim <- drainageTestInputs(e)
  e$P <- function(sim) list(MRDEMMode = "reuse", MRDEMBufferCells = 63)
  e$bufferMRDEMStudyExtent <- e$Cache <- e$getAndcleanPlotData <- function(...) {
    stop("unexpected preparation")
  }
  # Fail on preparation calls so a supplied model cannot silently trigger downloads.
  out <- e$.inputObjects(sim)
  testthat::expect_null(out$plotPoints)
  testthat::expect_identical(
    out$WB_VegBasedDrainageModel,
    sim$WB_VegBasedDrainageModel
  )
  missing <- sim
  missing$WB_HartJohnstoneForestClassesMap <- NULL
  missing$pixelGroupMap <- sim$WB_HartJohnstoneForestClassesMap
  testthat::expect_error(
    e$.inputObjects(missing),
    "externally supplied.*provider"
  )
})

testthat::test_that("missing aspect uses the supplied DEM without acquiring MRDEM", {
  e <- drainageTestEnv()
  cache <- withr::local_tempdir(tmpdir = Sys.getenv("WB_DRAINAGE_TEST_SCRATCH", unset = tempdir()))
  cache <- normalizePath(cache, winslash = "/", mustWork = TRUE)
  e$getPaths <- function() list(cachePath = cache, cache = cache)
  e$P <- function(sim) list(MRDEMMode = "localVerify", MRDEMBufferCells = 63)
  e$bufferMRDEMStudyExtent <- e$prepInputs <- e$fingerprintLocalDEM <- function(...) {
    stop("unexpected acquisition, verification, or derivative generation")
  }
  e$generateTWIMap <- e$generateDownslopeDistMap <- e$prepInputs
  sim <- drainageTestInputs(e)
  sim$MRDEMMap <- terra::setValues(sim$AspectMap, c(300.125, 270, 250, NA))
  sim$AspectMap <- NULL
  calls <- 0L
  stagedPath <- NULL
  e$Cache <- function(fun, cacheable_input, fun_name, dem, output, ...) {
    calls <<- calls + 1L
    stagedPath <<- dem
    testthat::expect_identical(fun_name, "wbt_aspect")
    testthat::expect_true(file.exists(dem))
    disk <- terra::rast(dem)
    testthat::expect_true(terra::compareGeom(disk, sim$MRDEMMap))
    testthat::expect_equal(as.numeric(terra::values(disk)), c(300.125, 270, 250, NaN))
    testthat::expect_identical(cacheable_input, digest::digest(file = dem, algo = "sha256"))
    terra::writeRaster(terra::init(disk, 135), output)
  }

  out <- e$.inputObjects(sim)
  testthat::expect_identical(calls, 1L)
  testthat::expect_true(file.exists(stagedPath))
  testthat::expect_identical(dirname(dirname(stagedPath)), file.path(cache, "suppliedMRDEM"))
  testthat::expect_identical(out$MRDEMMap, sim$MRDEMMap)
  testthat::expect_identical(out$TWIMap, sim$TWIMap)
  testthat::expect_identical(out$DownslopeDistMap, sim$DownslopeDistMap)
  testthat::expect_identical(names(out$AspectMap), "aspect")
  testthat::expect_equal(as.numeric(terra::values(out$AspectMap)), rep(135, 4))
})

testthat::test_that("all automatic MRDEM branches use the buffered area and separate files", {
  testthat::skip_if_not_installed("reproducible")
  e <- drainageTestEnv()
  cache <- withr::local_tempdir(tmpdir = Sys.getenv("WB_DRAINAGE_TEST_SCRATCH", unset = tempdir()))
  cache <- normalizePath(cache, winslash = "/", mustWork = TRUE)
  e$getPaths <- function() list(cachePath = cache, cache = cache)
  sourcePath <- file.path(cache, "mrdem-30-dtm.tif")
  native <- terra::rast(xmin = -500, xmax = 700, ymin = -500, ymax = 700,
                        resolution = 25, crs = "EPSG:3005", vals = 100)
  terra::writeRaster(native, sourcePath)
  e$extractURL <- function(...) "https://example.invalid/dem.tif"
  e$fingerprintLocalDEM <- function(path, reverify) {
    testthat::expect_identical(path, sourcePath)
    list(checksum = "test")
  }
  e$localDEMProcessingVersion <- function() list(version = "test")
  e$prepInputs <- function(...) stop("unexpected source preparation")
  e$cacheableWhiteboxFct <- function(...) stop("unexpected WhiteboxTools call")
  sim <- drainageTestInputs(e)
  sim$AspectMap <- NULL
  e$P <- function(sim) {
    if (is.null(cells)) list(MRDEMMode = mode) else list(MRDEMMode = mode, MRDEMBufferCells = cells)
  }
  # Capture dispatch and stand in for source preparation and WhiteboxTools.
  e$Cache <- function(FUN, ...) {
    args <- list(...)
    if (identical(FUN, e$cacheableWhiteboxFct)) {
      testthat::expect_identical(args$dem, preparedPath)
      testthat::expect_identical(dirname(args$output), dirname(preparedPath))
      return(terra::writeRaster(terra::init(terra::rast(args$dem), 135), args$output,
                               overwrite = TRUE))
    }
    testthat::expect_identical(FUN, expectedFunction)
    if (mode == "reuse") testthat::expect_identical(args$destinationPath, cache)
    if (mode == "localOnly") {
      testthat::expect_identical(normalizePath(terra::sources(args$from), winslash = "/"),
                                 normalizePath(sourcePath, winslash = "/"))
    }
    if (mode == "localTrusted") {
      testthat::expect_identical(rawToChar(args$sourcePathRaw),
                                 normalizePath(sourcePath, winslash = "/", mustWork = TRUE))
    }
    testthat::expect_null(args$projectTo)
    testthat::expect_equal(terra::geom(args$cropTo), terra::geom(args$maskTo))
    testthat::expect_equal(unname(as.vector(terra::ext(args$cropTo))), expectedExtent)
    preparedPath <<- args$writeTo
    prepared <- terra::crop(native, args$cropTo, mask = TRUE)
    terra::writeRaster(prepared, preparedPath, overwrite = TRUE)
  }
  modes <- list(reuse = e$prepInputs, localOnly = reproducible::postProcessTo,
                localTrusted = e$processFingerprintedDEM)
  preparedPath <- NULL
  grid <- sim$WB_HartJohnstoneForestClassesMap
  for (mode in names(modes)) {
    expectedFunction <- modes[[mode]]
    for (cells in list(0, 1, 2, NULL)) {
      expectedCells <- if (is.null(cells)) 50 else cells
      expectedExtent <- c(0, 200, 0, 200) + expectedCells * c(-100, 100, -100, 100)
      out <- e$.inputObjects(sim)
      if (expectedCells == 0) {
        testthat::expect_identical(preparedPath,
                                   file.path(cache, "nativeMRDEM", "plotAndPixelGroupAreaDem.tif"))
      } else {
        testthat::expect_identical(dirname(dirname(preparedPath)),
                                   file.path(cache, "nativeMRDEM", paste0("buffer-", expectedCells, "-cells")))
      }
      testthat::expect_equal(terra::res(out$MRDEMMap), c(25, 25))
      testthat::expect_true(terra::compareGeom(out$AspectMap, grid))
      testthat::expect_identical(out$TWIMap, sim$TWIMap)
      testthat::expect_identical(out$DownslopeDistMap, sim$DownslopeDistMap)
    }
  }
  # Reject a bad setting before any preparation; reject angular grids only when used.
  cells <- -1
  testthat::expect_error(e$.inputObjects(sim), "MRDEMBufferCells.*whole number")
  cells <- 1
  terra::crs(sim$WB_HartJohnstoneForestClassesMap) <- "EPSG:4326"
  testthat::expect_error(e$.inputObjects(sim), "projected initialization grid")
})

testthat::test_that("training plot buffers and other inputs keep their original coverage", {
  e <- drainageTestEnv()
  cache <- withr::local_tempdir(tmpdir = Sys.getenv("WB_DRAINAGE_TEST_SCRATCH", unset = tempdir()))
  e$getPaths <- function() list(cachePath = cache, cache = cache)
  e$P <- function(sim) list(MRDEMMode = "reuse", MRDEMBufferCells = cells)
  e$extractURL <- function(...) "https://example.invalid/input"
  e$prepInputs <- function(...) stop("unexpected source preparation")
  e$cacheableWhiteboxFct <- function(...) stop("unexpected WhiteboxTools call")
  e$whiteboxRasterSource <- function(...) invisible(NULL)
  e$fitDrainageModelIfReady <- function(sim, allowDefer) sim
  e$rasterize <- terra::rasterize
  sim <- drainageTestInputs(e)
  sim$WB_VegBasedDrainageModel <- sim$WB_VBD_ClayMap <- sim$EcoProvincesMap <- sim$AspectMap <- NULL
  grid <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 20000,
                      ymin = 0, ymax = 20000, crs = "EPSG:3005", vals = 1:4)
  sim$WB_HartJohnstoneForestClassesMap <- grid
  sim$plotPoints <- terra::vect(data.frame(x = 300000, y = 0), geom = c("x", "y"),
                                crs = terra::crs(grid))
  plotBuffer <- terra::aggregate(terra::buffer(sim$plotPoints, width = 100000))
  oldStudy <- terra::vect(terra::ext(grid), crs = terra::crs(grid))
  largerStudy <- terra::vect(terra::ext(-20000, 40000, -20000, 40000), crs = terra::crs(grid))
  original <- terra::aggregate(rbind(plotBuffer, oldStudy))
  enlarged <- terra::aggregate(rbind(plotBuffer, largerStudy))
  # Intercept the soil expression without executing its external processing.
  e$Cache <- function(FUN, ...) {
    expr <- substitute(FUN)
    if (is.call(expr) && identical(expr[[1L]], quote(getAndPatchCANSISSoilMap))) {
      testthat::expect_equal(terra::geom(eval(expr$plotAndPixelGroupArea, parent.frame())),
                             terra::geom(original))
      return(grid)
    }
    args <- list(...)
    if (identical(FUN, e$prepInputs) && args$targetFile == "mrdem-30-dtm.tif") {
      testthat::expect_equal(terra::geom(args$cropTo), terra::geom(expectedDEM))
      testthat::expect_equal(terra::geom(args$maskTo), terra::geom(expectedDEM))
      return(grid)
    }
    if (identical(FUN, e$prepInputs)) {
      testthat::expect_equal(terra::geom(args$cropTo), terra::geom(original))
      testthat::expect_true(terra::compareGeom(args$projectTo, terra::extend(grid, original)))
      oldStudy$NA_L3NAME <- "test"
      return(oldStudy)
    }
    if (identical(FUN, e$cacheableWhiteboxFct)) return(terra::init(grid, 135))
    stop("unexpected cache call")
  }
  for (cells in c(0, 2)) {
    expectedDEM <- if (cells == 0) original else enlarged
    out <- e$.inputObjects(sim)
    testthat::expect_identical(out$plotPoints, sim$plotPoints)
    testthat::expect_identical(out$WB_HartJohnstoneForestClassesMap, grid)
  }
})

testthat::test_that("supplied DEM derivatives hit Cache until elevations change", {
  testthat::skip_if_not_installed("reproducible")
  e <- drainageTestEnv()
  cache <- withr::local_tempdir(tmpdir = Sys.getenv("WB_DRAINAGE_TEST_SCRATCH", unset = tempdir()))
  e$getPaths <- function() list(cachePath = cache, cache = cache)
  e$Cache <- reproducible::Cache
  e$rast <- terra::rast
  paths <- character()
  # Stand in for the external executable, but use the real Cache and raster IO.
  e$wbt_aspect <- function(dem, output) {
    paths <<- c(paths, dem)
    terra::writeRaster(terra::rast(dem) * 2, output, overwrite = TRUE)
  }
  sim <- drainageTestInputs(e)
  sim$MRDEMMap <- terra::setValues(sim$AspectMap, c(300, 270, 250, NA))
  sim$AspectMap <- NULL

  first <- e$.inputObjects(sim)
  second <- e$.inputObjects(sim)
  testthat::expect_length(paths, 1)
  testthat::expect_equal(terra::values(second$AspectMap), terra::values(first$AspectMap))
  sim$MRDEMMap <- terra::setValues(sim$MRDEMMap, c(301, 270, 250, NA))
  changed <- e$.inputObjects(sim)
  testthat::expect_length(paths, 2)
  testthat::expect_false(identical(paths[1], paths[2]))
  testthat::expect_equal(as.numeric(terra::values(changed$AspectMap))[1], 602)
  testthat::expect_equal(as.numeric(terra::values(first$AspectMap))[1], 600)
})

testthat::test_that("unusable supplied DEM identifies missing derivatives and is skipped when none are missing", {
  e <- drainageTestEnv()
  cache <- withr::local_tempdir(tmpdir = Sys.getenv("WB_DRAINAGE_TEST_SCRATCH", unset = tempdir()))
  e$getPaths <- function() list(cachePath = cache, cache = cache)
  e$Cache <- function(...) stop("unexpected preparation")
  sim <- drainageTestInputs(e)
  sim$MRDEMMap <- terra::init(sim$AspectMap, NA_real_)
  testthat::expect_identical(e$.inputObjects(sim)$MRDEMMap, sim$MRDEMMap)
  testthat::expect_length(list.files(cache), 0)
  sim$TWIMap <- sim$AspectMap <- NULL
  testthat::expect_error(e$.inputObjects(sim), "MRDEMMap.*TWIMap, AspectMap.*finite elevation")
})

testthat::test_that("initialization grids are declared without losing the classifier dependency", {
  e <- drainageTestEnv()
  metadata <- NULL
  bufferDefault <- NULL
  e$defineModule <- function(sim, definition) metadata <<- definition
  e$expectsInput <- e$createsOutput <- function(
    objectName,
    objectClass,
    desc,
    sourceURL = NA
  ) {
    data.frame(objectName = objectName, objectClass = objectClass)
  }
  e$defineParameter <- function(name, type, default, min, max, desc) {
    if (identical(name, "MRDEMBufferCells")) bufferDefault <<- default
    data.frame()
  }
  sys.source(testthat::test_path("..", "..", "WB_VegBasedDrainage.R"), e)
  testthat::expect_equal(bufferDefault, 50)
  testthat::expect_true(all(
    c("WB_HartJohnstoneForestClassesMap", "pixelGroupMap", "rasterToMatch") %in%
      metadata$inputObjects$objectName
  ))
  testthat::expect_identical(
    metadata$loadOrder$after,
    "WB_HartJohnstoneForestClasses"
  )
  testthat::expect_identical(
    metadata$outputObjects$objectName,
    c("WB_VegBasedDrainageMap", "WB_VegBasedDrainageProbabilityMap",
      "WB_VegBasedDrainageAmbiguityMap")
  )
})

testthat::test_that("coupled initialization accepts either grid before the first classification", {
  e <- drainageTestEnv()
  e$drainageHasClassifier <- function(sim) TRUE
  e$Cache <- e$getAndcleanPlotData <- function(...) {
    stop("unexpected preparation")
  }
  for (grid in c("pixelGroupMap", "rasterToMatch")) {
    sim <- drainageTestInputs(e)
    sim[[grid]] <- sim$WB_HartJohnstoneForestClassesMap
    sim$WB_HartJohnstoneForestClassesMap <- NULL
    out <- e$.inputObjects(sim)
    testthat::expect_null(out$WB_HartJohnstoneForestClassesMap)
    testthat::expect_identical(out[[grid]], sim[[grid]])
    testthat::expect_identical(
      out$WB_VegBasedDrainageModel,
      sim$WB_VegBasedDrainageModel
    )
  }
})

testthat::test_that("prediction alignment is independent of model training", {
  e <- drainageTestEnv()
  sim <- drainageTestInputs(e)
  sim$TWIMap <- terra::extend(sim$TWIMap, terra::ext(-100, 300, -100, 300))
  out <- e$.inputObjects(sim)
  testthat::expect_true(terra::compareGeom(
    out$TWIMap,
    out$WB_HartJohnstoneForestClassesMap
  ))
  testthat::expect_false(terra::compareGeom(
    sim$TWIMap,
    sim$WB_HartJohnstoneForestClassesMap,
    stopOnError = FALSE
  ))
})

testthat::test_that("training waits for classification and retains predictor coverage", {
  e <- drainageTestEnv()
  e$drainageHasClassifier <- function(sim) TRUE
  sim <- drainageTestInputs(e)
  forest <- sim$WB_HartJohnstoneForestClassesMap
  sim$WB_HartJohnstoneForestClassesMap <- sim$WB_VegBasedDrainageModel <- NULL
  sim$pixelGroupMap <- forest
  sim$plotPoints <- terra::vect(
    data.frame(x = 50, y = 50, drainage = "poorly.drained"),
    geom = c("x", "y"),
    crs = terra::crs(forest)
  )
  sim$TWIMap <- terra::extend(sim$TWIMap, terra::ext(-100, 300, -100, 300))
  e$fit_WB_VegBasedDrainageModel <- function(...) stop("fit too soon")
  out <- e$.inputObjects(sim)
  testthat::expect_null(out$WB_VegBasedDrainageModel)
  testthat::expect_true(terra::compareGeom(out$TWIMap, sim$TWIMap))
  out$WB_HartJohnstoneForestClassesMap <- forest
  fitted <- FALSE
  e$fit_WB_VegBasedDrainageModel <- function(
    plotPoints,
    covariateMapList,
    pixelDist,
    blockKm
  ) {
    fitted <<- TRUE
    testthat::expect_identical(
      names(covariateMapList),
      c("standtype", names(e$drainagePredictorMaps()))
    )
    testthat::expect_true(terra::compareGeom(covariateMapList$twi, sim$TWIMap))
    drainageTestModel(e)
  }
  out <- e$fitDrainageModelIfReady(out)
  testthat::expect_true(fitted)
  out <- e$alignDrainagePredictionInputs(out, forest)
  testthat::expect_true(terra::compareGeom(out$TWIMap, forest))
})

testthat::test_that("forest normalization always restores six canonical labels", {
  e <- drainageTestEnv()
  for (spruce in c(6, 7)) {
    r <- drainageTestInputs(e)$WB_HartJohnstoneForestClassesMap
    terra::values(r) <- c(spruce, 4, 1, NA)
    r <- terra::as.factor(r)
    levels(r) <- data.frame(
      value = 1:7,
      class = c(
        "deci",
        "mixed",
        "conimix",
        "jackpine",
        "larch",
        "wd_spruce",
        "pd_spruce"
      )
    )
    names(r) <- "wrong_name"
    out <- e$canonicalDrainageForest(r)
    testthat::expect_equal(as.vector(terra::values(out)), c(6, 4, 1, NA))
    testthat::expect_equal(
      terra::levels(out)[[1]]$class,
      c("deci", "mixed", "conimix", "jackpine", "larch", "spruce")
    )
    testthat::expect_identical(names(out), "standtype")
    testthat::expect_identical(names(r), "wrong_name")
    testthat::expect_equal(terra::values(r)[1], spruce)
  }
})

testthat::test_that("raster validation uses terra dispatch even when base is.factor is in scope", {
  e <- drainageTestEnv()
  e$is.factor <- base::is.factor
  r <- e$canonicalDrainageForest(drainageTestInputs(e)$WB_HartJohnstoneForestClassesMap)
  testthat::expect_false(base::is.factor(r))
  testthat::expect_true(terra::is.factor(r))
  testthat::expect_s4_class(e$validateDrainagePredictor(r, "standtype", terra::levels(r)[[1]]$class),
    "SpatRaster")
  testthat::expect_error(e$validateDrainagePredictor(r, "numeric", NULL), "must be numeric")
})

testthat::test_that("training can bootstrap before classification with supplied standtype", {
  e <- drainageTestEnv()
  sim <- drainageTestInputs(e)
  sim$WB_HartJohnstoneForestClassesMap <- sim$WB_VegBasedDrainageModel <- NULL
  sim$plotPoints <- data.frame(
    standtype = factor("spruce"),
    drainage = "poorly.drained"
  )
  e$fit_WB_VegBasedDrainageModel <- function(
    plotPoints,
    covariateMapList,
    pixelDist,
    blockKm
  ) {
    testthat::expect_identical(
      names(covariateMapList),
      names(e$drainagePredictorMaps())
    )
    drainageTestModel(e)
  }
  out <- e$fitDrainageModelIfReady(sim, allowDefer = TRUE)
  testthat::expect_s3_class(out$WB_VegBasedDrainageModel, "suppliedModel")
})

testthat::test_that("missing maps and incompatible geometry fail before prediction", {
  e <- drainageTestEnv()
  sim <- drainageTestInputs(e)
  args <- c(
    list(
      WB_VegBasedDrainageModel = sim$WB_VegBasedDrainageModel,
      HJForestClassesMap = sim$WB_HartJohnstoneForestClassesMap
    ),
    sim[unname(e$drainagePredictorMaps())]
  )
  args$TWIMap <- NULL
  args["TWIMap"] <- list(NULL)
  testthat::expect_error(do.call(e$computeDrainageMap, args), "twi")
  args$TWIMap <- terra::extend(sim$TWIMap, terra::ext(-100, 300, -100, 300))
  testthat::expect_error(do.call(e$computeDrainageMap, args), "geometry.*twi")
  args$HJForestClassesMap <- NULL
  args["HJForestClassesMap"] <- list(NULL)
  testthat::expect_error(
    do.call(e$computeDrainageMap, args),
    "ForestClassesMap"
  )
})

testthat::test_that("single-process prediction preserves canonical schema and missing cells", {
  testthat::skip_if_not_installed("randomForest")
  testthat::local_mocked_bindings(
    makeCluster = function(...) stop("Prediction must not start workers."),
    .package = "parallel"
  )
  e <- drainageTestEnv()
  labels <- c("deci", "mixed", "conimix", "jackpine", "larch", "spruce")
  train <- data.frame(
    standtype = factor(rep(labels, each = 4), levels = labels)
  )
  for (nm in names(e$drainagePredictorMaps())) {
    train[[nm]] <- 1
  }
  train$drainage <- factor(
    ifelse(train$standtype == "spruce", "poorly.drained", "well.drained"),
    levels = c("poorly.drained", "well.drained")
  )
  model <- randomForest::randomForest(
    drainage ~ .,
    train,
    ntree = 1,
    mtry = 9,
    replace = FALSE,
    sampsize = nrow(train),
    nodesize = 1
  )
  # Both spruce codes must predict alike without changing the caller's layer names.
  for (spruce in c(6, 7)) {
    sim <- drainageTestInputs(e)
    terra::values(sim$WB_HartJohnstoneForestClassesMap) <- c(spruce, 4, 1, NA)
    args <- c(
      list(
        WB_VegBasedDrainageModel = model,
        HJForestClassesMap = sim$WB_HartJohnstoneForestClassesMap
      ),
      sim[unname(e$drainagePredictorMaps())]
    )
    out <- do.call(e$computeDrainageMap, args)
    testthat::expect_equal(as.vector(terra::values(out)), c(1, 2, 2, NA))
    testthat::expect_identical(names(out), "drainage")
    testthat::expect_equal(
      terra::levels(out)[[1]]$class,
      c("poorly.drained", "well.drained")
    )
    testthat::expect_identical(names(sim$TWIMap), "incoming_TWIMap")
  }
})

testthat::test_that("supplied models prepare and predict with only their required layers", {
  testthat::skip_if_not_installed("randomForest")
  testthat::skip_if_not_installed("caret")
  e <- drainageTestEnv()
  e$Cache <- function(...) stop("unexpected preparation for an unused layer")
  e$ncell <- terra::ncell
  e$P <- function(sim) list(MRDEMMode = "localOnly", MRDEMBufferCells = 0, predictionWorkers = 1L)
  train <- data.frame(twi = rep(1:2, each = 10), drainage = factor(
    rep(c("poorly.drained", "well.drained"), each = 10)))
  grid <- drainageTestInputs(e)$WB_HartJohnstoneForestClassesMap
  for (model in list(
    randomForest::randomForest(drainage ~ twi, train, ntree = 1, replace = FALSE, sampsize = nrow(train)),
    caret::train(drainage ~ twi, data = train, method = "rf",
                 trControl = caret::trainControl(method = "none"), tuneGrid = data.frame(mtry = 1),
                 ntree = 1, replace = FALSE, sampsize = nrow(train))
  )) {
    sim <- list(WB_VegBasedDrainageModel = model, WB_HartJohnstoneForestClassesMap = grid,
                TWIMap = terra::setValues(grid, c(1, 2, NA, 2)), AspectMap = "unused")
    ready <- e$.inputObjects(sim)
    testthat::expect_identical(ready$AspectMap, "unused")
    out <- e$reComputeDrainageMap(ready)$WB_VegBasedDrainageMap
    testthat::expect_equal(as.numeric(terra::values(out)), c(1, 2, NA, NA))
    sim$TWIMap <- NULL
    testthat::expect_error(e$reComputeDrainageMap(sim), "TWIMap")
    testthat::expect_error(e$computeDrainageMap(model, grid, terra::init(grid, Inf)), "twi.*infinite")
  }
  names(train)[1] <- "unmapped"
  model <- randomForest::randomForest(drainage ~ unmapped, train, ntree = 1)
  testthat::expect_error(e$drainagePredictorSchema(model), "No drainage raster source.*unmapped")
})

testthat::test_that("opt-in drainage diagnostics preserve the class map, grid and RNG", {
  testthat::skip_if_not_installed("randomForest")
  testthat::skip_if_not_installed("caret")
  withr::local_seed(13)
  e <- drainageTestEnv()
  e$ncell <- terra::ncell
  e$P <- function(sim) list(predictionWorkers = 1L, outputDrainageDiagnostics = sim$diagnostics)
  train <- data.frame(twi = rep(1:10, each = 4), drainage = factor(
    rep(c("poorly.drained", "well.drained", "poorly.drained", "poorly.drained"), 10)))
  models <- list(
    randomForest::randomForest(drainage ~ twi, train, ntree = 10),
    caret::train(drainage ~ twi, data = train, method = "rf",
                 trControl = caret::trainControl(method = "none"), tuneGrid = data.frame(mtry = 1),
                 ntree = 10)
  )
  grid <- drainageTestInputs(e)$WB_HartJohnstoneForestClassesMap
  for (model in models) {
    sim <- list(WB_VegBasedDrainageModel = model, WB_HartJohnstoneForestClassesMap = grid,
                # Only one cell has both a forest class and a usable predictor.
                TWIMap = terra::setValues(grid, c(1, NA, NA, 2)))
    set.seed(43)
    baseline <- e$reComputeDrainageMap(sim)
    classSeed <- .Random.seed
    testthat::expect_null(baseline$WB_VegBasedDrainageProbabilityMap)
    testthat::expect_null(baseline$WB_VegBasedDrainageAmbiguityMap)

    sim$diagnostics <- TRUE
    set.seed(43)
    out <- e$reComputeDrainageMap(sim)
    testthat::expect_identical(.Random.seed, classSeed)
    classMap <- out$WB_VegBasedDrainageMap
    scores <- out$WB_VegBasedDrainageProbabilityMap
    ambiguity <- out$WB_VegBasedDrainageAmbiguityMap
    testthat::expect_equal(terra::values(classMap), terra::values(baseline$WB_VegBasedDrainageMap))
    testthat::expect_identical(terra::levels(classMap), terra::levels(baseline$WB_VegBasedDrainageMap))
    testthat::expect_true(terra::compareGeom(scores, ambiguity, grid))
    testthat::expect_identical(names(scores), c("poorly.drained", "well.drained"))
    expected <- as.numeric(stats::predict(model, data.frame(twi = 1), type = "prob"))
    testthat::expect_equal(as.numeric(terra::values(scores)[1, ]), expected, tolerance = 1e-7)
    testthat::expect_true(all(is.na(terra::values(scores)[-1, ])))
    testthat::expect_equal(as.numeric(terra::values(ambiguity)),
                           c(1 - abs(diff(expected)), NA, NA, NA), tolerance = 1e-7)
  }

  sim$TWIMap <- terra::init(grid, NA_real_)
  out <- e$reComputeDrainageMap(sim)
  testthat::expect_identical(names(out$WB_VegBasedDrainageProbabilityMap),
                             c("poorly.drained", "well.drained"))
  testthat::expect_true(all(is.na(terra::values(out$WB_VegBasedDrainageProbabilityMap))))
  testthat::expect_true(all(is.na(terra::values(out$WB_VegBasedDrainageAmbiguityMap))))
})

testthat::test_that("observed categories must match labels from the fitted formula", {
  testthat::skip_if_not_installed("caret")
  testthat::skip_if_not_installed("randomForest")
  e <- drainageTestEnv()
  train <- data.frame(standtype = factor(rep(c("deci", "spruce"), each = 10)), drainage = factor(
    rep(c("well.drained", "poorly.drained"), each = 10)))
  model <- caret::train(drainage ~ standtype, data = train, method = "rf",
                        trControl = caret::trainControl(method = "none"), tuneGrid = data.frame(mtry = 1),
                        ntree = 1, replace = FALSE, sampsize = nrow(train))
  testthat::expect_identical(names(e$drainagePredictorSchema(model)), "standtype")
  grid <- drainageTestInputs(e)$WB_HartJohnstoneForestClassesMap
  testthat::expect_error(e$computeDrainageMap(model, grid), "standtype.*jackpine")
  grid <- terra::setValues(grid, c(7, 1, 1, NA))
  testthat::expect_equal(as.numeric(terra::values(e$computeDrainageMap(model, grid))), c(1, 2, 2, NA))
})

testthat::test_that("a forward fit records provenance and reloads for prediction", {
  for (pkg in c("caret", "randomForest", "pROC", "reproducible")) {
    testthat::skip_if_not_installed(pkg)
  }
  e <- drainageTestEnv()
  folder <- withr::local_tempdir(tmpdir = Sys.getenv("WB_DRAINAGE_TEST_SCRATCH", unset = tempdir()))
  path <- file.path(folder, "drainage.rds")
  e$P <- function(sim) c(list(MRDEMMode = "reuse", MRDEMBufferCells = 0, searchDistInPixelNb = 0,
                             predictionWorkers = 1L), sim$modelFiles)
  e$ncell <- terra::ncell
  e$twoClassSummary <- caret::twoClassSummary
  e$train <- caret::train
  e$confusionMatrix <- caret::confusionMatrix
  e$varImp <- caret::varImp
  # Fit a real model but keep resampling small and avoid production caches.
  e$Cache <- function(fun, formula, data, method, trControl, ...) {
    trControl$number <- 2
    trControl$repeats <- 1
    fun(formula, data = data, method = method, trControl = trControl, metric = "ROC",
        tuneGrid = data.frame(mtry = ncol(data) - 1L), ntree = 11)
  }
  sim <- drainageTestInputs(e)
  grid <- terra::setValues(sim$WB_HartJohnstoneForestClassesMap, c(6, 1, 1, NA))
  sim$WB_HartJohnstoneForestClassesMap <- grid
  sim$WB_VegBasedDrainageModel <- NULL
  sim$DownslopeDistMap <- terra::setValues(grid, c(1, 100, 1, 100))
  terra::units(sim$DownslopeDistMap) <- "m"
  sim$EcoProvincesMap <- terra::as.factor(terra::setValues(grid, c(1, 1, 2, 2)))
  sim$EcoProvincesMap <- methods::selectMethod("levels<-", "SpatRaster")(
    sim$EcoProvincesMap, data.frame(id = 1:2, province = c("north", "south"))
  )
  sim$plotPoints <- terra::vect(data.frame(
    x = rep(c(50, 150), each = 20), y = rep(c(50, 150), times = 20),
    standtype = factor(rep(c("deci", "spruce"), times = 20)),
    drainage = factor(rep(c("poorly.drained", "well.drained"), each = 20))
  ), geom = c("x", "y"), crs = terra::crs(grid))
  sim$modelFiles <- list(drainageModelOutputPath = path)
  invisible(utils::capture.output(fitted <- suppressMessages(e$.inputObjects(sim))))
  testthat::expect_true(file.exists(path))
  testthat::expect_length(list.files(folder, all.files = TRUE, no.. = TRUE), 1)
  model <- fitted$WB_VegBasedDrainageModel
  record <- attr(model, "drainageProvenance")
  testthat::expect_identical(record$predictors$standtype, c("deci", "spruce"))
  testthat::expect_identical(record$predictors$ecoprov, c("north", "south"))
  testthat::expect_identical(record$units[["downslope_dist"]], "m")
  testthat::expect_identical(record$training$seed, 1990L)
  testthat::expect_match(record$training$trainChecksum, "^[a-f0-9]{64}$")
  testthat::expect_match(record$training$plotChecksum, "^[a-f0-9]{64}$")
  testthat::expect_equal(c(record$training$nTrain, record$training$nTest), c(28, 12))
  testthat::expect_equal(sum(record$validation$heldOut$table), 12)
  testthat::expect_identical(record$validation$split, "random stratified (not spatial)")
  testthat::expect_match(record$validation$fallbackReason, "No contiguous block split")
  testthat::expect_equal(record$training$nExcluded, 0)
  testthat::expect_equal(sum(record$training$extraction$summary$substituted), 0)
  testthat::expect_identical(record$software$packages[["caret"]], as.character(utils::packageVersion("caret")))
  testthat::expect_error(e$.inputObjects(sim), "output already exists")

  # Automatic reuse writes a single shared input file on the first run only.
  sharedDir <- file.path(folder, "inputs")
  dir.create(sharedDir)
  e$getPaths <- function() list(inputPath = sharedDir)
  sharedPath <- file.path(sharedDir, "WB_VegBasedDrainageModel.rds")
  automatic <- sim
  automatic$modelFiles <- list(reuseSavedModel = TRUE)
  fits <- 0L
  e$fit_WB_VegBasedDrainageModel <- function(...) {
    fits <<- fits + 1L
    model
  }
  first <- e$.inputObjects(automatic)
  testthat::expect_true(file.exists(sharedPath))
  testthat::expect_identical(fits, 1L)
  automatic$plotPoints <- NULL
  second <- e$.inputObjects(automatic)
  testthat::expect_null(second$plotPoints)
  testthat::expect_identical(fits, 1L)
  testthat::expect_identical(attr(second$WB_VegBasedDrainageModel, "drainageProvenance"),
                             attr(first$WB_VegBasedDrainageModel, "drainageProvenance"))
  incompatible <- automatic
  incompatible$DownslopeDistMap <- terra::deepcopy(automatic$DownslopeDistMap)
  terra::units(incompatible$DownslopeDistMap) <- "km"
  testthat::expect_error(e$.inputObjects(incompatible), "downslope_dist.*units mismatch")
  writeLines("not an RDS", sharedPath)
  testthat::expect_error(e$.inputObjects(automatic), "Cannot read drainage model RDS")
  testthat::expect_identical(readLines(sharedPath), "not an RDS")
  testthat::expect_identical(fits, 1L)
  for (param in c("drainageModelInputPath", "drainageModelOutputPath")) {
    conflict <- automatic
    conflict$modelFiles[[param]] <- path
    testthat::expect_error(e$.inputObjects(conflict), "reuseSavedModel cannot be combined")
  }
  conflict <- automatic
  conflict$WB_VegBasedDrainageModel <- model
  testthat::expect_error(e$.inputObjects(conflict), "reuseSavedModel cannot be combined")

  # Replay without plots or training; use only the saved model's predictors.
  e$Cache <- e$fit_WB_VegBasedDrainageModel <- e$getAndcleanPlotData <- function(...) stop("unexpected preparation")
  sim$plotPoints <- NULL
  sim$modelFiles <- list(drainageModelInputPath = path)
  loaded <- e$.inputObjects(sim)
  testthat::expect_identical(attr(loaded$WB_VegBasedDrainageModel, "drainageProvenance"), record)
  testthat::expect_null(loaded$plotPoints)
  testthat::expect_equal(
    terra::values(suppressMessages(e$reComputeDrainageMap(loaded)$WB_VegBasedDrainageMap)),
    terra::values(suppressMessages(e$reComputeDrainageMap(fitted)$WB_VegBasedDrainageMap))
  )

  # Conflicting declarations fail even before alignment; unknown units are allowed.
  terra::units(sim$DownslopeDistMap) <- "km"
  testthat::expect_error(e$.inputObjects(sim), "downslope_dist.*units mismatch.*'m'.*'km'")
  loaded$DownslopeDistMap <- sim$DownslopeDistMap
  testthat::expect_error(e$reComputeDrainageMap(loaded), "downslope_dist.*units mismatch")
  terra::units(sim$DownslopeDistMap) <- ""
  testthat::expect_null(e$.inputObjects(sim)$plotPoints)
  loaded <- e$.inputObjects(sim)
  loaded$EcoProvincesMap <- methods::selectMethod("levels<-", "SpatRaster")(
    loaded$EcoProvincesMap, data.frame(id = 1:2, province = c("north", "new"))
  )
  testthat::expect_error(suppressMessages(e$reComputeDrainageMap(loaded)), "ecoprov.*unknown categories.*new")
  sim$WB_VegBasedDrainageModel <- model
  testthat::expect_error(e$.inputObjects(sim), "Choose only one drainage model option")
})

testthat::test_that("loading rejects absent, unreadable and incompatible model artifacts", {
  testthat::skip_if_not_installed("randomForest")
  e <- drainageTestEnv()
  folder <- withr::local_tempdir(tmpdir = Sys.getenv("WB_DRAINAGE_TEST_SCRATCH", unset = tempdir()))
  path <- file.path(folder, "drainage.rds")
  testthat::expect_error(e$loadDrainageModel(path), "RDS not found")
  writeLines("not an RDS", path)
  testthat::expect_error(e$loadDrainageModel(path), "Cannot read drainage model RDS")
  train <- data.frame(twi = rep(1:2, each = 10), drainage = factor(
    rep(c("poorly.drained", "well.drained"), each = 10)))
  model <- randomForest::randomForest(drainage ~ twi, train, ntree = 1)
  saveRDS(model, path)
  testthat::expect_error(e$loadDrainageModel(path), "version 1 training provenance")
  record <- list(version = 1L, predictors = list(twi = "not a numeric predictor"),
                 units = c(twi = NA_character_), response = model$classes)
  attr(model, "drainageProvenance") <- record
  saveRDS(model, path)
  testthat::expect_error(e$loadDrainageModel(path), "predictor schema does not match")
  record$predictors <- e$drainagePredictorSchema(model)
  record$response <- rev(record$response)
  attr(model, "drainageProvenance") <- record
  saveRDS(model, path)
  testthat::expect_error(e$loadDrainageModel(path), "response levels")
})

testthat::test_that("prediction worker counts are validated", {
  e <- drainageTestEnv()
  testthat::expect_identical(e$validatePredictionWorkers(1), 1L)
  testthat::expect_identical(e$validatePredictionWorkers(2L), 2L)
  for (bad in list(
    NULL,
    numeric(),
    c(1, 2),
    NA,
    NaN,
    Inf,
    0,
    -1,
    1.5,
    TRUE,
    "2"
  )) {
    testthat::expect_error(e$validatePredictionWorkers(bad), "positive integer")
  }
})

testthat::test_that("configured parallel prediction matches untied serial predictions", {
  testthat::skip_if_not_installed("randomForest")
  testthat::skip_if_not_installed("caret")
  e <- drainageTestEnv()
  sim <- drainageTestInputs(e)
  train <- data.frame(
    twi = rep(1:2, each = 10),
    drainage = factor(rep(c("poorly.drained", "well.drained"), each = 10))
  )
  # Use a numeric predictor shared by the test rasters, avoiding random vote ties.
  model <- randomForest::randomForest(
    drainage ~ twi,
    train,
    ntree = 1,
    replace = FALSE,
    sampsize = nrow(train)
  )
  args <- c(
    list(
      WB_VegBasedDrainageModel = model,
      HJForestClassesMap = sim$WB_HartJohnstoneForestClassesMap
    ),
    sim[unname(e$drainagePredictorMaps())]
  )
  serial <- do.call(e$computeDrainageMap, args)
  parallel <- do.call(
    e$computeDrainageMap,
    c(args, list(predictionWorkers = 2L))
  )
  testthat::expect_equal(terra::values(parallel), terra::values(serial))
  testthat::expect_equal(levels(parallel), levels(serial))
  args$outputDrainageDiagnostics <- TRUE
  serial <- do.call(e$computeDrainageMap, args)
  parallel <- do.call(e$computeDrainageMap, c(args, list(predictionWorkers = 2L)))
  testthat::expect_equal(terra::values(parallel$probabilityMap), terra::values(serial$probabilityMap))
  testthat::expect_equal(terra::values(parallel$ambiguityMap), terra::values(serial$ambiguityMap))
})

testthat::test_that("prediction event forwards its configured worker count", {
  e <- drainageTestEnv()
  e$P <- function(sim) list(predictionWorkers = 3)
  e$ncell <- terra::ncell
  e$computeDrainageMap <- function(..., predictionWorkers) {
    testthat::expect_identical(predictionWorkers, 3)
    "predicted"
  }
  out <- e$reComputeDrainageMap(drainageTestInputs(e))
  testthat::expect_identical(out$WB_VegBasedDrainageMap, "predicted")
})

testthat::test_that("recurrence is anchored, bounded and retains priority 8.6", {
  e <- drainageTestEnv()
  e$mod <- new.env()
  e$params <- function(sim) {
    list(WB_HartJohnstoneForestClasses = list(WB_HJForestClassesTimeStep = 0.1))
  }
  e$drainageHasClassifier <- function(sim) TRUE
  e$start <- function(sim) 3.25
  e$end <- function(sim) 3.55
  e$time <- function(sim) sim$now
  e$reComputeDrainageMap <- function(sim) sim
  e$scheduleEvent <- function(sim, eventTime, moduleName, eventType, priority) {
    sim$queue <- rbind(sim$queue, c(eventTime, priority))
    sim
  }
  sim <- e$doEvent.WB_VegBasedDrainage(list(now = 3.25), 3.25, "init")
  for (i in 0:3) {
    sim$now <- 3.25 + i * 0.1
    sim <- e$doEvent.WB_VegBasedDrainage(sim, sim$now, "reComputeDrainageMap")
  }
  testthat::expect_equal(sim$queue[, 1], 3.25 + (0:3) * 0.1)
  testthat::expect_equal(sim$queue[, 2], rep(8.6, 4))
})
