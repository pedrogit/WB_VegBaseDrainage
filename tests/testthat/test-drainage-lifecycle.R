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
    list(searchDistInPixelNb = 1, WB_VegBasedDrainageTimeStep = NA_real_)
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
    WB_VegBasedDrainageModel = structure(list(), class = "suppliedModel")
  )
  for (nm in e$drainagePredictorMaps()) {
    sim[[nm]] <- terra::init(r, 1)
    names(sim[[nm]]) <- paste0("incoming_", nm)
  }
  sim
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
  e$Cache <- e$getAndcleanPlotData <- function(...) {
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

testthat::test_that("initialization grids are declared without losing the classifier dependency", {
  e <- drainageTestEnv()
  metadata <- NULL
  e$defineModule <- function(sim, definition) metadata <<- definition
  e$expectsInput <- e$createsOutput <- function(
    objectName,
    objectClass,
    desc,
    sourceURL = NA
  ) {
    data.frame(objectName = objectName, objectClass = objectClass)
  }
  e$defineParameter <- function(...) data.frame()
  sys.source(testthat::test_path("..", "..", "WB_VegBasedDrainage.R"), e)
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
    "WB_VegBasedDrainageMap"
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
    pixelDist
  ) {
    fitted <<- TRUE
    testthat::expect_identical(
      names(covariateMapList),
      c("standtype", names(e$drainagePredictorMaps()))
    )
    testthat::expect_true(terra::compareGeom(covariateMapList$twi, sim$TWIMap))
    structure(list(), class = "suppliedModel")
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
      levels(out)[[1]]$class,
      c("deci", "mixed", "conimix", "jackpine", "larch", "spruce")
    )
    testthat::expect_identical(names(out), "standtype")
    testthat::expect_identical(names(r), "wrong_name")
    testthat::expect_equal(terra::values(r)[1], spruce)
  }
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
    pixelDist
  ) {
    testthat::expect_identical(
      names(covariateMapList),
      names(e$drainagePredictorMaps())
    )
    structure(list(), class = "suppliedModel")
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

testthat::test_that("prediction uses canonical schema despite incoming layer names", {
  testthat::skip_if_not_installed("randomForest")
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
    testthat::expect_identical(names(sim$TWIMap), "incoming_TWIMap")
  }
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
