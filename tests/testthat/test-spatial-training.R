testthat::test_that("native extraction projects points and reports bounded substitutions", {
  testthat::skip_if_not_installed("terra")
  e <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)
  r <- terra::rast(nrows = 3, ncols = 3, xmin = 0, xmax = 300,
                   ymin = 0, ymax = 300, crs = "EPSG:3978",
                   vals = c(1, 2, 1, 1, NA, 1, 1, 1, 1))
  category <- terra::as.factor(r)
  category <- methods::selectMethod("levels<-", "SpatRaster")(
    category, data.frame(code = 1:2, label = c("north", "south")))
  xy <- rbind(c(150, 150), c(50, 150), c(-50, 150))
  points <- terra::project(terra::vect(xy, crs = terra::crs(r)), "EPSG:4326")
  other <- terra::rast(nrows = 4, ncols = 6, xmin = -96, xmax = -94,
                       ymin = 48, ymax = 50, crs = "EPSG:4326", vals = 42)
  maps <- list(twi = r, ecoprov = category, aspect = other)
  none <- e$extractDrainagePredictors(points, maps, 0.99, diagnostics = TRUE)
  testthat::expect_true(is.na(none$points$twi[1]))
  testthat::expect_true(is.na(none$points$ecoprov[1]))
  fit <- e$extractDrainagePredictors(points, maps, 1, diagnostics = TRUE)
  testthat::expect_equal(fit$points$twi[1], 2)
  testthat::expect_identical(as.character(fit$points$ecoprov), c("south", "north", NA))
  testthat::expect_equal(fit$points$aspect, rep(42, 3))
  testthat::expect_equal(terra::crds(fit$points), terra::crds(points))
  testthat::expect_equal(fit$substitutions$ecoprov$plotRow, 1)
  testthat::expect_equal(fit$substitutions$ecoprov$distancePixels, 1)
  testthat::expect_equal(fit$substitutions$ecoprov$distanceMetres, 100, tolerance = 1e-6)
  testthat::expect_equal(unname(fit$summary$outside), c(1, 1, 0))
  testthat::expect_true(is.na(terra::values(r)[5]))
  testthat::expect_error(e$extractDrainagePredictors(points, maps, -1), "nonnegative")
})

testthat::test_that("spatial holdout and tuning never divide blocks", {
  testthat::skip_if_not_installed("terra")
  e <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)
  points <- terra::vect(cbind(rep(seq(1000, 301000, 50000), each = 8), 1000), crs = "EPSG:3978")
  response <- factor(rep(c("poorly.drained", "well.drained"), 28))
  plan <- e$drainageValidationSplit(points, response, 50)
  testthat::expect_null(plan$fallback)
  testthat::expect_length(intersect(plan$block[plan$train], plan$block[plan$test]), 0)
  testthat::expect_equal(as.integer(table(response[plan$test])), c(8, 8))
  revPlan <- e$drainageValidationSplit(points[56:1, ], rev(response), 50)
  testthat::expect_setequal(plan$test, 57L - revPlan$test)
  block <- plan$block[plan$train]
  trainY <- response[plan$train]
  withr::local_seed(1990)
  folds <- e$drainageTuningFolds(block, trainY)
  testthat::expect_length(folds, 5)
  for (idx in folds) {
    testthat::expect_length(intersect(block[idx], block[-idx]), 0)
    testthat::expect_true(all(table(trainY[-idx]) >= 2))
  }
  testthat::expect_null(e$drainageTuningFolds(rep("one", length(block)), trainY))
  fallback <- e$drainageValidationSplit(points, response, 1000)
  testthat::expect_match(fallback$fallback, "No contiguous block split")
  testthat::expect_equal(as.integer(table(response[fallback$test])), c(8, 8))
  testthat::expect_error(e$drainageValidationSplit(points, response, 0), "positive")
  testthat::expect_error(e$drainageValidationSplit(points[1:12, ], response[1:12], 50), "seven")
})

testthat::test_that("a real fit records spatial scores on plots excluded from tuning", {
  for (pkg in c("terra", "caret", "randomForest", "pROC", "reproducible")) {
    testthat::skip_if_not_installed(pkg)
  }
  e <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)
  e$train <- caret::train
  e$twoClassSummary <- caret::twoClassSummary
  e$confusionMatrix <- caret::confusionMatrix
  e$varImp <- caret::varImp
  e$Cache <- function(fun, formula, data, method, trControl, metric, ...) {
    fun(formula, data = data, method = method, trControl = trControl, metric = metric,
        tuneGrid = data.frame(mtry = 2L), ntree = 15)
  }
  r <- terra::rast(nrows = 2, ncols = 7, xmin = 0, xmax = 350000,
                   ymin = 0, ymax = 100000, crs = "EPSG:3978", vals = 1:14)
  points <- terra::vect(data.frame(
    x = rep(seq(1000, 301000, 50000), each = 8), y = rep(c(1000, 51000), 28),
    drainage = rep(c("poorly-drained", "well-drained"), 28), extra = seq_len(56)),
    geom = c("x", "y"), crs = terra::crs(r))
  fit <- function() {
    invisible(utils::capture.output(model <- suppressMessages(
      e$fit_WB_VegBasedDrainageModel(points, list(twi = r, aspect = 2 * r)))))
    model
  }
  withr::local_seed(21, .rng_kind = "L'Ecuyer-CMRG", .rng_normal_kind = "Inversion")
  expectedDraws <- stats::runif(3)
  set.seed(21)
  callerSeed <- .Random.seed
  callerKind <- RNGkind()
  model <- fit()
  testthat::expect_identical(.Random.seed, callerSeed)
  testthat::expect_identical(RNGkind(), callerKind)
  testthat::expect_identical(stats::runif(3), expectedDraws)

  set.seed(74, kind = "Mersenne-Twister")
  repeated <- fit()
  record <- attr(model, "drainageProvenance")
  repeatedRecord <- attr(repeated, "drainageProvenance")
  testthat::expect_identical(record$training$rngKind, c("Mersenne-Twister", "Inversion", "Rejection"))
  testthat::expect_identical(record$validation, repeatedRecord$validation)
  testthat::expect_identical(model$control$index, repeated$control$index)
  testthat::expect_identical(model$finalModel$forest, repeated$finalModel$forest)
  testthat::expect_identical(record$validation$split, "spatial block holdout")
  testthat::expect_null(record$validation$fallbackReason)
  testthat::expect_null(record$validation$tuningFallbackReason)
  testthat::expect_equal(sum(record$validation$heldOut$table), record$training$nTest)
  testthat::expect_equal(record$training$nTest, 16)
  testthat::expect_setequal(names(record$predictors), c("twi", "aspect"))
  training <- subset(record$validation$blocks, partition == "train")
  testing <- subset(record$validation$blocks, partition == "test")
  testthat::expect_length(intersect(training$block, testing$block), 0)
  for (idx in model$control$index) {
    testthat::expect_length(intersect(training$block[idx], training$block[-idx]), 0)
  }

  e$Cache <- function(...) {
    stats::runif(1)
    stop("Intentional fitting error")
  }
  set.seed(85, kind = "L'Ecuyer-CMRG")
  callerSeed <- .Random.seed
  callerKind <- RNGkind()
  testthat::expect_error(fit(), "Intentional fitting error")
  testthat::expect_identical(.Random.seed, callerSeed)
  testthat::expect_identical(RNGkind(), callerKind)

  rm(".Random.seed", envir = .GlobalEnv)
  testthat::expect_error(fit(), "Intentional fitting error")
  testthat::expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
})
