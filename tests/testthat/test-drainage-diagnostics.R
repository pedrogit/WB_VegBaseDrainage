testthat::test_that("SpaDES publishes drainage diagnostics only when enabled", {
  for (pkg in c("SpaDES.core", "caret", "randomForest", "terra")) {
    testthat::skip_if_not_installed(pkg)
  }
  withr::local_options(list(spades.useRequire = FALSE, Require.install = FALSE,
                            Require.offlineMode = TRUE, cli.unicode = FALSE))
  root <- withr::local_tempdir(tmpdir = Sys.getenv("WB_DRAINAGE_TEST_SCRATCH", unset = tempdir()))
  name <- "WB_VegBasedDrainage"
  module_path <- file.path(root, "modules")
  target <- file.path(module_path, name)
  dir.create(target, recursive = TRUE)
  stopifnot(all(file.copy(file.path("..", "..", c(paste0(name, ".R"), "R")),
                          target, recursive = TRUE)))

  grid <- terra::rast(nrows = 1, ncols = 4, xmin = 0, xmax = 400, ymin = 0, ymax = 100,
                      crs = "EPSG:3005", vals = c(1, 1, 1, NA))
  train <- data.frame(twi = rep(1:2, each = 10), drainage = factor(
    rep(c("poorly.drained", "well.drained"), each = 10)))
  withr::local_seed(13)
  model <- randomForest::randomForest(drainage ~ twi, train, ntree = 1, replace = FALSE,
                                      sampsize = nrow(train))
  run <- function(enable) {
    path <- file.path(root, as.character(enable))
    sim <- SpaDES.core::simInit(
      modules = name,
      params = if (enable) list(WB_VegBasedDrainage = list(outputDrainageDiagnostics = TRUE)) else list(),
      times = list(start = 0, end = 10, timeunit = "year"),
      objects = list(WB_HartJohnstoneForestClassesMap = grid,
                     WB_VegBasedDrainageModel = model,
                     TWIMap = terra::setValues(grid, c(1, 2, NA, 2))),
      paths = list(modulePath = module_path, inputPath = file.path(path, "inputs"),
                   outputPath = file.path(path, "outputs"), cachePath = file.path(path, "cache"))
    )
    SpaDES.core::spades(sim)
  }

  off <- run(FALSE)
  on <- run(TRUE)
  testthat::expect_null(off$WB_VegBasedDrainageProbabilityMap)
  testthat::expect_null(off$WB_VegBasedDrainageAmbiguityMap)
  testthat::expect_equal(as.numeric(terra::values(off$WB_VegBasedDrainageMap)), c(1, 2, NA, NA))
  testthat::expect_equal(terra::values(off$WB_VegBasedDrainageMap), terra::values(on$WB_VegBasedDrainageMap))
  testthat::expect_equal(unname(terra::values(on$WB_VegBasedDrainageProbabilityMap)),
                         cbind(c(1, 0, NA, NA), c(0, 1, NA, NA)))
  testthat::expect_equal(as.numeric(terra::values(on$WB_VegBasedDrainageAmbiguityMap)), c(0, 0, NA, NA))
  done <- as.data.frame(SpaDES.core::completed(on))
  testthat::expect_equal(done$eventTime[done$eventType == "reComputeDrainageMap"], c(0, 10))
})
