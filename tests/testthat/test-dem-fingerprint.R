testthat::test_that("immutable DEM manifests reuse checksums and fail closed", {
  testthat::skip_if_not_installed("digest")
  e <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)
  root <- Sys.getenv("PA_SCRATCH_DIR")
  testthat::skip_if(!nzchar(root), "Set PA_SCRATCH_DIR for filesystem tests")
  folder <- tempfile("fingerprint-test-", tmpdir = root)
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  path <- file.path(folder, "dem.bin")
  writeBin(charToRaw("original"), path)
  first <- e$fingerprintLocalDEM(path)
  manifest <- paste0(path, ".sha256.rds")
  before <- readRDS(manifest)
  testthat::expect_identical(e$fingerprintLocalDEM(path), first)
  testthat::expect_identical(readRDS(manifest), before)
  testthat::expect_identical(
    e$fingerprintLocalDEM(path, reverify = TRUE),
    first
  )
  writeBin(charToRaw("replacement-data"), path)
  testthat::expect_error(e$fingerprintLocalDEM(path), "content changed")
  testthat::expect_identical(readRDS(manifest)$checksum, first$checksum)
  saveRDS(list(schema = 0), manifest)
  testthat::expect_error(e$fingerprintLocalDEM(path), "Invalid.*manifest")
  dir.create(paste0(manifest, ".lock"))
  testthat::expect_error(e$fingerprintLocalDEM(path), "locked")
  unlink(paste0(manifest, ".lock"), recursive = TRUE)
  testthat::expect_error(
    e$fingerprintLocalDEM(file.path(folder, "absent")),
    "existing regular file"
  )
})

testthat::test_that("fingerprinted processing reuses cache and invalidates spatial settings", {
  testthat::skip_if_not_installed("terra")
  testthat::skip_if_not_installed("reproducible")
  root <- Sys.getenv("PA_SCRATCH_DIR")
  testthat::skip_if(!nzchar(root), "Set PA_SCRATCH_DIR for filesystem tests")
  folder <- tempfile("dem-processing-test-", tmpdir = root)
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  e <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), e)
  source <- file.path(folder, "dem.tif")
  r <- terra::rast(
    nrows = 4,
    ncols = 4,
    xmin = 0,
    xmax = 4,
    ymin = 0,
    ymax = 4,
    crs = "EPSG:3005",
    vals = 1:16
  )
  terra::writeRaster(r, source)
  fingerprint <- e$fingerprintLocalDEM(source)
  cache <- file.path(folder, "cache")
  run <- function(
    crop = terra::as.polygons(terra::ext(r), crs = terra::crs(r)),
    version = e$localDEMProcessingVersion()
  ) {
    reproducible::Cache(
      e$processFingerprintedDEM,
      sourcePathRaw = charToRaw(normalizePath(source, winslash = "/")),
      sourceFingerprint = fingerprint,
      processingVersion = version,
      cropTo = crop,
      writeTo = file.path(folder, "processed.tif"),
      overwrite = TRUE,
      cachePath = cache,
      verbose = 0
    )
  }
  first <- run()
  ids <- unique(reproducible::showCache(cache)$cacheId)
  second <- run()
  testthat::expect_identical(
    unique(reproducible::showCache(cache)$cacheId),
    ids
  )
  testthat::expect_equal(terra::values(second), terra::values(r))
  cropped <- run(terra::as.polygons(terra::ext(0, 2, 0, 2), crs = terra::crs(r)))
  testthat::expect_equal(terra::ncell(cropped), 4)
  testthat::expect_length(
    unique(reproducible::showCache(cache)$cacheId),
    length(ids) + 1L
  )
  run(version = list(schema = 999L))
  testthat::expect_length(
    unique(reproducible::showCache(cache)$cacheId),
    length(ids) + 2L
  )
})
