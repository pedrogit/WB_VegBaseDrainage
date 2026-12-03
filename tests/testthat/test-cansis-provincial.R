testthat::test_that("cansisProvincialFileName handles YT hyphen and other province underscores", {
  helpers <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), helpers)

  testthat::expect_identical(
    helpers$cansisProvincialFileName("Clay", "YT"),
    "Clay_X0_5_cm_100m1980-2000v1_YT.tif"
  )
  testthat::expect_identical(
    helpers$cansisProvincialFileName("Silt", "yt"),
    "Silt_X0_5_cm_100m1980-2000v1_YT.tif"
  )
  for (prov in setdiff(helpers$cansisValidProvinces, "YT")) {
    testthat::expect_identical(
      helpers$cansisProvincialFileName("Sand", prov),
      paste0("Sand_X0_5_cm_100m1980_2000v1_", prov, ".tif")
    )
  }
  testthat::expect_error(helpers$cansisProvincialFileName("BD", "XX"), "Unsupported Canadian province")
})

testthat::test_that("getCANSISProvinceCodes resolves intersecting jurisdictions across CRS", {
  testthat::skip_if_not_installed("terra")
  helpers <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), helpers)

  # Synthetic boundaries keep the jurisdiction checks independent of downloads.
  pBC <- terra::as.polygons(terra::ext(-130, -120, 50, 60), crs = "EPSG:4326")
  pAB <- terra::as.polygons(terra::ext(-120, -110, 50, 60), crs = "EPSG:4326")
  pYT <- terra::as.polygons(terra::ext(-135, -124, 60, 66), crs = "EPSG:4326")
  provs <- rbind(pBC, pAB, pYT)
  provs$postal <- c("BC", "AB", "YT")

  area <- terra::as.polygons(terra::ext(-125, -119, 59, 61), crs = "EPSG:4326")
  areaMetric <- terra::project(area, "EPSG:3978")
  testthat::expect_identical(
    helpers$getCANSISProvinceCodes(areaMetric, provinces = provs, bufferMeters = 0),
    c("AB", "BC", "YT")
  )

  # Supports iso_3166_2 fallback when postal is absent
  provsIso <- provs
  provsIso$postal <- NULL
  provsIso$iso_3166_2 <- c("CA-BC", "CA-AB", "CA-YT")
  areaOne <- terra::as.polygons(terra::ext(-115, -112, 52, 54), crs = "EPSG:4326")
  testthat::expect_identical(
    helpers$getCANSISProvinceCodes(areaOne, provinces = provsIso, bufferMeters = 0),
    "AB"
  )

  # Accepts SpatRaster input and errors when outside all provinces
  rOut <- terra::rast(nrows = 4, ncols = 4, xmin = -10, xmax = -5, ymin = 10, ymax = 15, crs = "EPSG:4326")
  testthat::expect_error(
    helpers$getCANSISProvinceCodes(rOut, provinces = provs, bufferMeters = 0),
    "does not intersect"
  )
})

testthat::test_that("mergeCANSISProvincialRasters preserves values across overlapping bboxes", {
  testthat::skip_if_not_installed("terra")
  helpers <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "WB_VegBasedDrainage.R"), helpers)

  work <- tempfile("cansis-merge-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)

  # Overlapping tile bounds must not let one province's NoData hide another's soil values.
  r1 <- terra::rast(nrows = 6, ncols = 6, xmin = 0, xmax = 600, ymin = 0, ymax = 600, crs = "EPSG:3978")
  v1 <- rep(NA_real_, 36)
  v1[c(1:3, 7:9, 13:15)] <- 25.5
  terra::values(r1) <- v1

  r2 <- terra::rast(nrows = 6, ncols = 6, xmin = 200, xmax = 800, ymin = 0, ymax = 600, crs = "EPSG:3978")
  v2 <- rep(NA_real_, 36)
  v2[c(4:6, 10:12, 16:18)] <- 42.25
  terra::values(r2) <- v2

  f1 <- file.path(work, "tile1.tif")
  f2 <- file.path(work, "tile2.tif")
  terra::writeRaster(r1, f1, datatype = "FLT4S", NAflag = NaN, overwrite = TRUE)
  terra::writeRaster(r2, f2, datatype = "FLT4S", NAflag = NaN, overwrite = TRUE)

  vrtPath <- file.path(work, "merged.vrt")
  merged <- helpers$mergeCANSISProvincialRasters(c(f1, f2), vrtFile = vrtPath)
  expected <- terra::merge(terra::rast(f1), terra::rast(f2))

  testthat::expect_true(file.exists(vrtPath))
  testthat::expect_true(terra::compareGeom(merged, expected, stopOnError = FALSE))
  testthat::expect_equal(
    terra::values(merged, mat = FALSE),
    terra::values(expected, mat = FALSE),
    tolerance = 1e-6
  )

  # Single-file passthrough does not create a VRT
  single <- helpers$mergeCANSISProvincialRasters(f1, vrtFile = file.path(work, "unused.vrt"))
  testthat::expect_false(file.exists(file.path(work, "unused.vrt")))
  testthat::expect_equal(
    terra::values(single, mat = FALSE),
    terra::values(terra::rast(f1), mat = FALSE),
    tolerance = 1e-6
  )

  # Existing valid local file is reused without network download
  reused <- helpers$downloadCANSISProvincialFile("https://invalid.example.test/not-called.tif", f1)
  testthat::expect_identical(reused, f1)
})
