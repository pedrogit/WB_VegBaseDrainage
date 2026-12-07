#' Resolve the DEM source and verification policy
#'
#' @param mode Single non-missing string: `"refresh"`, `"reuse"` (default),
#'   `"localOnly"`, `"localVerify"`, or `"localTrusted"`.
#' @return List with logical `localOnly`, `registered`, and `reverify` flags,
#'   and numeric `purge` (7 for refresh, otherwise 0).
#' @details Stops for invalid modes; does not access files or the network.
resolveMRDEMMode <- function(mode = "reuse") {
  # Reject unknown modes before building the preparation policy.
  modes <- c("refresh", "reuse", "localOnly", "localVerify", "localTrusted")
  if (
    !is.character(mode) || length(mode) != 1L || is.na(mode) || !mode %in% modes
  ) {
    stop("MRDEMMode must be one of: ", paste(modes, collapse = ", "), ".")
  }
  # Translate the selected mode into source, verification, and purge settings.
  list(
    localOnly = mode %in% c("localOnly", "localVerify", "localTrusted"),
    registered = mode %in% c("localVerify", "localTrusted"),
    reverify = identical(mode, "localVerify"),
    purge = if (identical(mode, "refresh")) 7 else 0
  )
}

#' Read local DEM metadata used for checksum reuse
#'
#' @param path Character path to one existing regular DEM file.
#' @return List with normalized `path`, `size` in bytes, and numeric `mtime`
#'   and `ctime` timestamps in seconds since the Unix epoch.
#' @details Reads filesystem metadata; stops for a missing file or directory.
#'   Matching metadata does not prove that contents are unchanged.
localDEMFileState <- function(path) {
  # Require a file before recording the metadata used for checksum reuse.
  info <- file.info(path)
  if (nrow(info) != 1L || is.na(info$size) || info$isdir) {
    stop("Local DEM must be an existing regular file: ", path)
  }
  list(
    path = normalizePath(path, winslash = "/", mustWork = TRUE),
    size = info$size,
    mtime = as.numeric(info$mtime),
    ctime = as.numeric(info$ctime)
  )
}

#' Register or verify a local DEM SHA-256 checksum
#'
#' @param path Character path to one existing regular DEM file.
#' @param reverify Logical flag, default FALSE; TRUE forces a full file read
#'   even when metadata matches the existing registration.
#' @return List with `algorithm` (`"sha256"`) and hexadecimal `checksum`.
#' @details Reads/writes `<path>.sha256.rds` under an exclusive directory lock.
#'   Full verification reads the entire file and emits a message. Stops on an
#'   existing lock, invalid registration, checksum mismatch, detected concurrent
#'   change, or publication failure. A mismatch does not replace the record.
#'   Publication stages a new record and temporarily backs up the old one,
#'   attempting restoration on failure. The staged file and lock are cleaned
#'   on exit; a backup can remain after a publication failure. Metadata reuse
#'   requires an unchanged source through all hard links
#'   and a protected registration. Metadata-preserving changes can go undetected
#'   unless reverified. Do not replace the source during use.
fingerprintLocalDEM <- function(path, reverify = FALSE) {
  # Lock the registration so two processes cannot update it together.
  manifest <- paste0(path, ".sha256.rds")
  lock <- paste0(manifest, ".lock")
  if (!dir.create(lock, showWarnings = FALSE)) {
    stop("DEM fingerprint registration is locked: ", lock)
  }
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  state <- localDEMFileState(path)
  existing <- NULL
  # Read and validate any registration before trusting its contents.
  if (file.exists(manifest)) {
    existing <- tryCatch(readRDS(manifest), error = function(e) {
      stop(
        "Unreadable DEM fingerprint manifest; preserve it and investigate: ",
        manifest
      )
    })
    valid <- is.list(existing) &&
      identical(existing$schema, 1L) &&
      identical(existing$algorithm, "sha256") &&
      is.character(existing$checksum) &&
      length(existing$checksum) == 1L &&
      !is.na(existing$checksum) &&
      grepl("^[0-9a-f]{64}$", existing$checksum) &&
      is.list(existing$state)
    if (!valid) stop("Invalid DEM fingerprint manifest: ", manifest)
  }
  # Skip the full read only when metadata matches and verification is optional.
  if (!is.null(existing) && identical(existing$state, state) && !reverify) {
    return(list(algorithm = "sha256", checksum = existing$checksum))
  }
  # Read the full source and reject changes without replacing the old record.
  message("Verifying full local DEM SHA-256 checksum: ", path)
  checksum <- digest::digest(file = path, algo = "sha256", serialize = FALSE)
  if (!identical(state, localDEMFileState(path))) {
    stop("Local DEM changed during fingerprint verification.")
  }
  if (!is.null(existing) && !identical(existing$checksum, checksum)) {
    stop(
      "Registered immutable DEM content changed. Preserve the manifest and register the replacement at a new path."
    )
  }
  # Record the verified contents and the metadata observed before the read.
  record <- list(
    schema = 1L,
    algorithm = "sha256",
    checksum = checksum,
    state = state,
    verifiedAt = Sys.time()
  )
  # A separate file and exclusive lock prevent readers from seeing a partial manifest.
  staged <- paste0(manifest, ".new-", Sys.getpid())
  on.exit(unlink(staged), add = TRUE)
  saveRDS(record, staged)
  # Keep the old record available until the new record is in place.
  if (file.exists(manifest)) {
    backup <- paste0(manifest, ".previous")
    if (file.exists(backup) || !file.rename(manifest, backup)) {
      stop("Cannot preserve previous DEM manifest: ", manifest)
    }
    if (!file.rename(staged, manifest)) {
      file.rename(backup, manifest)
      stop("Cannot publish DEM manifest: ", manifest)
    }
    unlink(backup)
  } else if (!file.rename(staged, manifest)) {
    stop("Cannot publish DEM manifest: ", manifest)
  }
  list(algorithm = "sha256", checksum = checksum)
}

#' Describe software dependencies for cached DEM preparation
#'
#' @return List with schema, terra/reproducible versions, GDAL information,
#'   and a SHA-256 checksum of the postProcessTo function body.
#' @details Queries installed dependencies; missing dependencies cause an error.
localDEMProcessingVersion <- function() {
  # Include software and processing code changes in the preparation cache key.
  list(
    schema = 1L,
    terra = as.character(utils::packageVersion("terra")),
    reproducible = as.character(utils::packageVersion("reproducible")),
    gdal = terra::gdal(),
    processor = digest::digest(
      body(reproducible::postProcessTo),
      algo = "sha256"
    )
  )
}

#' Prepare a DEM with explicit cache dependencies
#'
#' @param sourcePathRaw Raw vector encoding one DEM path with `charToRaw()`.
#' @param sourceFingerprint Checksum list from `fingerprintLocalDEM()`, used
#'   as a cache dependency rather than inspected by this function.
#' @param processingVersion List from `localDEMProcessingVersion()`, used as
#'   a cache dependency rather than inspected by this function.
#' @param ... Spatial targets and other arguments for
#'   `reproducible::postProcessTo()`, including optional output settings.
#' @return Result of `reproducible::postProcessTo()`, normally a SpatRaster.
#' @details Opens the local raster and may write processed files. Raw path bytes
#'   avoid automatic source hashing by Cache. Callers must provide valid cache
#'   dependencies and keep the source unchanged. This wrapper neither verifies
#'   the checksum nor caches the result itself.
processFingerprintedDEM <- function(
  sourcePathRaw,
  sourceFingerprint,
  processingVersion,
  ...
) {
  # Raw path bytes avoid automatic file hashing by Cache; checksum is explicit.
  reproducible::postProcessTo(from = terra::rast(rawToChar(sourcePathRaw)), ...)
}

computeDrainageMap <- function(
  WB_VegBasedDrainageModel,
  HJForestClassesMap,
  TWIMap,
  DownslopeDistMap,
  AspectMap,
  WB_VBD_ClayMap,
  WB_VBD_SandMap,
  WB_VBD_SiltMap,
  WB_VBD_BDMap,
  EcoProvincesMap,
  predictionWorkers = 1L
) {
  predictionWorkers <- validatePredictionWorkers(predictionWorkers)
  if (is.null(WB_VegBasedDrainageModel)) {
    stop("Drainage prediction requires a fitted WB_VegBasedDrainageModel.")
  }
  newForestClassesMap <- canonicalDrainageForest(HJForestClassesMap)
  maps <- list(
    standtype = newForestClassesMap,
    twi = TWIMap,
    downslope_dist = DownslopeDistMap,
    aspect = AspectMap,
    clay = WB_VBD_ClayMap,
    sand = WB_VBD_SandMap,
    silt = WB_VBD_SiltMap,
    bd = WB_VBD_BDMap,
    ecoprov = EcoProvincesMap
  )
  for (nm in names(maps)) {
    validateDrainageRaster(maps[[nm]], nm)
    if (
      !terra::compareGeom(newForestClassesMap, maps[[nm]], stopOnError = FALSE)
    ) {
      stop("Drainage predictor geometry does not match forest map: ", nm)
    }
  }
  predictors <- do.call(c, unname(maps))
  # Model columns must not depend on the names carried by incoming rasters.
  names(predictors) <- names(maps)
  workers <- 1L
  if (predictionWorkers > 1L) {
    workers <- parallel::makeCluster(predictionWorkers)
    on.exit(parallel::stopCluster(workers), add = TRUE)
    # Workers must use the same project library as the main process.
    parallel::clusterCall(
      workers,
      function(paths) .libPaths(paths),
      .libPaths()
    )
  }
  WB_VegBasedDrainageMap <- terra::predict(
    predictors,
    WB_VegBasedDrainageModel,
    na.rm = TRUE,
    cores = workers,
    cpkgs = c("caret", "randomForest")
  )

  # Convert to factor and add proper labels
  WB_VegBasedDrainageMap <- terra::as.factor(WB_VegBasedDrainageMap)
  levels(WB_VegBasedDrainageMap) <- data.frame(
    value = c(1, 2),
    class = c("poorly.drained", "well.drained")
  )

  # Assign it a name
  names(WB_VegBasedDrainageMap) <- "drainage"
  return(WB_VegBasedDrainageMap)
}

validatePredictionWorkers <- function(x) {
  if (
    !is.numeric(x) ||
      length(x) != 1L ||
      !is.finite(x) ||
      x < 1 ||
      x != floor(x) ||
      x > .Machine$integer.max
  ) {
    stop("predictionWorkers must be a single finite positive integer.")
  }
  as.integer(x)
}

validateDrainageRaster <- function(x, name) {
  if (!inherits(x, "SpatRaster") || terra::nlyr(x) != 1L) {
    stop("Drainage requires one SpatRaster layer for ", name, ".")
  }
  invisible(x)
}

canonicalDrainageForest <- function(x) {
  validateDrainageRaster(x, "WB_HartJohnstoneForestClassesMap")
  # Arithmetic makes a local numeric raster, without modifying caller categories.
  out <- x * 1
  codes <- terra::values(out, mat = FALSE)
  if (any(!is.na(codes) & !(codes %in% 1:7))) {
    stop("Forest map must contain only class codes 1 through 7 or NA.")
  }
  # Drainage-qualified spruce would feed the answer back into the predictors.
  out[out == 7L] <- 6L
  out <- terra::as.factor(out)
  levels(out) <- data.frame(
    value = 1:6,
    class = c("deci", "mixed", "conimix", "jackpine", "larch", "spruce")
  )
  names(out) <- "standtype"
  out
}

resolveDrainageInterval <- function(
  interval = NA_real_,
  coreInterval = NULL,
  classifierInterval = NULL
) {
  valid <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0
  unspecified <- function(x) {
    length(x) == 1L &&
      (is.numeric(x) || is.logical(x)) &&
      is.na(x) &&
      !is.nan(x)
  }
  if (!is.null(coreInterval) && !valid(coreInterval)) {
    stop("Biomass_core successionTimestep must be finite and positive.")
  }
  if (!is.null(classifierInterval)) {
    if (unspecified(classifierInterval)) {
      classifierInterval <- if (is.null(coreInterval)) 10 else coreInterval
    }
    if (!valid(classifierInterval)) {
      stop("Classifier interval must be finite and positive.")
    }
    if (
      !is.null(coreInterval) &&
        !isTRUE(all.equal(classifierInterval, coreInterval))
    ) {
      stop("Classifier interval must match Biomass_core successionTimestep.")
    }
  }
  # Follow the coupled modules unless an explicit matching interval was supplied.
  target <- if (!is.null(coreInterval)) coreInterval else classifierInterval
  if (unspecified(interval)) {
    interval <- if (is.null(target)) 10 else target
  }
  if (!valid(interval)) {
    stop("Drainage interval must be a single finite positive number (or NA).")
  }
  if (
    !is.null(target) &&
      !isTRUE(all.equal(as.numeric(interval), as.numeric(target)))
  ) {
    stop("WB_VegBasedDrainageTimeStep must match the core/classifier interval.")
  }
  interval
}

drainagePredictorMaps <- function() {
  c(
    twi = "TWIMap",
    downslope_dist = "DownslopeDistMap",
    aspect = "AspectMap",
    clay = "WB_VBD_ClayMap",
    sand = "WB_VBD_SandMap",
    silt = "WB_VBD_SiltMap",
    bd = "WB_VBD_BDMap",
    ecoprov = "EcoProvincesMap"
  )
}

##############################################################################
# Function to read and clean the plot data used to fit the WB_VegBasedDrainageModel
##############################################################################
getAndcleanPlotData <- function(plotFile, crs) {
  plotDF <- read.csv(plotFile)

  # Purge standtype of drainage info
  if ("standtype" %in% names(plotDF)) {
    plotDF$standtype <- sub("Poorly-drained ", "", plotDF$standtype)
    plotDF$standtype <- sub("Well-drained ", "", plotDF$standtype)
  }

  # Convert character columns to factor and fix values (factor names)
  plotDF[] <- lapply(plotDF, function(col) {
    newCol <- col
    if (is.character(newCol)) {
      newCol <- factor(newCol)
      levels(newCol) <- make.names(levels(newCol))
    }
    newCol
  })

  # Reassign factors to match WB_HartJohnstone classification used in the
  # WB_WB_HartJohnstoneClasse module
  labels <- c(
    "deci",
    "mixed",
    "conimix",
    "jackpine",
    "larch",
    "spruce",
    "nonforested"
  )
  # levels = c(1L, 2L, 3L, 4L, 5L, 6L, 7L)
  new_codes <- c(3L, 1L, 2L, 4L, 5L, 7L, 6L)[as.integer(plotDF$standtype)]

  # Assign new codes and levels
  # plotDF$standtype <- factor(new_codes, levels = 1:7, labels = terra::levels(plotDF$standtype))
  plotDF$standtype <- factor(new_codes, levels = 1:7, labels = labels)

  # Convert the dataframe to a SpatVector object
  plotPoints <- vect(
    plotDF,
    geom = c("Longitude", "Latitude"),
    crs = "EPSG:4326"
  ) # WGS84
  plotPoints <- project(plotPoints, crs)

  return(plotPoints)
}

##############################################################################
# Define a wrapper function around whitebox functions to make their arguments
# and result cacheable
##############################################################################
cacheableWhiteboxFct <- function(fun_name, ...) {
  dots <- list(...)
  dots["cacheable_input"] <- NULL
  # output <- dots$output
  # dots["output"] <- NULL
  # do.call(fun_name, output = output, dots)
  do.call(fun_name, dots)
  return(rast(dots$output))
}

##############################################################################
# Generate a TWI map from a MRDEM map
##############################################################################
generateTWIMap <- function(
  dem,
  dem_path,
  dem_filled_path,
  slope_path,
  flow_acc_path,
  final_twi_path,
  cachePath,
  userTags = NULL
) {
  message("Computing TWIMap (1/4) from MRDEMMap: Filling depressions...")
  dep <- Cache(
    cacheableWhiteboxFct,
    cacheable_input = dem,
    fun_name = "wbt_fill_depressions",
    dem = dem_path,
    output = dem_filled_path,
    cachePath = cachePath,
    userTags = c(userTags, "plotAndPixelGroupAreaDem_filled.tif")
  )

  message(
    "------------------------------------------------------------------------------"
  )
  message("Computing TWIMap (2/4) from MRDEMMap: Computing slopes...")
  slope <- Cache(
    cacheableWhiteboxFct,
    cacheable_input = dep,
    fun_name = "wbt_slope",
    dem = dem_filled_path,
    output = slope_path,
    zfactor = 1,
    cachePath = cachePath,
    userTags = c(userTags, "plotAndPixelGroupAreaDem_slope.tif")
  )

  message(
    "------------------------------------------------------------------------------"
  )
  message("Computing TWIMap (3/4) from MRDEMMap: Flow accumulation...")
  flow <- Cache(
    cacheableWhiteboxFct,
    cacheable_input = dep,
    fun_name = "wbt_d8_flow_accumulation",
    input = dem_filled_path,
    output = flow_acc_path,
    out_type = "specific contributing area",
    cachePath = cachePath,
    userTags = c(userTags, "plotAndPixelGroupAreaDem_flowAccum.tif")
  )

  message(
    "------------------------------------------------------------------------------"
  )
  message("Computing TWIMap (4/4) from MRDEMMap: Final step...")
  # The final result is not cached. It is the responsability of the caller to cache the result.
  TWIMap <- cacheableWhiteboxFct(
    cacheable_input = flow + slope,
    fun_name = "wbt_wetness_index",
    sca = flow_acc_path,
    slope = slope_path,
    output = final_twi_path
  )
  names(TWIMap) <- "twi"
  return(TWIMap)
}

##############################################################################
# Generate a Downslope Distance map from a MRDEM map
##############################################################################
generateDownslopeDistMap <- function(
  dem,
  dem_path,
  dem_breach_filled_path,
  bf_flow_acc_path,
  streams_path,
  downslope_dist_path,
  cachePath,
  userTags = NULL
) {
  message(
    "Computing DownslopeDistMap (1/4) from MRDEMMap: Breaching depressions..."
  )
  breach_dep <- Cache(
    cacheableWhiteboxFct,
    cacheable_input = dem,
    fun_name = "wbt_breach_depressions_least_cost",
    dem = dem_path,
    dist = 3,
    output = dem_breach_filled_path,
    cachePath = cachePath,
    userTags = c(userTags, "plotAndPixelGroupAreaDem_breachFilledDep.tif")
  )

  message(
    "------------------------------------------------------------------------------"
  )
  message(
    "Computing DownslopeDistMap (2/4) from MRDEMMap: Flow accumulation from breach filled..."
  )
  flow <- Cache(
    cacheableWhiteboxFct,
    cacheable_input = breach_dep,
    fun_name = "wbt_d8_flow_accumulation",
    input = dem_breach_filled_path,
    output = bf_flow_acc_path,
    out_type = "cells",
    cachePath = cachePath,
    userTags = c(userTags, "plotAndPixelGroupAreaDem_breachFilledFlowAccum.tif")
  )

  message(
    "------------------------------------------------------------------------------"
  )
  message("Computing DownslopeDistMap (3/4) from MRDEMMap: Extract streams...")
  streams <- Cache(
    cacheableWhiteboxFct,
    cacheable_input = flow,
    fun_name = "wbt_extract_streams",
    flow_accum = bf_flow_acc_path,
    output = streams_path,
    threshold = 1000,
    cachePath = cachePath,
    userTags = c(userTags, "plotAndPixelGroupAreaDem_streams.tif")
  )

  message(
    "------------------------------------------------------------------------------"
  )
  message("Computing DownslopeDistMap (4/4) from MRDEMMap: Final step...")
  # The final result is not cached. It is the responsability of the caller to cache the result.
  downslopeDistMap <- cacheableWhiteboxFct(
    cacheable_input = breach_dep + streams,
    fun_name = "wbt_downslope_distance_to_stream",
    dem = dem_breach_filled_path,
    streams = streams_path,
    output = downslope_dist_path
  )
  names(downslopeDistMap) <- "downslope_dist"
  return(downslopeDistMap)
}

##############################################################################
# Define a wrapper around gdalTranslate for this specific dataset so it's
# output becomes cacheable
##############################################################################
cacheableGdalTranslateVRT <- function(mapName, destinationPath) {
  baseURL <- "/vsicurl?max_retry=3&retry_delay=1&list_dir=no&url=https://files.isric.org/soilgrids/latest/data/"
  vrt_rast <- rast(paste0(baseURL, mapName, "/", mapName, "_0-5cm_mean.vrt"))
  cropped_rast <- crop(vrt_rast, ext(-13597717, -10879995, 5233135, 7513741))

  processedFilePath <- file.path(
    destinationPath,
    paste0('SoilGrids_', mapName, "_0-5cm_mean.tif")
  )
  writeRaster(cropped_rast, processedFilePath, overwrite = TRUE)

  return(rast(processedFilePath))
}

##############################################################################
# Download and patch CANSIS soil maps with SoilGrids data
##############################################################################
writeSoilGridsFloatInput <- function(from, filename) {
  # UInt32's maximum-value NoData code can leak into disk-backed reprojection.
  # Re-encode missing cells before any interpolation, not after it.
  terra::writeRaster(
    from,
    filename,
    datatype = "FLT4S",
    NAflag = -9999,
    gdal = c("COMPRESS=LZW", "TILED=YES"),
    overwrite = FALSE
  )
}

cansisValidProvinces <- c(
  "AB",
  "BC",
  "MB",
  "NB",
  "NL",
  "NS",
  "NT",
  "NU",
  "ON",
  "PE",
  "QC",
  "SK",
  "YT"
)

cansisProvincialFileName <- function(mapName, province, depth = "X0_5_cm") {
  province <- toupper(trimws(as.character(province)))
  if (
    length(province) != 1L ||
      is.na(province) ||
      !(province %in% cansisValidProvinces)
  ) {
    stop(
      "Unsupported Canadian province/territory code for CANSIS: ",
      paste(province, collapse = ", ")
    )
  }
  # AAFC's griddedSoilsCanada uses a hyphen for YT and an underscore for all other jurisdictions.
  periodTag <- if (identical(province, "YT")) "1980-2000v1" else "1980_2000v1"
  paste0(mapName, "_", depth, "_100m", periodTag, "_", province, ".tif")
}

getCANSISProvinceCodes <- function(
  area,
  provinces = NULL,
  bufferMeters = 10000,
  cachePath = tempdir()
) {
  if (inherits(area, "SpatRaster")) {
    area <- terra::as.polygons(terra::ext(area), crs = terra::crs(area))
  } else if (!inherits(area, "SpatVector")) {
    stop("area must be a SpatVector or SpatRaster.")
  }

  if (is.null(provinces)) {
    if (
      requireNamespace("rnaturalearth", quietly = TRUE) &&
        requireNamespace("rnaturalearthhires", quietly = TRUE)
    ) {
      provinces <- terra::vect(rnaturalearth::ne_states(
        country = "canada",
        returnclass = "sf"
      ))
    } else {
      ne <- reproducible::prepInputs(
        url = "https://naturalearth.s3.amazonaws.com/10m_cultural/ne_10m_admin_1_states_provinces.zip",
        targetFile = "ne_10m_admin_1_states_provinces.shp",
        destinationPath = cachePath,
        fun = terra::vect
      )
      provinces <- ne[ne$adm0_a3 == "CAN", ]
    }
  } else if (!inherits(provinces, "SpatVector")) {
    provinces <- terra::vect(provinces)
  }

  # Include nearby jurisdictions so edge pixels have soil coverage after resampling.
  searchArea <- if (
    is.numeric(bufferMeters) &&
      length(bufferMeters) == 1L &&
      is.finite(bufferMeters) &&
      bufferMeters > 0
  ) {
    terra::buffer(area, width = bufferMeters)
  } else {
    area
  }
  if (!terra::same.crs(provinces, searchArea)) {
    provinces <- terra::project(provinces, terra::crs(searchArea))
  }

  hits <- apply(terra::relate(provinces, searchArea, "intersects"), 1L, any)
  if (!any(hits)) {
    stop(
      "Study/plot area does not intersect any Canadian province or territory for CANSIS download."
    )
  }

  matched <- provinces[hits, ]
  codes <- if ("postal" %in% names(matched)) {
    as.character(matched$postal)
  } else if ("iso_3166_2" %in% names(matched)) {
    sub("^CA-", "", as.character(matched$iso_3166_2))
  } else {
    stop(
      "Province boundary layer must contain a 'postal' or 'iso_3166_2' column."
    )
  }
  codes <- sort(unique(toupper(trimws(codes))))
  codes <- codes[!is.na(codes) & nzchar(codes)]
  unknown <- setdiff(codes, cansisValidProvinces)
  if (length(unknown)) {
    stop(
      "Unexpected province/territory codes from boundary intersection: ",
      paste(unknown, collapse = ", ")
    )
  }
  if (!length(codes)) {
    stop(
      "Could not resolve any valid Canadian province/territory codes for CANSIS download."
    )
  }
  codes
}

downloadCANSISProvincialFile <- function(
  url,
  destFile,
  overwrite = FALSE,
  maxAttempts = 3L
) {
  dir.create(dirname(destFile), recursive = TRUE, showWarnings = FALSE)
  if (
    !isTRUE(overwrite) &&
      file.exists(destFile) &&
      isTRUE(file.info(destFile)$size > 0)
  ) {
    readable <- tryCatch(
      {
        r <- terra::rast(destFile)
        terra::nlyr(r) >= 1L
      },
      error = function(e) FALSE
    )
    if (isTRUE(readable)) {
      return(destFile)
    }
    unlink(destFile)
  }

  # Keep incomplete downloads separate from files that later runs may reuse.
  tmpFile <- paste0(destFile, ".part-", Sys.getpid())
  on.exit(if (file.exists(tmpFile)) unlink(tmpFile), add = TRUE)
  lastError <- NULL
  for (attempt in seq_len(maxAttempts)) {
    if (file.exists(tmpFile)) {
      unlink(tmpFile)
    }
    # agriculture.canada.ca resets Windows Schannel TLS handshakes when ALPN is advertised.
    handle <- curl::new_handle(
      ssl_enable_alpn = FALSE,
      followlocation = TRUE,
      connecttimeout = 60L,
      timeout = 1800L
    )
    ok <- tryCatch(
      {
        curl::curl_download(
          url = url,
          destfile = tmpFile,
          mode = "wb",
          handle = handle
        )
        r <- terra::rast(tmpFile)
        stopifnot(terra::nlyr(r) >= 1L)
        TRUE
      },
      error = function(e) {
        lastError <<- e
        FALSE
      }
    )
    if (isTRUE(ok)) {
      if (file.exists(destFile)) {
        unlink(destFile)
      }
      if (!file.rename(tmpFile, destFile)) {
        if (!file.copy(tmpFile, destFile, overwrite = TRUE)) {
          stop(
            "Downloaded CANSIS file could not be moved into place: ",
            destFile
          )
        }
        unlink(tmpFile)
      }
      return(destFile)
    }
    if (attempt < maxAttempts) Sys.sleep(2 * attempt)
  }
  stop(
    "Failed to download CANSIS raster ",
    url,
    " after ",
    maxAttempts,
    " attempts: ",
    conditionMessage(lastError)
  )
}

mergeCANSISProvincialRasters <- function(files, vrtFile) {
  if (!length(files) || !all(file.exists(files))) {
    stop("All provincial CANSIS raster files must exist before merging.")
  }
  if (length(files) == 1L) {
    return(terra::rast(files[1L]))
  }

  rasters <- lapply(files, terra::rast)
  ref <- rasters[[1L]]
  aligned <- all(vapply(
    rasters[-1L],
    function(r) {
      terra::same.crs(ref, r) &&
        isTRUE(all.equal(terra::res(ref), terra::res(r), tolerance = 1e-6)) &&
        isTRUE(all.equal(
          terra::origin(ref),
          terra::origin(r),
          tolerance = 1e-6
        ))
    },
    logical(1)
  ))

  if (aligned) {
    # A virtual mosaic keeps aligned provincial tiles on disk instead of copying them.
    dir.create(dirname(vrtFile), recursive = TRUE, showWarnings = FALSE)
    return(terra::vrt(files, filename = vrtFile, overwrite = TRUE))
  }
  # Different tile grids cannot share the lightweight aligned-tile VRT path.
  terra::merge(terra::sprc(rasters))
}

getAndPatchCANSISSoilMap <- function(
  mapName,
  plotAndPixelGroupArea,
  plotAndPixelGroupAreaRast,
  CANSISMapToProcess,
  equivSoilGridsMaps,
  destinationPath,
  cachePath,
  userTags = NULL
) {
  varMapName <- paste0("WB_VBD_", mapName, "Map") # e.g. WB_VBD_clayMap
  message(
    "Downloading/merging/cropping/reprojecting/resampling and masking ",
    varMapName,
    "..."
  )

  baseURL <- "https://agriculture.canada.ca/atlas/data_donnees/griddedSoilsCanada/data_donnees/raster"
  nameEnd <- "_X0_5_cm_100m1980-2000v1"
  ext <- ".tif"

  provinces <- getCANSISProvinceCodes(
    plotAndPixelGroupArea,
    cachePath = cachePath
  )
  message(
    "Resolved CANSIS ",
    mapName,
    " provinces: ",
    paste(provinces, collapse = ", ")
  )

  provFiles <- vapply(
    provinces,
    function(prov) {
      fileName <- cansisProvincialFileName(mapName, prov)
      destFile <- file.path(destinationPath, fileName)
      url <- paste0(baseURL, "/", mapName, "/", fileName)
      message("Downloading CANSIS ", mapName, " (", prov, "): ", fileName)
      downloadCANSISProvincialFile(url = url, destFile = destFile)
    },
    character(1)
  )

  vrtFile <- file.path(
    destinationPath,
    paste0(
      "CANSIS_",
      mapName,
      "_X0_5_cm_100m_",
      paste(provinces, collapse = "_"),
      ".vrt"
    )
  )
  mergedCansis <- mergeCANSISProvincialRasters(provFiles, vrtFile = vrtFile)

  postProcessedPath <- file.path(
    destinationPath,
    paste0("CANSIS_", mapName, nameEnd, "_postProcessed", ext)
  )
  rast <- Cache(
    postProcess,
    mergedCansis,
    cropTo = plotAndPixelGroupArea,
    projectTo = plotAndPixelGroupAreaRast,
    maskTo = plotAndPixelGroupArea,
    writeTo = postProcessedPath,
    method = "bilinear",
    cachePath = cachePath,
    userTags = c(
      userTags,
      paste0("CANSIS_", mapName, nameEnd, "_postProcessed", ext),
      paste(provinces, collapse = "_")
    ),
    overwrite = TRUE
  )

  # Ensure the raster variable has the right name
  names(rast) <- tolower(mapName)

  #-------------------------------------------------------------------------------
  # Download, process and cache SoilGrids soil data to patch CANSIS one
  # https://www.isric.org/explore/soilgrids
  # https://files.isric.org/soilgrids/latest/data/
  SGMapName <- equivSoilGridsMaps[[which(CANSISMapToProcess == mapName)]]
  message(
    "------------------------------------------------------------------------------"
  )
  message("Downloading SoilGrids ", SGMapName, "...")
  sgrast <- Cache(
    cacheableGdalTranslateVRT,
    SGMapName,
    destinationPath = destinationPath,
    cachePath = cachePath,
    userTags = c(userTags, paste0('SoilGrids_0-5cm_mean_', SGMapName, ".tif"))
  )

  sgrast <- Cache(
    writeSoilGridsFloatInput,
    from = sgrast,
    filename = file.path(
      destinationPath,
      paste0("SoilGrids_", SGMapName, "_0-5cm_mean_native_float32.tif")
    ),
    cachePath = cachePath,
    userTags = c(userTags, paste0("SoilGrids_", SGMapName, "_native_float32"))
  )

  message(
    "------------------------------------------------------------------------------"
  )
  message(
    "Cropping/reprojecting/resampling and masking SoilGrids ",
    SGMapName,
    "..."
  )
  patchRast <- Cache(
    postProcess,
    sgrast,
    cropTo = plotAndPixelGroupArea,
    projectTo = plotAndPixelGroupAreaRast,
    maskTo = plotAndPixelGroupArea,
    writeTo = file.path(
      destinationPath,
      paste0("SoilGrids_", SGMapName, "_0-5cm_mean_postProcessed_float32.tif")
    ),
    method = "bilinear",
    datatype = "FLT4S",
    NAflag = -9999,
    cachePath = cachePath,
    userTags = c(
      userTags,
      paste0('SoilGrids_0-5cm_mean_', SGMapName, "_postProcessed.tif")
    ),
    overwrite = FALSE
  )

  message(
    "------------------------------------------------------------------------------"
  )
  message(
    "Patching CANSIS soil ",
    mapName,
    " raster NAs with SoilGrids values..."
  )
  # The final result is not cached. It is the responsability of the caller to cache the result.
  rast <- cover(
    rast,
    patchRast / ifelse(SGMapName == "bdod", 100, 10)
  )

  return(rast)
}

##############################################################################
# Fit the drainage model with plot data points
##############################################################################
extractDrainagePredictors <- function(
  plotPoints,
  covariateMapList,
  pixelDist = 0
) {
  predictorNames <- names(covariateMapList)
  if (
    is.null(predictorNames) ||
      anyNA(predictorNames) ||
      any(!nzchar(predictorNames)) ||
      anyDuplicated(predictorNames)
  ) {
    stop("Covariate maps must have unique, nonempty predictor names.")
  }
  for (predictor in predictorNames) {
    raster <- covariateMapList[[predictor]]
    if (is.null(raster) || terra::nlyr(raster) != 1L) {
      stop("Expected one raster layer for predictor: ", predictor)
    }
    # File-backed layer names are not part of the model's predictor schema.
    names(raster) <- predictor
    extracted <- terra::extract(
      raster,
      plotPoints,
      method = "bilinear",
      search_radius = pixelDist * mean(terra::res(raster)),
      ID = FALSE
    )
    if (
      !predictor %in% names(extracted) || nrow(extracted) != nrow(plotPoints)
    ) {
      stop("Unexpected extraction result for predictor: ", predictor)
    }
    # Keep only the measurement, not optional distance/cell diagnostic columns.
    plotPoints[[predictor]] <- extracted[[predictor]]
  }
  plotPoints
}

fit_WB_VegBasedDrainageModel <- function(
  plotPoints,
  covariateMapList,
  pixelDist = 0
) {
  nbPlotPoints <- nrow(plotPoints)
  message(
    "Fitting a model using the plot points provided in the data folder (n=",
    nbPlotPoints,
    "), soil (clay, silt, "
  )
  message(
    "sand and bulked density), aspect, downslope distance to water, ecoprovince and TWI maps..."
  )
  message(
    "------------------------------------------------------------------------------"
  )
  plotPoints <- extractDrainagePredictors(
    plotPoints,
    covariateMapList,
    pixelDist
  )
  message(
    "------------------------------------------------------------------------------"
  )

  # Keep rows where specified columns are not NA
  modelData <- as.data.frame(plotPoints)
  varToKeep <- names(covariateMapList)
  if ("drainage" %in% names(plotPoints)) {
    varToKeep <- c(varToKeep, "drainage")
  }
  keeps <- complete.cases(modelData[, varToKeep])
  modelData <- modelData[keeps, ]

  if (nrow(modelData) < nbPlotPoints) {
    message(
      "------------------------------------------------------------------------------"
    )
    message(
      "WARNING: Removed ",
      nbPlotPoints - nrow(modelData),
      " plot points where "
    )
    message("covariates could not be extracted. n went from ", nbPlotPoints)
    message(
      " to ",
      nrow(modelData),
      ". To fix this, make sure plot points fall "
    )
    message(
      "into soil and sim$WB_HartJohnstoneForestClassesMap combined extents "
    )
    message(
      "and into pixels having values (not NA) or increase the value of the "
    )
    message("\"searchDistInPixelNb\" parameter...")
    message(
      "Point removed (",
      paste(as.character(modelData[!keeps, "plot"]), collapse = ", "),
      ") were saved to a shapefile in the output folder (plotPointsEliminated.shp)"
    )
    message(
      "------------------------------------------------------------------------------"
    )
    writeVector(
      plotPoints[!keeps, ],
      file.path(getPaths()$output, "plotPointsRemoved.shp"),
      overwrite = TRUE
    )
  }

  # Remove the "X" and the "plot" columns
  modelData <- modelData[, !(names(modelData) %in% c("X", "plot"))]

  # Convert the standtype from factor to numeric so the model recognize the standtype raster values
  #modelData$standtype <- as.integer(modelData$standtype)

  # Split the plot data into training and test data
  set.seed(1990)
  inTraining <- caret::createDataPartition(
    modelData$drainage,
    p = 0.7,
    list = FALSE
  )
  trainSet <- modelData[inTraining, ]
  testSet <- modelData[-inTraining, ]
  message(
    "Plot points (n=",
    nrow(modelData),
    ") were split between training (n=",
    nrow(trainSet),
    ") and test (n=",
    nrow(testSet),
    ")..."
  )

  # Parametrize the training algorithm
  set.seed(1990)
  fitControl <- caret::trainControl(
    method = "repeatedcv",
    repeats = 5,
    sampling = "down",
    summaryFunction = twoClassSummary,
    classProbs = TRUE
  )

  # Fit the model using all the covariate present in the modeldata frame
  message("Fitting the drainage model...")
  drainageModel <- Cache(
    train,
    drainage ~ .,
    data = trainSet,
    method = "rf", # "rf" = random forest or "xgbTree" = boosted regression trees,
    # See topepo.github.io/caret for more model tags that can be used here
    trControl = fitControl,
    tuneLength = 10,
    verbose = FALSE,
    userTags = "drainageModel",
    overwrite = TRUE
  )

  message("Fitting the drainage model. Done...")
  print(drainageModel)

  message(
    "------------------------------------------------------------------------------"
  )
  print(confusionMatrix(predict(drainageModel, testSet), testSet$drainage))

  message(
    "------------------------------------------------------------------------------"
  )
  print(varImp(drainageModel))
  return(drainageModel)
}
