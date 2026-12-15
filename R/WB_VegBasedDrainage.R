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

#' Validate the automatically prepared MRDEM buffer setting
#' @param cells Numeric scalar: finite nonnegative whole cells per side.
#'   An absent setting (`NULL`) uses the default of 50; `NA` is invalid.
#' @return Numeric scalar cell count. Stops for invalid settings; no side effects.
resolveMRDEMBufferCells <- function(cells = 50) {
  # Treat a missing parameter entry as unset, but reject malformed values.
  if (is.null(cells)) return(50)
  if (!is.numeric(cells) || is.complex(cells) || !is.null(dim(cells)) ||
      length(cells) != 1L || !is.finite(cells) || cells < 0 || cells != floor(cells)) {
    stop("MRDEMBufferCells must be a single finite nonnegative whole number.")
  }
  as.numeric(cells)
}

#' Expand the MRDEM study rectangle by initialization-grid cells
#' @param grid Initialization SpatRaster. A positive buffer requires a projected
#'   CRS with known linear units and finite positive x and y cell sizes.
#' @param cells Numeric nonnegative whole cells per side, default 50. `NULL`
#'   uses the default; `NA` is invalid. The x and y resolutions are used separately.
#' @return SpatExtent in the grid's coordinate units; at 0, the original extent.
#' @details Stops if the buffered coordinates are not finite. Does not extend,
#'   resample, or write a raster, or change the grid used for prediction.
bufferMRDEMStudyExtent <- function(grid, cells = 50) {
  # Preserve the original extent without imposing CRS restrictions at zero.
  cells <- resolveMRDEMBufferCells(cells)
  studyExtent <- terra::ext(grid)
  if (cells == 0) return(studyExtent)

  # Use projected coordinate units directly; resolution is already in those units.
  gridCRS <- terra::crs(grid)
  units <- terra::linearUnits(grid)
  if (!grepl("\\b(PROJCRS|PROJCS)\\s*\\[", gridCRS, perl = TRUE) ||
      !is.finite(units) || units <= 0) {
    stop("Positive MRDEMBufferCells requires a projected initialization grid with known linear units.")
  }
  cellSize <- terra::res(grid)
  bounds <- as.vector(studyExtent) + rep(cells * cellSize, each = 2L) * c(-1, 1, -1, 1)
  if (any(!is.finite(cellSize) | cellSize <= 0) || any(!is.finite(bounds))) {
    stop("MRDEMBufferCells must produce a finite extent from positive initialization cell sizes.")
  }
  terra::ext(bounds)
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

#' Predict drainage classes and optional diagnostics on the current forest grid
#'
#' @param WB_VegBasedDrainageModel Fitted caret or randomForest classifier with
#'   named, raster-backed predictors.
#' @param HJForestClassesMap Single-layer SpatRaster with forest codes 1--7 or NA.
#' @param TWIMap Single-layer topographic wetness index SpatRaster.
#' @param DownslopeDistMap Single-layer downslope-distance SpatRaster in the
#'   units used for model training.
#' @param AspectMap Single-layer aspect SpatRaster in the training convention.
#' @param WB_VBD_ClayMap Single-layer clay SpatRaster in the training units.
#' @param WB_VBD_SandMap Single-layer sand SpatRaster in the training units.
#' @param WB_VBD_SiltMap Single-layer silt SpatRaster in the training units.
#' @param WB_VBD_BDMap Single-layer bulk-density SpatRaster in the training units.
#' @param EcoProvincesMap Single-layer ecoprovince SpatRaster with training codes.
#' @param predictionWorkers Finite positive integer process count, default 1.
#' @param outputDrainageDiagnostics Logical flag, default FALSE. If TRUE,
#'   also predict the two named class scores and their inverse margin.
#' @return Factor SpatRaster named `drainage`: 1 = poorly.drained,
#'   2 = well.drained, and NA where predictors are missing. With diagnostics
#'   enabled, returns a list with `classMap`, a two-layer `probabilityMap`, and
#'   a single-layer `ambiguityMap`, all on the same grid with the same mask.
#' @details Only predictors used by the model are required; omitted layers default
#'   to NULL. Required grids must match the forest grid. Missing layers, unknown
#'   categories, conflicting declared units and infinite values fail before
#'   prediction. NA and NaN are treated as missing. Forest class 7 is locally
#'   collapsed to 6 without changing the input.
#'   Multiple workers start a temporary cluster using the current library paths
#'   and caret/randomForest; the cluster is stopped on exit. Raster operations
#'   may use temporary files. Random-forest vote ties may consume random numbers;
#'   deterministic tie handling is not enforced. The extra prediction pass
#'   preserves the main process's RNG seed after the class prediction.
computeDrainageMap <- function(
  WB_VegBasedDrainageModel,
  HJForestClassesMap,
  TWIMap = NULL,
  DownslopeDistMap = NULL,
  AspectMap = NULL,
  WB_VBD_ClayMap = NULL,
  WB_VBD_SandMap = NULL,
  WB_VBD_SiltMap = NULL,
  WB_VBD_BDMap = NULL,
  EcoProvincesMap = NULL,
  predictionWorkers = 1L,
  outputDrainageDiagnostics = FALSE
) {
  # Check the model and worker count before preparing predictor layers.
  predictionWorkers <- validatePredictionWorkers(predictionWorkers)
  if (is.null(WB_VegBasedDrainageModel)) {
    stop("Drainage prediction requires a fitted WB_VegBasedDrainageModel.")
  }
  schema <- drainagePredictorSchema(WB_VegBasedDrainageModel)
  validateDrainageRaster(HJForestClassesMap, "WB_HartJohnstoneForestClassesMap")
  # Use the forest map as the grid and mask, not necessarily as a predictor.
  maps <- list(
    standtype = if ("standtype" %in% names(schema)) canonicalDrainageForest(HJForestClassesMap),
    twi = TWIMap,
    downslope_dist = DownslopeDistMap,
    aspect = AspectMap,
    clay = WB_VBD_ClayMap,
    sand = WB_VBD_SandMap,
    silt = WB_VBD_SiltMap,
    bd = WB_VBD_BDMap,
    ecoprov = EcoProvincesMap
  )[names(schema)]
  checkDrainageModelUnits(WB_VegBasedDrainageModel, maps)
  # Require matching grids so each cell describes the same location.
  for (nm in names(maps)) {
    validateDrainageRaster(maps[[nm]], nm)
    if (
      !terra::compareGeom(HJForestClassesMap, maps[[nm]], stopOnError = FALSE)
    ) {
      stop("Drainage predictor geometry does not match forest map: ", nm)
    }
    maps[[nm]] <- validateDrainagePredictor(maps[[nm]], nm, schema[[nm]])
  }
  predictors <- do.call(c, unname(maps))
  # Model columns must not depend on the names carried by incoming rasters.
  names(predictors) <- names(maps)
  # Use the main process unless extra workers were explicitly requested.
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
  # Predict only where every required predictor is available.
  WB_VegBasedDrainageMap <- terra::predict(
    predictors,
    WB_VegBasedDrainageModel,
    na.rm = TRUE,
    cores = workers,
    cpkgs = c("caret", "randomForest")
  )
  if (!"standtype" %in% names(schema)) {
    WB_VegBasedDrainageMap <- terra::mask(WB_VegBasedDrainageMap, HJForestClassesMap)
  }

  # Label the two drainage classes for downstream modules.
  WB_VegBasedDrainageMap <- terra::as.factor(WB_VegBasedDrainageMap)
  levels(WB_VegBasedDrainageMap) <- data.frame(
    value = c(1, 2),
    class = c("poorly.drained", "well.drained")
  )

  # Use the output layer name expected by the coupled simulation.
  names(WB_VegBasedDrainageMap) <- "drainage"
  if (!isTRUE(outputDrainageDiagnostics)) return(WB_VegBasedDrainageMap)

  # Keep the optional pass from altering the random stream used by later events.
  seed <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (!is.null(seed)) {
      assign(".Random.seed", seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)

  # Fix the layer count even for blocks with one or zero complete cells.
  probabilityMap <- terra::predict(
    predictors, WB_VegBasedDrainageModel, fun = predictDrainageClassScores,
    na.rm = TRUE, index = 1:2, cores = workers, cpkgs = c("caret", "randomForest")
  )
  names(probabilityMap) <- c("poorly.drained", "well.drained")
  probabilityMap <- terra::mask(probabilityMap, WB_VegBasedDrainageMap)
  # A smaller gap indicates a closer call, not a higher measured error rate.
  ambiguityMap <- 1 - abs(probabilityMap[[1]] - probabilityMap[[2]])
  names(ambiguityMap) <- "drainageAmbiguity"
  list(classMap = WB_VegBasedDrainageMap, probabilityMap = probabilityMap,
       ambiguityMap = ambiguityMap)
}

#' Return drainage class scores for a block of complete predictor rows
#' @param model Fitted classifier supporting `predict(type = "prob")`.
#' @param data Predictor data frame with no missing rows, as supplied by terra.
#' @return Numeric matrix with columns `poorly.drained` and `well.drained` in
#'   that order. Stops if the model cannot return both class scores.
#' @details Prediction may consume random numbers for models with vote ties.
predictDrainageClassScores <- function(model, data) {
  # Select by label so the reported layers don't depend on factor ordering.
  scores <- stats::predict(model, data, type = "prob")
  classes <- c("poorly.drained", "well.drained")
  if (length(colnames(scores)) != 2L || !all(classes %in% colnames(scores))) {
    stop("Drainage diagnostics require class scores named poorly.drained and well.drained.")
  }
  as.matrix(scores[, classes, drop = FALSE])
}

#' Find the raster columns and category labels required by a fitted drainage model
#' @param model Fitted caret `train` or `randomForest` classification model.
#'   NULL means the module still needs the default training covariates.
#' @return Named list in model input order; NULL entries are numeric, character
#'   vectors are the model's training labels. For caret formulas, these are the
#'   original columns, not the dummy variables in its internal forest.
#' @details Stops for unsupported model metadata or columns without raster sources.
drainagePredictorSchema <- function(model) {
  supported <- c("standtype", names(drainagePredictorMaps()))
  if (is.null(model)) return(setNames(vector("list", length(supported)), supported))
  # Caret formulas encode factors internally; use their original input names.
  if (inherits(model, "train") && identical(model$modelType, "Classification")) {
    if (is.null(model$terms)) {
      labels <- model$finalModel$forest$xlevels
      columns <- if (is.null(model$coefnames)) names(labels) else model$coefnames
    } else {
      columns <- all.vars(stats::delete.response(model$terms))
      labels <- model$xlevels
    }
  } else if (inherits(model, "randomForest") && identical(model$type, "classification")) {
    labels <- model$forest$xlevels
    columns <- names(labels)
  } else {
    stop("Drainage requires a fitted caret or randomForest classification model.")
  }
  if (!length(columns) || anyNA(columns) || any(!nzchar(columns)) || anyDuplicated(columns)) {
    stop("Cannot determine named predictors from the fitted drainage model.")
  }
  unknown <- setdiff(columns, supported)
  if (length(unknown)) stop("No drainage raster source for model predictor(s): ", paste(unknown, collapse = ", "))
  setNames(lapply(columns, function(nm) if (is.character(labels[[nm]])) labels[[nm]]), columns)
}

#' Get declared units from one predictor raster
#' @param x A single-layer SpatRaster or NULL if the layer is unavailable.
#' @return Trimmed unit string or `NA_character_` if none is declared.
#'   Does not infer value units from the grid's coordinate reference system.
drainageRasterUnits <- function(x) {
  # Only raster value metadata can establish a declared unit.
  if (!inherits(x, "SpatRaster") || terra::nlyr(x) != 1L) return(NA_character_)
  unit <- trimws(terra::units(x))
  if (length(unit) != 1L || is.na(unit) || !nzchar(unit)) NA_character_ else unit
}

#' Validate the training record stored on a fitted drainage model
#' @param model Fitted classifier carrying a `drainageProvenance` attribute.
#' @return Version 1 record, invisibly. Stops if the version, predictor schema,
#'   units metadata or response levels disagree with the supported format.
validateDrainageProvenance <- function(model) {
  # Check the record against the fitted object rather than trusting its labels.
  record <- attr(model, "drainageProvenance", exact = TRUE)
  if (!is.list(record) || !identical(record$version, 1L)) {
    stop("Expected a drainage model RDS with version 1 training provenance.")
  }
  schema <- drainagePredictorSchema(model)
  if (!identical(record$predictors, schema)) {
    stop("Drainage provenance predictor schema does not match the fitted model.")
  }
  if (!is.character(record$units) || !identical(names(record$units), names(schema)) ||
      any(!is.na(record$units) & !nzchar(trimws(record$units)))) {
    stop("Invalid drainage provenance predictor units.")
  }
  response <- as.character(if (inherits(model, "train")) model$levels else model$classes)
  if (!identical(record$response, response) ||
      !identical(response, c("poorly.drained", "well.drained"))) {
    stop("Saved drainage model must use response levels poorly.drained, well.drained in that order.")
  }
  invisible(record)
}

#' Reject conflicting units on predictors with comparable metadata
#' @param model Fitted classifier. A plain model without a training record is allowed.
#' @param maps Named list of predictor rasters, keyed by model column name.
#' @return NULL, invisibly. A mismatch fails by predictor name. Missing units on
#'   either side are unchecked; no conversion or unit inference is performed.
checkDrainageModelUnits <- function(model, maps) {
  # Preserve legacy model injection and check only predictors with declared units.
  if (is.null(attr(model, "drainageProvenance", exact = TRUE))) return(invisible(NULL))
  record <- validateDrainageProvenance(model)
  for (nm in intersect(names(record$units), names(maps))) {
    expected <- record$units[[nm]]
    actual <- drainageRasterUnits(maps[[nm]])
    if (!is.na(expected) && !is.na(actual) && trimws(expected) != actual) {
      stop("Drainage predictor '", nm, "' units mismatch: trained with '", expected,
           "', supplied '", actual, "'.")
    }
  }
  invisible(NULL)
}

#' Resolve an optional drainage model file parameter
#' @param path Character scalar path, empty string, or NULL for an unset value.
#' @param name Parameter name for error messages.
#' @return Expanded path or empty string; does not open the file.
drainageModelPath <- function(path, name) {
  # An omitted parameter has the same meaning as the empty default.
  if (is.null(path)) return("")
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    stop(name, " must be a single path or an empty string.")
  }
  path.expand(path)
}

#' Check that a model can be saved without replacing an existing path
#' @param path Nonempty destination path in an existing directory.
#' @return NULL, invisibly; stops for a missing parent directory or occupied path.
checkNewDrainageModelPath <- function(path) {
  # Fail before training for unusable destinations and preserve existing artifacts.
  if (!nzchar(path) || !dir.exists(dirname(path))) {
    stop("Drainage model output requires a path in an existing directory: ", path)
  }
  link <- Sys.readlink(path)
  if (file.exists(path) || (!is.na(link) && nzchar(link))) {
    stop("Drainage model output already exists: ", path)
  }
  invisible(NULL)
}

#' Save a fitted drainage model and its training provenance as one RDS
#' @param model Fitted classifier with a valid `drainageProvenance` attribute.
#' @param path New output path in an existing directory.
#' @return Destination path, invisibly. Stages the RDS beside its destination,
#'   then publishes it under a lock shared by module writers. Never intentionally
#'   replaces an existing artifact. Removes the staging file and lock on exit.
saveDrainageModel <- function(model, path) {
  # Validate the model and serialize it under a lock before publishing.
  validateDrainageProvenance(model)
  path <- drainageModelPath(path, "drainageModelOutputPath")
  checkNewDrainageModelPath(path)
  lock <- paste0(path, ".lock")
  if (!dir.create(lock, showWarnings = FALSE)) stop("Cannot lock drainage model output: ", path)
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  staged <- file.path(lock, "model.rds")
  saveRDS(model, staged)
  checkNewDrainageModelPath(path)
  if (!file.rename(staged, path)) stop("Cannot publish drainage model: ", path)
  invisible(path)
}

#' Load a trusted versioned drainage model artifact
#' @param path Nonempty path to an RDS produced by `saveDrainageModel()`.
#' @return Fitted classifier with its attached record. Reads the file and stops
#'   for missing, unreadable or incompatible artifacts; does not fall back to fitting.
loadDrainageModel <- function(path) {
  # Treat a failed load as an error rather than silently retraining.
  path <- drainageModelPath(path, "drainageModelInputPath")
  if (!file.exists(path) || dir.exists(path)) stop("Drainage model RDS not found: ", path)
  model <- tryCatch(readRDS(path), error = function(e) {
    stop("Cannot read drainage model RDS at ", path, ": ", conditionMessage(e), call. = FALSE)
  })
  validateDrainageProvenance(model)
  model
}

#' Check that a drainage predictor's values match its fitted model column
#' @param x Validated single-layer SpatRaster on the prediction grid.
#' @param name Model column name used in error messages.
#' @param labels Expected character labels, or NULL for a numeric predictor.
#' @return The predictor raster, with unused unrecognized category labels removed
#'   locally. Missing cells remain missing; infinite values and unknown observed
#'   labels are rejected. Does not modify the source raster.
validateDrainagePredictor <- function(x, name, labels) {
  if (is.null(labels)) {
    # A range checks for infinities without loading all cells into an R vector.
    if (terra::is.factor(x)) stop("Drainage predictor '", name, "' must be numeric, not categorical.")
    if (any(is.infinite(as.matrix(terra::global(x, "range", na.rm = TRUE))))) {
      stop("Drainage predictor '", name, "' contains infinite values.")
    }
  } else {
    if (!terra::is.factor(x)) stop("Drainage predictor '", name, "' requires categorical labels.")
    # Check observed IDs so unused legend entries do not invalidate a map.
    legend <- terra::levels(x)[[1]]
    accepted <- legend[[2]] %in% labels
    observed <- terra::freq(x * 1, digits = 12)$value
    bad <- setdiff(observed, legend[[1]][accepted])
    if (length(bad)) {
      badLabels <- legend[[2]][match(bad, legend[[1]])]
      stop("Drainage predictor '", name, "' has unknown categories: ",
           paste(ifelse(is.na(badLabels), bad, badLabels), collapse = ", "))
    }
    if (any(!accepted) && any(accepted)) levels(x) <- legend[accepted, , drop = FALSE]
  }
  x
}

#' Validate a prediction worker count
#'
#' @param x Numeric scalar integer from 1 through `.Machine$integer.max`;
#'   missing and non-finite values are invalid.
#' @return Integer worker count. Stops if validation fails.
validatePredictionWorkers <- function(x) {
  # Accept only counts that can safely be converted to an R integer.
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

#' Require a single-layer drainage predictor raster
#'
#' @param x Object expected to be a single-layer SpatRaster.
#' @param name Character label used in the validation error.
#' @return `x`, invisibly; stops for other classes or layer counts.
#' @details Does not check geometry, cell values, or missingness.
validateDrainageRaster <- function(x, name) {
  # Reject objects that cannot provide exactly one predictor layer.
  if (!inherits(x, "SpatRaster") || terra::nlyr(x) != 1L) {
    stop("Drainage requires one SpatRaster layer for ", name, ".")
  }
  invisible(x)
}

#' Stage supplied elevations for WhiteboxTools without changing their grid
#' @param dem Single-layer elevation SpatRaster with finite values or NA.
#'   The caller must supply suitable horizontal and elevation units and coverage.
#' @param cachePath Module cache directory. Creates a subdirectory for each
#'   distinct staged GeoTIFF, addressed by its SHA-256 checksum.
#' @param missingTerrain Character vector of terrain inputs to generate.
#' @return List with the stable GeoTIFF `path` and its `checksum`. Writes a
#'   temporary double-precision copy to compute the checksum, then retains one
#'   copy per distinct file in the cache. Does not modify, acquire or reproject DEMs.
stageSuppliedDrainageDEM <- function(dem, cachePath, missingTerrain) {
  tryCatch({
    # Check the layer and elevations without pulling all cells into an R vector.
    validateDrainageRaster(dem, "MRDEMMap")
    if (terra::hasValues(dem)) {
      bounds <- terra::global(dem, "range", na.rm = TRUE)
    } else {
      bounds <- NA_real_
    }
    if (!all(is.finite(as.matrix(bounds)))) {
      stop("Supply finite elevation values (NA is allowed for missing cells).")
    }
    # Hash the complete working GeoTIFF, including elevations and grid metadata.
    root <- file.path(cachePath, "suppliedMRDEM")
    dir.create(root, recursive = TRUE, showWarnings = FALSE)
    candidate <- tempfile("staging-", tmpdir = root, fileext = ".tif")
    on.exit(unlink(c(candidate, paste0(candidate, ".aux.xml"))), add = TRUE)
    terra::writeRaster(dem, candidate, datatype = "FLT8S")
    checksum <- digest::digest(file = candidate, algo = "sha256")
    folder <- file.path(root, checksum)
    dir.create(folder, showWarnings = FALSE)
    path <- file.path(folder, "dem.tif")

    # Publish a finished file or reuse the already staged copy without rewriting it.
    if (!file.exists(path) && !file.rename(candidate, path) && !file.exists(path)) {
      stop("Could not stage the DEM at ", path, ".")
    }
    if (!identical(digest::digest(file = path, algo = "sha256"), checksum)) {
      stop("The cached DEM checksum does not match at ", path, ".")
    }
    list(path = path, checksum = checksum)
  }, error = function(e) {
    stop("Cannot use supplied MRDEMMap to generate ", paste(missingTerrain, collapse = ", "),
         ": ", conditionMessage(e), call. = FALSE)
  })
}

#' Remove drainage information from forest classes
#'
#' @param x Single-layer SpatRaster with only forest codes 1--7 or NA.
#' @return Factor SpatRaster named `standtype`, with class 7 collapsed to 6
#'   and levels deci, mixed, conimix, jackpine, larch, and spruce for codes 1--6.
#'   Missing cells remain NA; the input raster is not changed.
#' @details Reads all values for validation and stops on unsupported codes.
#'   Raster arithmetic may use temporary files.
canonicalDrainageForest <- function(x) {
  # Check the layer and class codes before removing drainage information.
  validateDrainageRaster(x, "WB_HartJohnstoneForestClassesMap")
  # Arithmetic makes a local numeric raster, without modifying caller categories.
  out <- x * 1
  codes <- terra::values(out, mat = FALSE)
  if (any(!is.na(codes) & !(codes %in% 1:7))) {
    stop("Forest map must contain only class codes 1 through 7 or NA.")
  }
  # Drainage-qualified spruce would feed the answer back into the predictors.
  out[out == 7L] <- 6L
  # Restore the drainage-independent category labels used by the model.
  out <- terra::as.factor(out)
  levels(out) <- data.frame(
    value = 1:6,
    class = c("deci", "mixed", "conimix", "jackpine", "larch", "spruce")
  )
  names(out) <- "standtype"
  out
}

#' Resolve a drainage interval consistent with coupled modules
#'
#' @param interval Positive finite numeric scalar in simulation time units,
#'   or scalar numeric/logical NA (default `NA_real_`) to inherit an interval.
#' @param coreInterval Positive finite numeric scalar in simulation time units,
#'   or NULL (default) when unavailable.
#' @param classifierInterval Positive finite numeric scalar, scalar NA to
#'   inherit the core interval or 10, or NULL (default) when unavailable.
#' @return Positive numeric interval; an unspecified interval defaults to 10
#'   simulation time units if neither coupled module supplies an interval.
#' @details Stops for invalid values or inconsistent explicit intervals, using
#'   `all.equal()` tolerance for comparisons. NaN is not treated as unspecified.
resolveDrainageInterval <- function(
  interval = NA_real_,
  coreInterval = NULL,
  classifierInterval = NULL
) {
  #' Test for a positive finite interval
  #' @param x Candidate interval.
  #' @return Logical scalar indicating a positive finite numeric scalar.
  # Accept only a usable scalar time interval.
  valid <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0
  #' Test for an explicitly unspecified interval
  #' @param x Candidate interval.
  #' @return Logical scalar; TRUE only for scalar numeric/logical NA, not NaN.
  unspecified <- function(x) {
    # Allow NA as the inheritance marker, but not NaN or other values.
    length(x) == 1L &&
      (is.numeric(x) || is.logical(x)) &&
      is.na(x) &&
      !is.nan(x)
  }
  # Resolve the classifier interval and check agreement with the core.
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
  # Reject an invalid drainage interval or a mismatch with the coupled modules.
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

#' Map static predictor names to simulation raster names
#'
#' @return Named character vector mapping eight static model columns to their
#'   simulation object names; excludes the dynamic standtype predictor.
drainagePredictorMaps <- function() {
  # Keep model column names separate from their simulation object names.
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
#' Match source plot stand types to model labels
#'
#' @param standtype Character vector or factor of source stand types.
#' @return Factor in forest-class order. Missing values remain missing;
#'   unrecognized labels raise an error.
recodeDrainagePlotStandtype <- function(standtype) {
  # Strip drainage prefixes so the predictor cannot reveal the response.
  source <- sub("^(Poorly-drained|Well-drained) ", "", as.character(standtype))

  # Look up labels directly, independent of which factor levels are present.
  modelLabels <- c(
    deciduous = "deci",
    "deciduous-conifer mix" = "mixed",
    "conifer mix" = "conimix",
    "jack pine" = "jackpine",
    larch = "larch",
    spruce = "spruce",
    "non-forest" = "nonforested"
  )
  unknown <- unique(source[!is.na(source) & !source %in% names(modelLabels)])
  if (length(unknown)) {
    stop("Unrecognized plot standtype label(s): ", paste(shQuote(unknown), collapse = ", "),
         call. = FALSE)
  }
  factor(unname(modelLabels[source]), levels = unname(modelLabels))
}

#' Read and standardize drainage training plots
#'
#' @param plotFile CSV path with `Longitude`, `Latitude`, `standtype`, and any
#'   drainage response and plot attributes. Coordinates are WGS84 degrees.
#' @param crs Target coordinate reference system accepted by `terra::project()`.
#' @return Point SpatVector projected to `crs`, with character attributes made
#'   factors, syntactically valid factor levels, and recoded stand types.
#' @details Strips drainage prefixes from stand types before matching by label.
#'   Missing stand types remain missing; unrecognized labels raise an error.
getAndcleanPlotData <- function(plotFile, crs) {
  # Read the source attributes before standardizing training categories.
  plotDF <- read.csv(plotFile)

  # Recode the source labels before converting the other text attributes.
  if (!"standtype" %in% names(plotDF)) {
    stop("Drainage training CSV must include a standtype column.", call. = FALSE)
  }
  plotDF$standtype <- recodeDrainagePlotStandtype(plotDF$standtype)

  # Make text attributes categorical with names accepted by model formulas.
  plotDF[] <- lapply(plotDF, function(col) {
    newCol <- col
    if (is.character(newCol)) {
      newCol <- factor(newCol)
      levels(newCol) <- make.names(levels(newCol))
    }
    newCol
  })

  # Locate plots from WGS84 coordinates, then project to the requested CRS.
  plotPoints <- terra::vect(
    plotDF,
    geom = c("Longitude", "Latitude"),
    crs = "EPSG:4326"
  ) # WGS84
  plotPoints <- terra::project(plotPoints, crs)

  return(plotPoints)
}

##############################################################################
# Define a wrapper function around whitebox functions to make their arguments
# and result cacheable
##############################################################################
#' Run a Whitebox operation and open its output raster
#'
#' @param fun_name Function or name accepted by `do.call()`, normally a
#'   WhiteboxTools wrapper available on the search path.
#' @param ... Named tool arguments including `output` (a raster path).
#'   Optional `cacheable_input` is removed before invoking the tool and serves
#'   only as a dependency for an enclosing Cache call.
#' @return Single-layer SpatRaster opened from the newly generated `output`.
#' @details Stages output beside its destination and publishes it only after
#'   validating it. A failed operation does not accept or replace an old output.
#'   Uses WhiteboxTools; this wrapper does not cache by itself.
cacheableWhiteboxFct <- function(fun_name, ...) {
  # Require the tool to produce a fresh file, even when the destination exists.
  dots <- list(...)
  dots["cacheable_input"] <- NULL
  output <- dots$output
  if (!is.character(output) || length(output) != 1L || is.na(output) || !nzchar(output)) {
    stop("Whitebox requires a single output raster path.")
  }
  stage <- tempfile("whitebox-", tmpdir = dirname(output))
  if (!dir.create(stage)) stop("Cannot stage Whitebox output: ", output)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  dots$output <- file.path(stage, basename(output))
  tool <- if (is.character(fun_name)) fun_name else "Whitebox operation"
  status <- do.call(fun_name, dots)
  if (any(grepl("[did not run]", as.character(status), fixed = TRUE)) ||
      identical(status, FALSE) || (is.numeric(status) && length(status) == 1L &&
                                    (is.na(status) || status != 0))) {
    stop(tool, " failed for ", output, ": ", paste(status, collapse = " "))
  }
  reference <- unlist(dots[c("dem", "input", "sca", "slope", "flow_accum", "streams")], use.names = FALSE)
  whiteboxRasterFile(dots$output, tool, reference = reference[1L], label = output)

  # Preserve an existing destination until the staged result has been checked.
  backup <- tempfile("previous-", tmpdir = stage, fileext = ".tif")
  hadOutput <- file.exists(output)
  if (hadOutput && !file.rename(output, backup)) stop("Cannot back up Whitebox output: ", output)
  if (!file.rename(dots$output, output)) {
    if (hadOutput && !file.rename(backup, output)) {
      on.exit(NULL)
      stop("Cannot publish Whitebox output: ", output, "; previous file preserved at ", backup)
    }
    stop("Cannot publish Whitebox output: ", output)
  }
  terra::rast(output)
}

#' Validate a disk-backed Whitebox raster without scanning its values
#' @param path Single local raster path in the cache or staging directory.
#' @param tool Character operation label for errors.
#' @param reference Optional single input raster path whose grid must match;
#'   `NA` or `NULL` skips the comparison.
#' @param label Character output name shown in errors; defaults to `path`.
#' @return The verified source path. Stops on missing, empty, unreadable,
#'   multilayer or grid-incompatible output. Does not write files.
whiteboxRasterFile <- function(path, tool, reference = NULL, label = path) {
  # Check the on-disk source so a cached raster handle alone is not sufficient.
  fail <- function(reason) stop(tool, ": ", reason, " raster output ", label, call. = FALSE)
  if (length(path) != 1L || is.na(path) || !file.exists(path)) fail("missing")
  size <- file.size(path)
  if (is.na(size) || size <= 0) fail("empty")
  r <- tryCatch(suppressWarnings(terra::rast(path)), error = function(e) fail("unreadable"))
  if (terra::nlyr(r) != 1L) fail("expected single-layer")
  if (length(reference) && !is.na(reference) &&
      !terra::compareGeom(r, terra::rast(reference), stopOnError = FALSE)) fail("incompatible grid for")
  path
}

#' Resolve and check the raster file returned by a Whitebox cache call
#' @param raster Single-layer disk-backed SpatRaster returned by Cache.
#' @param tool Character operation label for errors.
#' @param reference Single DEM or upstream raster path defining the grid.
#' @return Verified source path (which may differ from the requested output).
#'   Stops if the cached file is missing, unreadable or on the wrong grid.
#'   Does not write files or restore cache entries.
whiteboxRasterSource <- function(raster, tool, reference) {
  # Downstream tools must read the cached result, not an old destination file.
  whiteboxRasterFile(terra::sources(raster), tool, reference)
}

##############################################################################
# Generate a TWI map from a MRDEM map
##############################################################################
#' Generate a topographic wetness index raster
#'
#' @param dem DEM SpatRaster or staged file checksum used as a cache dependency;
#'   must describe `dem_path`.
#' @param dem_path Source elevation raster path, with horizontal and vertical
#'   units appropriate for slope calculation using zfactor = 1.
#' @param dem_filled_path Output path for the depression-filled DEM.
#' @param slope_path Output path for slope in the Whitebox default units.
#' @param flow_acc_path Output path for specific contributing area.
#' @param final_twi_path Output path for the final wetness index.
#' @param cachePath Directory for cached intermediate processing.
#' @param userTags Optional cache tags, default NULL.
#' @return SpatRaster named `twi`; missing cells follow Whitebox output.
#' @details Runs WhiteboxTools, writes intermediate/final rasters, updates
#'   caches, and emits progress messages. The final calculation is not cached
#'   here; callers must cache it if needed. Requires Cache, raster, and Whitebox
#'   wrappers on the search path. Tool failures propagate.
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
  # Fill depressions so water can flow across the elevation grid.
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
  dem_filled_path <- whiteboxRasterSource(dep, "wbt_fill_depressions", dem_path)

  message(
    "------------------------------------------------------------------------------"
  )
  # Derive slope from the filled DEM for the wetness calculation.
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
  slope_path <- whiteboxRasterSource(slope, "wbt_slope", dem_filled_path)

  message(
    "------------------------------------------------------------------------------"
  )
  # Estimate the contributing area feeding each cell.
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
  flow_acc_path <- whiteboxRasterSource(flow, "wbt_d8_flow_accumulation", dem_filled_path)

  message(
    "------------------------------------------------------------------------------"
  )
  message("Computing TWIMap (4/4) from MRDEMMap: Final step...")
  # Combine contributing area and slope; the caller must cache the final result.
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
#' Generate downslope distance to DEM-derived streams
#'
#' @param dem DEM SpatRaster or staged file checksum used as a cache dependency;
#'   must describe `dem_path`.
#' @param dem_path Source elevation raster path.
#' @param dem_breach_filled_path Output path for the breached DEM.
#' @param bf_flow_acc_path Output path for flow accumulation in cell counts.
#' @param streams_path Output path for streams at a fixed 1000-cell threshold.
#' @param downslope_dist_path Output distance raster path; distance units follow
#'   Whitebox's interpretation of the source grid.
#' @param cachePath Directory for cached intermediate processing.
#' @param userTags Optional cache tags, default NULL.
#' @return SpatRaster named `downslope_dist`; missing cells follow Whitebox output.
#' @details Runs WhiteboxTools with breaching dist = 3, writes intermediate/final
#'   rasters, updates caches, and emits progress messages. The final calculation
#'   is not cached here. Requires Cache, raster, and Whitebox wrappers on the
#'   search path. Tool failures propagate; thresholds are not configurable here.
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
  # Breach depressions to create connected downhill flow paths.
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
  dem_breach_filled_path <- whiteboxRasterSource(breach_dep, "wbt_breach_depressions_least_cost", dem_path)

  message(
    "------------------------------------------------------------------------------"
  )
  message(
    "Computing DownslopeDistMap (2/4) from MRDEMMap: Flow accumulation from breach filled..."
  )
  # Count upstream cells to identify concentrated flow.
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
  bf_flow_acc_path <- whiteboxRasterSource(flow, "wbt_d8_flow_accumulation", dem_breach_filled_path)

  message(
    "------------------------------------------------------------------------------"
  )
  message("Computing DownslopeDistMap (3/4) from MRDEMMap: Extract streams...")
  # Mark streams where upstream accumulation reaches the fixed threshold.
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
  streams_path <- whiteboxRasterSource(streams, "wbt_extract_streams", bf_flow_acc_path)

  message(
    "------------------------------------------------------------------------------"
  )
  message("Computing DownslopeDistMap (4/4) from MRDEMMap: Final step...")
  # Measure downhill distance to streams; the caller must cache the final result.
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
#' Read and crop a shallow SoilGrids property from its remote VRT
#'
#' @param mapName SoilGrids property identifier, for example `"clay"` or `"bdod"`.
#' @param destinationPath Existing directory for the cropped GeoTIFF.
#' @return Disk-backed SpatRaster in native SoilGrids units, from
#'   `SoilGrids_<mapName>_0-5cm_mean.tif`.
#' @details Accesses ISRIC over the network, crops to a fixed western-Canada
#'   bounding box in source coordinates, and overwrites the destination file.
#'   Coverage is regional, not global. Requires terra functions on the search
#'   path; this wrapper does not cache by itself. Read/write failures propagate.
cacheableGdalTranslateVRT <- function(mapName, destinationPath) {
  # Read the remote shallow-soil layer and limit it to the fixed regional extent.
  baseURL <- "/vsicurl?max_retry=3&retry_delay=1&list_dir=no&url=https://files.isric.org/soilgrids/latest/data/"
  vrt_rast <- rast(paste0(baseURL, mapName, "/", mapName, "_0-5cm_mean.vrt"))
  cropped_rast <- crop(vrt_rast, ext(-13597717, -10879995, 5233135, 7513741))

  # Save a local raster so later preparation does not need the remote VRT.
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
#' Write SoilGrids input with floating-point NoData encoding
#'
#' @param from SpatRaster to encode before interpolation; NA cells stay missing.
#' @param filename New output raster path; existing files are not overwritten.
#' @return Disk-backed SpatRaster returned by `terra::writeRaster()`.
#' @details Writes tiled, LZW-compressed FLT4S data with NoData = -9999 to prevent
#'   UInt32 NoData leakage into reprojection. Stops when writing fails.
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

#' Construct a provincial CANSIS raster filename
#'
#' @param mapName CANSIS property identifier, for example `"Clay"`.
#' @param province One non-missing Canadian province/territory postal code;
#'   case and surrounding whitespace are normalized.
#' @param depth Character depth tag, default `"X0_5_cm"` (0--5 cm).
#' @return Character filename for the 100 m, 1980--2000 v1 product, accounting
#'   for Yukon's date separator. Stops on unsupported province codes.
#' @details Does not check property or depth availability against the server.
cansisProvincialFileName <- function(mapName, province, depth = "X0_5_cm") {
  # Normalize the jurisdiction code and reject unsupported values.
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

#' Find Canadian jurisdictions intersecting an optionally buffered area
#'
#' @param area SpatVector study area or SpatRaster whose rectangular extent
#'   defines the search area; a defined CRS is required.
#' @param provinces Optional boundary SpatVector or input for `terra::vect()`,
#'   containing `postal` or `iso_3166_2` codes. NULL (default) uses Natural Earth.
#' @param bufferMeters Positive finite numeric scalar buffer in metres, default
#'   10000; other values disable buffering.
#' @param cachePath Boundary-download directory, default `tempdir()`.
#' @return Sorted unique supported postal codes. Missing/empty codes are dropped;
#'   unknown codes, absent code fields, or no intersections cause an error.
#' @details Uses installed Natural Earth data or downloads/extracts boundaries
#'   into `cachePath`. Reprojects boundaries when needed. Supply boundaries to
#'   avoid network access; supplied features must describe Canadian jurisdictions.
getCANSISProvinceCodes <- function(
  area,
  provinces = NULL,
  bufferMeters = 10000,
  cachePath = tempdir()
) {
  # Use a polygon search area, taking the full extent when given a raster.
  if (inherits(area, "SpatRaster")) {
    area <- terra::as.polygons(terra::ext(area), crs = terra::crs(area))
  } else if (!inherits(area, "SpatVector")) {
    stop("area must be a SpatVector or SpatRaster.")
  }

  # Prefer installed boundaries and download them only when needed.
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
  # Put boundaries on the search-area CRS before testing intersections.
  if (!terra::same.crs(provinces, searchArea)) {
    provinces <- terra::project(provinces, terra::crs(searchArea))
  }

  hits <- apply(terra::relate(provinces, searchArea, "intersects"), 1L, any)
  if (!any(hits)) {
    stop(
      "Study/plot area does not intersect any Canadian province or territory for CANSIS download."
    )
  }

  # Read postal codes from either supported boundary schema.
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
  # Return clean, unique codes only after checking that they are supported.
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

#' Download a provincial CANSIS raster with retries
#'
#' @param url Single raster download URL.
#' @param destFile Destination file path; parent directories are created.
#' @param overwrite Logical flag, default FALSE, allowing replacement of a
#'   readable nonempty raster instead of reuse.
#' @param maxAttempts Positive integer number of attempts, default 3.
#' @return Destination path after reuse or successful download.
#' @details Reuse checks only that a nonempty raster header opens with at least
#'   one layer, not full content integrity. Unreadable nonempty reuse candidates
#'   are removed. Downloads to a process-specific part file, checks its header,
#'   and replaces the destination. Uses curl with ALPN disabled, a 60-second
#'   connection timeout, and an 1800-second request timeout. Sleeps between
#'   retries; stops after exhaustion. May create/replace/remove files; cleans
#'   partial downloads on exit.
downloadCANSISProvincialFile <- function(
  url,
  destFile,
  overwrite = FALSE,
  maxAttempts = 3L
) {
  # Reuse an existing raster only when its header can be opened.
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
    # Validate the downloaded raster header before publishing the file.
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
    # Replace the destination only after a download passes the header check.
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
    # Pause between retries and report the last error if all attempts fail.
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

#' Combine provincial rasters using a virtual mosaic when aligned
#'
#' @param files Nonempty character vector of existing raster paths.
#' @param vrtFile Output VRT path for multiple tiles with matching CRS,
#'   resolution, and grid origin.
#' @return SpatRaster opened directly for one tile, a VRT for aligned tiles,
#'   or the result of `terra::merge()` for other grids.
#' @details Stops for missing inputs. The VRT branch creates directories and
#'   overwrites `vrtFile`; source tiles must remain available. Other grids may
#'   use temporary files and retain terra's overlap/missing-value behavior.
#'   Alignment checks do not guarantee that otherwise differing tiles can merge.
mergeCANSISProvincialRasters <- function(files, vrtFile) {
  # Require all source files; a single tile needs no mosaic.
  if (!length(files) || !all(file.exists(files))) {
    stop("All provincial CANSIS raster files must exist before merging.")
  }
  if (length(files) == 1L) {
    return(terra::rast(files[1L]))
  }

  # Compare grids to decide whether a lightweight virtual mosaic is possible.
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

#' Prepare provincial CANSIS soils and fill gaps from SoilGrids
#'
#' @param mapName CANSIS property identifier included in `CANSISMapToProcess`.
#' @param plotAndPixelGroupArea SpatVector covering plots and simulation pixels,
#'   used for province selection, cropping, and masking.
#' @param CANSISMapToProcess CANSIS identifiers with exactly one `mapName` match.
#' @param equivSoilGridsMaps Corresponding SoilGrids identifiers in the same order.
#' @param destinationPath Existing directory for downloaded and processed files.
#' @param cachePath Directory for cached processing and boundary downloads.
#' @param userTags Optional cache tags, default NULL.
#' @return SpatRaster named with lowercase `mapName`, using CANSIS values where
#'   available and SoilGrids elsewhere. SoilGrids bdod is divided by 100, other
#'   properties by 10, to match the expected CANSIS numeric scale. Cells missing
#'   from both sources remain NA.
#' @details May download soils/boundaries, writes rasters and a VRT, updates
#'   caches, and emits progress messages. Keeps the CANSIS grid and bilinearly
#'   aligns only the SoilGrids patch to that grid. Uses shallow
#'   (0--5 cm) SoilGrids data with fixed regional coverage. Callers must ensure
#'   property/unit compatibility. Existing floating-point SoilGrids outputs are
#'   not overwritten on cache misses. The final cover operation is not cached
#'   here. Requires terra/reproducible helpers on the search path; failures
#'   propagate.
getAndPatchCANSISSoilMap <- function(
  mapName,
  plotAndPixelGroupArea,
  CANSISMapToProcess,
  equivSoilGridsMaps,
  destinationPath,
  cachePath,
  userTags = NULL
) {
  # Identify the soil property and the provincial tiles needed for this area.
  varMapName <- paste0("WB_VBD_", mapName, "Map") # e.g. WB_VBD_clayMap
  message(
    "Downloading, merging, cropping and masking ",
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

  # Reuse or download each provincial source before combining the tiles.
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

  # Combine the selected tiles into one source for spatial preparation.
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

  # Keep the CANSIS lattice and a separate output from the former study-grid product.
  postProcessedPath <- file.path(
    destinationPath,
    paste0("CANSIS_", mapName, nameEnd, "_native", ext)
  )
  rast <- Cache(
    postProcess,
    mergedCansis,
    cropTo = plotAndPixelGroupArea,
    maskTo = plotAndPixelGroupArea,
    writeTo = postProcessedPath,
    method = "bilinear",
    cachePath = cachePath,
    userTags = c(
      userTags,
      paste0("CANSIS_", mapName, nameEnd, "_native", ext),
      paste(provinces, collapse = "_")
    ),
    overwrite = TRUE
  )

  # Use the predictor name expected by the model.
  names(rast) <- tolower(mapName)

  #-------------------------------------------------------------------------------
  # Prepare the matching SoilGrids property to fill gaps in CANSIS.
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

  # Fix the missing-value encoding before interpolation can spread bad values.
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
  # Align the patch to CANSIS rather than resampling the primary source.
  patchRast <- Cache(
    postProcess,
    sgrast,
    cropTo = plotAndPixelGroupArea,
    projectTo = rast,
    maskTo = plotAndPixelGroupArea,
    writeTo = file.path(
      destinationPath,
      paste0("SoilGrids_", SGMapName, "_0-5cm_mean_cansis_grid_float32.tif")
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
  # Convert SoilGrids units and fill only CANSIS gaps; callers cache the result.
  rast <- cover(
    rast,
    patchRast / ifelse(SGMapName == "bdod", 100, 10)
  )

  return(rast)
}

##############################################################################
# Fit the drainage model with plot data points
##############################################################################
#' Find the nearest valid cell within a native-grid pixel radius
#' @param raster Single-layer predictor SpatRaster on its original grid.
#' @param cell Index of the missing cell containing the plot.
#' @param radius Maximum center-to-center distance in pixels, scaled by the
#'   separate row and column resolutions of the raster.
#' @return Replacement cell index or NA; ties use the lowest cell index.
nearestDrainageCell <- function(raster, cell, radius) {
  # Enumerate just the local window, then discard cells outside the circle.
  rc <- terra::rowColFromCell(raster, cell)[1L, ]
  span <- floor(radius)
  rows <- seq.int(max(1, rc[1L] - span), min(nrow(raster), rc[1L] + span))
  cols <- seq.int(max(1, rc[2L] - span), min(ncol(raster), rc[2L] + span))
  d2 <- as.vector(outer((rows - rc[1L])^2, (cols - rc[2L])^2, `+`))
  cells <- as.vector(outer((rows - 1) * ncol(raster), cols, `+`))
  eligible <- d2 > 0 & d2 <= radius^2
  cells <- cells[eligible][order(d2[eligible], cells[eligible])]
  if (!length(cells)) return(NA_real_)
  value <- terra::extract(raster, cells)[[1L]]
  valid <- if (is.numeric(value)) is.finite(value) else !is.na(value)
  cells[which(valid)[1L]]
}

#' Extract named drainage predictors at plot locations
#'
#' @param plotPoints Point SpatVector with a defined CRS.
#' @param covariateMapList Uniquely named list of single-layer SpatRasters;
#'   list names determine the output predictor columns.
#' @param pixelDist Finite nonnegative maximum search distance in native pixels
#'   from a missing cell to a valid cell; default 0 disables substitution.
#' @param diagnostics Logical; if TRUE, return points and per-predictor
#'   substitution records and counts instead of just points.
#' @return Point SpatVector with predictor attributes added or replaced.
#'   With diagnostics, a list with `points`, `substitutions` (input row, cells,
#'   and distances), and `summary` (counts). Missing values remain NA.
#' @details Uses bilinear extraction for numeric rasters and simple cell lookup
#'   for categorical rasters to retain labels instead of interpolating codes.
#'   Projects the points, never the raster. No substitution outside its extent.
extractDrainagePredictors <- function(
  plotPoints,
  covariateMapList,
  pixelDist = 0,
  diagnostics = FALSE
) {
  # Require stable predictor names before adding attributes to the plots.
  predictorNames <- names(covariateMapList)
  if (
    is.null(predictorNames) ||
      anyNA(predictorNames) ||
      any(!nzchar(predictorNames)) ||
      anyDuplicated(predictorNames)
  ) {
    stop("Covariate maps must have unique, nonempty predictor names.")
  }
  if (!is.numeric(pixelDist) || length(pixelDist) != 1L ||
      !is.finite(pixelDist) || pixelDist < 0) {
    stop("searchDistInPixelNb must be finite and nonnegative.")
  }
  if (!inherits(plotPoints, "SpatVector") || terra::geomtype(plotPoints) != "points" ||
      !nrow(plotPoints) || !nzchar(terra::crs(plotPoints))) {
    stop("Drainage training needs nonempty point locations with a defined CRS.")
  }
  substitutions <- summaries <- setNames(vector("list", length(predictorNames)), predictorNames)
  # Extract one layer at a time so each model column has a clear source.
  for (predictor in predictorNames) {
    raster <- covariateMapList[[predictor]]
    if (!inherits(raster, "SpatRaster") || terra::nlyr(raster) != 1L) {
      stop("Expected one raster layer for predictor: ", predictor)
    }
    if (!nzchar(terra::crs(raster))) stop("Undefined raster CRS for predictor: ", predictor)
    points <- if (terra::same.crs(plotPoints, raster)) plotPoints else
      terra::project(plotPoints, terra::crs(raster))
    xy <- terra::crds(points)
    if (nrow(xy) != nrow(plotPoints)) stop("Expected exactly one location per plot.")
    cell <- terra::cellFromXY(raster, xy)

    # Check the containing cell first: bilinear extraction can otherwise fill a
    # blank cell implicitly, without honoring the substitution limit.
    direct <- terra::extract(raster, cell)[[1L]]
    categorical <- terra::is.factor(raster) || predictor %in% c("standtype", "ecoprov")
    valid <- if (is.numeric(direct)) is.finite(direct) else !is.na(direct)
    values <- direct
    values[!valid] <- NA
    if (!categorical && any(valid)) {
      interpolated <- terra::extract(raster, xy[valid, , drop = FALSE], method = "bilinear")[[1L]]
      rows <- which(valid)[is.finite(interpolated)]
      values[rows] <- interpolated[is.finite(interpolated)]
    }

    # Substitute only within the configured radius and retain the original labels.
    rows <- if (pixelDist >= 1) which(!valid & !is.na(cell)) else integer()
    replacement <- vapply(cell[rows], function(i) nearestDrainageCell(raster, i, pixelDist), numeric(1L))
    rows <- rows[!is.na(replacement)]
    replacement <- replacement[!is.na(replacement)]
    distanceM <- distancePixels <- numeric()
    if (length(rows)) {
      values[rows] <- terra::extract(raster, replacement)[[1L]]
      if (diagnostics) {
        target <- terra::xyFromCell(raster, replacement)
        offset <- terra::rowColFromCell(raster, replacement) - terra::rowColFromCell(raster, cell[rows])
        distancePixels <- sqrt(rowSums(offset^2))
        distanceM <- terra::distance(points[rows, ], terra::vect(target, crs = terra::crs(raster)),
                                     pairwise = TRUE, unit = "m")
      }
    }
    plotPoints[[predictor]] <- values
    if (diagnostics) {
      substitutions[[predictor]] <- data.frame(
        plotRow = rows, originalCell = cell[rows], replacementCell = replacement,
        distancePixels = distancePixels, distanceMetres = distanceM)
      summaries[[predictor]] <- data.frame(
        predictor = predictor, substituted = length(rows), missing = sum(is.na(values)),
        outside = sum(is.na(cell)), maxDistanceMetres = if (length(rows)) max(distanceM) else NA_real_)
    }
  }
  if (diagnostics) {
    return(list(points = plotPoints, substitutions = substitutions, summary = do.call(rbind, summaries)))
  }
  plotPoints
}

#' Split complete drainage plots into geographic training and test sets
#' @param points Complete plot locations in input row order, as a SpatVector.
#' @param response Two-class drainage factor in the same row order.
#' @param blockKm Positive square block width in kilometres.
#' @return List with training and test indices, block IDs, and a fallback
#'   reason (NULL if spatial). May use RNG for the stratified random fallback.
#' @details Uses fixed-origin EPSG:3978 blocks and chooses a contiguous side
#'   of a north/south or east/west cut near 30% of each class. Requires at
#'   least five training and two testing plots per class.
drainageValidationSplit <- function(points, response, blockKm) {
  if (!is.numeric(blockKm) || length(blockKm) != 1L || !is.finite(blockKm) ||
      blockKm <= 0 || !is.finite(blockKm * 1000)) {
    stop("validationBlockKm must be finite and positive.")
  }
  counts <- table(response)
  if (length(counts) != 2L || any(counts < 7L)) {
    stop("Drainage validation requires at least seven complete plots per drainage class.")
  }
  # Use a fixed metre-based grid so coordinate systems and row order do not set the blocks.
  xy <- terra::crds(terra::project(points, "EPSG:3978"))
  if (nrow(xy) != length(response) || any(!is.finite(xy))) {
    stop("Drainage plot locations could not be projected for spatial validation.")
  }
  grid <- floor(xy / (blockKm * 1000))
  block <- paste(grid[, 1L], grid[, 2L], sep = ":")
  indices <- seq_along(response)
  best <- integer()
  score <- Inf
  # Compare cuts on either axis and use the feasible side closest to 30% per class.
  for (axis in 1:2) {
    for (edge in head(sort(unique(grid[, axis])), -1L)) {
      for (side in list(grid[, axis] <= edge, grid[, axis] > edge)) {
        testCounts <- table(response[side])
        fraction <- testCounts / counts
        if (any(testCounts < 2L | counts - testCounts < 5L) ||
            sum(side) / length(side) < 0.15 || sum(side) / length(side) > 0.5) next
        loss <- sum((fraction - 0.3)^2)
        if (loss < score) {
          best <- indices[side]
          score <- loss
        }
      }
    }
  }
  reason <- NULL
  if (!length(best)) {
    reason <- "No contiguous block split held out 15–50% of plots with at least five training and two test plots per class."
    # Bound stratified counts explicitly, including for small classes.
    best <- sort(unlist(lapply(split(indices, response), function(i) {
      sample(i, min(length(i) - 5L, max(2L, floor(0.3 * length(i)))))
    }), use.names = FALSE))
  }
  list(train = setdiff(indices, best), test = best, block = block, fallback = reason)
}

#' Build grouped tuning folds when the training blocks support both classes
#' @param block Character block IDs for training rows only.
#' @param response Two-level factor of observed training classes.
#' @return Named list of caret training indices, or NULL if no suitable folds
#'   were found. Uses the caller's RNG state.
drainageTuningFolds <- function(block, response) {
  blocks <- sort(unique(block))
  indices <- seq_along(response)
  if (length(blocks) < 2L) return(NULL)
  # Try grouping whole blocks into up to five folds; never split a block to balance classes.
  for (k in seq.int(min(5L, length(blocks)), 2L, by = -1L)) {
    for (attempt in seq_len(50L)) {
      group <- match(block, sample(blocks))
      fold <- (group - 1L) %% k + 1L
      valid <- vapply(seq_len(k), function(i) {
        all(table(response[fold == i]) >= 2L) && all(table(response[fold != i]) >= 2L)
      }, logical(1))
      if (all(valid)) {
        return(setNames(lapply(seq_len(k), function(i) indices[fold != i]), paste0("Fold", seq_len(k))))
      }
    }
  }
  NULL
}

#' Fit and evaluate the drainage random-forest classifier
#'
#' @param plotPoints Point SpatVector with a two-level factor `drainage` response
#'   using valid class names, and optional `X` and `plot` identifiers.
#' @param covariateMapList Named list of single-layer predictor SpatRasters
#'   accepted by `extractDrainagePredictors()`; names become model columns.
#' @param pixelDist Extraction search radius in native pixels, default 0.
#' @param blockKm Positive width of square validation blocks in km, default 50.
#' @return Fitted caret `train` object for random-forest classification, with
#'   training provenance in its `drainageProvenance` attribute. Only named
#'   raster predictors and an optional supplied stand type enter the formula.
#' @details Excludes incomplete plots, holds out geographic blocks where feasible,
#'   and tunes using grouped folds when feasible. Records any random fallback.
#'   Uses down-sampling, class probabilities, and tuneLength = 10. Seeds the
#'   split, folds, and fit separately with 1990 and fixed R RNG kinds. Restores
#'   the caller's RNG kinds and `.Random.seed` (including its absence) on exit.
#'   R's Box-Muller generator can have a cached normal draw outside that seed.
#'   Updates the model cache and prints the model, held-out confusion matrix,
#'   and variable importance.
#'   Removed rows trigger writing/overwriting `plotPointsRemoved.shp` under
#'   `getPaths()$output`. Requires that path helper and caret/reproducible/terra
#'   helpers on the search path. Metrics describe the tested plots and areas only.
fit_WB_VegBasedDrainageModel <- function(
  plotPoints,
  covariateMapList,
  pixelDist = 0,
  blockKm = 50
) {
  # Restore the caller's seed and RNG settings even if fitting fails.
  callerSeed <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  callerKind <- RNGkind()
  on.exit({
    if (!identical(RNGkind(), callerKind)) do.call(RNGkind, as.list(callerKind))
    if (!is.null(callerSeed)) {
      assign(".Random.seed", callerSeed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)

  # Attach raster predictors to the observed drainage plots.
  nbPlotPoints <- nrow(plotPoints)
  plotChecksum <- digest::digest(
    list(crs = terra::crs(plotPoints), points = as.data.frame(plotPoints, geom = "WKT")),
    algo = "sha256"
  )
  message("Extracting drainage predictors for ", nbPlotPoints, " plots on native grids.")
  extraction <- extractDrainagePredictors(
    plotPoints,
    covariateMapList,
    pixelDist,
    diagnostics = TRUE
  )
  plotPoints <- extraction$points
  print(extraction$summary, row.names = FALSE)

  # Train only on plots with complete predictors and response.
  if (!"drainage" %in% names(plotPoints)) stop("Drainage training plots must include a drainage response.")
  varToKeep <- unique(c(names(covariateMapList), intersect("standtype", names(plotPoints)), "drainage"))
  modelData <- as.data.frame(plotPoints)[, varToKeep, drop = FALSE]
  response <- gsub("-", ".", as.character(modelData$drainage), fixed = TRUE)
  classes <- c("poorly.drained", "well.drained")
  if (any(!is.na(response) & !response %in% classes)) {
    stop("Drainage response must be poorly-drained or well-drained.")
  }
  modelData$drainage <- factor(response, levels = classes)
  keeps <- complete.cases(modelData)
  modelData <- modelData[keeps, , drop = FALSE]

  # Save excluded plot locations so missing coverage can be investigated.
  if (nrow(modelData) < nbPlotPoints) {
    message("Excluded ", sum(!keeps), " plots with missing predictors or drainage; locations saved to plotPointsRemoved.shp.")
    writeVector(
      plotPoints[!keeps, ],
      file.path(getPaths()$output, "plotPointsRemoved.shp"),
      overwrite = TRUE
    )
  }

  # Keep geographic test blocks out of tuning and model fitting.
  seed <- 1990L
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  rngKind <- RNGkind()
  split <- drainageValidationSplit(plotPoints[keeps, ], modelData$drainage, blockKm)
  splitMethod <- if (is.null(split$fallback)) "spatial block holdout" else "random stratified (not spatial)"
  if (!is.null(split$fallback)) message("Spatial holdout unavailable; using a random split. ", split$fallback)
  trainSet <- modelData[split$train, , drop = FALSE]
  testSet <- modelData[split$test, , drop = FALSE]
  message(
    "Plot points (n=",
    nrow(modelData),
    ") used ", splitMethod, ": training (n=",
    nrow(trainSet),
    ") and test (n=",
    nrow(testSet),
    ")..."
  )

  # Prefer spatial tuning folds within the training partition only.
  set.seed(seed)
  folds <- drainageTuningFolds(split$block[split$train], trainSet$drainage)
  tuningFallback <- if (is.null(folds)) "Could not form grouped tuning folds with at least two plots per class in each partition." else NULL
  if (!is.null(tuningFallback)) message("Spatial tuning unavailable; using random cross-validation. ", tuningFallback)
  set.seed(seed)
  fitControl <- caret::trainControl(
    method = if (is.null(folds)) "repeatedcv" else "cv",
    number = if (is.null(folds)) min(5L, floor(min(table(trainSet$drainage)) / 2)) else length(folds),
    repeats = if (is.null(folds)) 5L else NA,
    index = folds,
    sampling = "down",
    summaryFunction = twoClassSummary,
    classProbs = TRUE
  )

  # Fit or retrieve the cached random forest using the remaining attributes.
  message("Fitting the drainage model...")
  drainageModel <- Cache(
    train,
    drainage ~ .,
    data = trainSet,
    method = "rf", # "rf" = random forest or "xgbTree" = boosted regression trees,
    # See topepo.github.io/caret for more model tags that can be used here
    metric = "ROC",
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
  # Report held-out classification results separately from training summaries.
  heldOut <- confusionMatrix(predict(drainageModel, testSet), testSet$drainage)
  print(heldOut)

  message(
    "------------------------------------------------------------------------------"
  )
  # Record the inputs and diagnostics without embedding plot coordinates or rasters.
  # Fingerprint the actual model rows, not just filenames that could be reused.
  schema <- drainagePredictorSchema(drainageModel)
  packages <- c("caret", "randomForest", "terra", "reproducible", "pROC")
  attr(drainageModel, "drainageProvenance") <- list(
    version = 1L,
    recordedAt = Sys.time(),
    predictors = schema,
    units = setNames(vapply(names(schema), function(nm) {
      drainageRasterUnits(covariateMapList[[nm]])
    }, character(1)), names(schema)),
    response = as.character(drainageModel$levels),
    training = list(
      plotChecksum = plotChecksum,
      trainChecksum = digest::digest(trainSet, algo = "sha256"),
      testChecksum = digest::digest(testSet, algo = "sha256"),
      rasterSources = lapply(covariateMapList, terra::sources),
      nPlots = nbPlotPoints,
      nTrain = nrow(trainSet),
      nTest = nrow(testSet),
      nExcluded = sum(!keeps),
      searchRadiusPixels = pixelDist,
      extraction = list(summary = extraction$summary, substitutions = extraction$substitutions,
                        excludedRows = which(!keeps)),
      seed = seed,
      rngKind = rngKind
    ),
    software = list(R = as.character(getRversion()), packages = setNames(vapply(
      packages, function(pkg) as.character(utils::packageVersion(pkg)), character(1)
    ), packages)),
    validation = list(
      split = splitMethod,
      fallbackReason = split$fallback,
      blockKm = blockKm,
      blockCRS = "EPSG:3978",
      blocks = data.frame(plotRow = which(keeps), block = split$block,
                          partition = ifelse(seq_len(nrow(modelData)) %in% split$test, "test", "train")),
      classCounts = list(train = table(trainSet$drainage), test = table(testSet$drainage)),
      heldOut = heldOut,
      tuningFallbackReason = tuningFallback,
      resampling = drainageModel$control[c("method", "number", "repeats", "sampling")],
      tuningResults = drainageModel$results,
      bestTune = drainageModel$bestTune
    )
  )

  # Show predictor importance and return the fitted model for map prediction.
  print(varImp(drainageModel))
  return(drainageModel)
}
