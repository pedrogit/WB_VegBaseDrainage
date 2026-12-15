defineModule(sim, list(
  name = "WB_VegBasedDrainage",
  description = paste("Construct a model for drainage in western boreal canada using plot data and other covariates and reuse it to predict drainage from Biomass_core simulated maps"),
  keywords = c("drainage", "western boreal"),
  authors =  c(
    person("Pierre", "Racine", email= "pierre.racine@sbf.ulaval.ca", role = "cre"),
    person("Andres", "Caseiro Guilhem", email= "andres.caseiro-guilhem.1@ulaval.ca", role = "aut")
  ),
  childModules = character(0),
  version = list(WB_VegBasedDrainage = "0.0.0.1"),
  timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year",
  # citation = list("citation.bib"),
  # documentation = list("NEWS.md", "README.md", "WB_VegBasedDrainage.Rmd"),
  # Provincial soils use curl downloads and Natural Earth province boundaries.
  reqdPkgs = list("data.table", "terra", "reproducible", "LandR", "whitebox",
                  "caret", "randomForest", "pROC", "curl", "rnaturalearth", "digest"),
  loadOrder = list(after = c("WB_HartJohnstoneForestClasses")),
  parameters = rbind(
    defineParameter("reuseSavedModel", "logical", FALSE, NA, NA,
                    "Load the shared model from inputPath, or fit and save it there if absent."),
    defineParameter("drainageModelInputPath", "character", "", NA, NA,
                    "Optional existing RDS with drainage training provenance; skips fitting."),
    defineParameter("drainageModelOutputPath", "character", "", NA, NA,
                    "Optional new RDS path at which to save a model fitted by this run."),
    defineParameter("MRDEMMode", "character", "reuse", NA, NA,
                    "DEM source and verification policy: refresh, reuse, localOnly, localVerify or localTrusted."),
    defineParameter("MRDEMBufferCells", "numeric", 50, 0, NA,
                    "Whole initialization-grid cells to add per side when cropping MRDEM for missing terrain predictors."),
    defineParameter("predictionWorkers", "numeric", 1, 1, NA,
                    "Positive integer worker count for drainage prediction; 1 uses the main R process."),
    defineParameter("outputDrainageDiagnostics", "logical", FALSE, NA, NA,
                    "Add drainage class-score and classification-ambiguity maps at each drainage update."),
    defineParameter("WB_VegBasedDrainageTimeStep", "numeric", NA_real_, NA, NA,
                    "Simulation time at which the drainage map is regenerated."),
    defineParameter("searchDistInPixelNb", "numeric", 1, 0, NA,
                    "Maximum distance in native pixels from a missing cell to a replacement cell; 0 disables substitution."),
    defineParameter("validationBlockKm", "numeric", 50, 0, NA,
                    "Positive side length in km of drainage validation blocks on the Canada Atlas Lambert grid.")
  ),
  inputObjects = rbind(
    expectsInput(objectName = "WB_HartJohnstoneForestClassesMap",
                 objectClass = "SpatRast",
                 desc = paste("WB_HartJohnstoneForestClassesMap from the ",
                              "WB_HartJohnstoneForestClasses module used as ",
                              "standtype"),
                 sourceURL = NA),
    # simInit exposes user-supplied objects to .inputObjects through this
    # metadata. The classifier's output does not exist until its first event.
    expectsInput(objectName = "pixelGroupMap",
                 objectClass = "SpatRast",
                 desc = "Optional initialization grid when the loaded forest classifier has not yet produced its map.",
                 sourceURL = NA),
    expectsInput(objectName = "rasterToMatch",
                 objectClass = "SpatRast",
                 desc = "Optional fallback initialization grid when neither a forest-class map nor pixelGroupMap is available.",
                 sourceURL = NA),
    expectsInput(objectName = "plotPoints", 
                 objectClass = "data.table", 
                 desc = paste("Plot data to fit drainage model. Should contain a ",
                              "latitude, a longitude and at least one column named ",
                              "\"drainage\" with drainage classes. Can also contain a ",
                              "\"standtype\". Standtype will be extracted from the ",
                              "WB_HartJohnstoneForestClasses map if this module ",
                              "is present."), 
                 sourceURL = NA),
    expectsInput(objectName = "MRDEMMap", 
                 objectClass = "SpatRast", 
                 desc = "Medium Resolution Digital Elevation Model (MRDEM) for Canada", 
                 sourceURL = "https://canelevation-dem.s3.ca-central-1.amazonaws.com/mrdem-30/mrdem-30-dtm.tif"),
    expectsInput(objectName = "TWIMap", 
                 objectClass = "SpatRast", 
                 desc = "TWI raster computed from Canada DEM", 
                 sourceURL = NA),
    expectsInput(objectName = "DownslopeDistMap", 
                 objectClass = "SpatRast", 
                 desc = "Downslope distance to water map derived from Canada DEM", 
                 sourceURL = NA),
    expectsInput(objectName = "AspectMap", 
                 objectClass = "SpatRast", 
                 desc = "Aspect raster derived from Canada DEM", 
                 sourceURL = NA),
    expectsInput(objectName = "WB_VBD_ClayMap", 
                 objectClass = "SpatRast", 
                 desc = "Clay raster from NRCan", 
                 sourceURL = "https://agriculture.canada.ca/atlas/data_donnees/griddedSoilsCanada/data_donnees/raster/Clay/"),
    expectsInput(objectName = "WB_VBD_SandMap", 
                 objectClass = "SpatRast", 
                 desc = "Sand raster from NRCan", 
                 sourceURL = "https://agriculture.canada.ca/atlas/data_donnees/griddedSoilsCanada/data_donnees/raster/Sand/"),
    expectsInput(objectName = "WB_VBD_SiltMap", 
                 objectClass = "SpatRast", 
                 desc = "Silt raster from NRCan", 
                 sourceURL = "https://agriculture.canada.ca/atlas/data_donnees/griddedSoilsCanada/data_donnees/raster/Silt/"),
    expectsInput(objectName = "WB_VBD_BDMap", 
                 objectClass = "SpatRast", 
                 desc = "Bulk Density raster from NRCan", 
                 sourceURL = "https://agriculture.canada.ca/atlas/data_donnees/griddedSoilsCanada/data_donnees/raster/BD/"),
    expectsInput(objectName = "WB_VegBasedDrainageModel", 
                 objectClass = "", 
                 desc = "Optional fitted caret or randomForest drainage classifier, with or without training provenance.",
                 sourceURL = NA),
    expectsInput(objectName = "EcoProvincesMap", 
                 objectClass = "SpatRaster",
                 desc = "", 
                 sourceURL = "https://dmap-prod-oms-edc.s3.us-east-1.amazonaws.com/ORD/Ecoregions/cec_na/NA_CEC_Eco_Level3.zip")
  ),
  outputObjects = rbind(
    createsOutput(objectName = "WB_VegBasedDrainageMap", 
                  objectClass = "SpatRast", 
                  desc = "Drainage map predicted from the model"),
    createsOutput(objectName = "WB_VegBasedDrainageProbabilityMap",
                  objectClass = "SpatRaster",
                  desc = "Optional two-layer model class-score map, produced when outputDrainageDiagnostics is TRUE."),
    createsOutput(objectName = "WB_VegBasedDrainageAmbiguityMap",
                  objectClass = "SpatRaster",
                  desc = "Optional inverse class-score margin, not calibrated prediction error.")
  )
))

doEvent.WB_VegBasedDrainage = function(sim, eventTime, eventType) {
  switch(
    eventType,
    
    init = {
      mod$drainageInterval <- resolveDrainageInterval(
        P(sim)$WB_VegBasedDrainageTimeStep,
        params(sim)$Biomass_core$successionTimestep,
        if (drainageHasClassifier(sim)) params(sim)$WB_HartJohnstoneForestClasses$WB_HJForestClassesTimeStep)
      mod$drainageIndex <- 0L
      # Predict after the coupled classifier has refreshed the forest classes.
      sim <- scheduleEvent(sim, time(sim), "WB_VegBasedDrainage", "reComputeDrainageMap", 8.6)
    },
    
    reComputeDrainageMap = {
      sim <- reComputeDrainageMap(sim)
      mod$drainageIndex <- mod$drainageIndex + 1L
      # Count from the start to avoid accumulating floating-point timing drift.
      nextTime <- start(sim) + mod$drainageIndex * mod$drainageInterval
      if (nextTime <= end(sim))
        sim <- scheduleEvent(sim, nextTime, "WB_VegBasedDrainage", "reComputeDrainageMap", 8.6)
    },
    warning(noEventWarning(sim))
  )
  return(invisible(sim))
}

drainageHasClassifier <- function(sim) {
  loaded <- SpaDES.core::modules(sim)
  "WB_HartJohnstoneForestClasses" %in%
    c(names(loaded), unlist(loaded, use.names = FALSE))
}

#' Fit and optionally save a drainage model when the training inputs are ready
#' @param sim SpaDES state with plots and prepared covariates.
#' @param allowDefer Logical; allow the loaded classifier to provide a later forest map.
#' @return Updated state with the fitted model, or unchanged state if deferred
#'   or already fitted. Training may write diagnostics, update the cache and
#'   change the RNG state; persistence writes a new RDS only when requested.
fitDrainageModelIfReady <- function(sim, allowDefer = FALSE) {
  # Never refit or resave an existing model.
  if (!is.null(sim$WB_VegBasedDrainageModel)) return(sim)
  if (is.null(sim$plotPoints)) stop("Drainage training requires plotPoints.")
  mapNames <- drainagePredictorMaps()
  if (!"standtype" %in% names(sim$plotPoints)) {
    if (is.null(sim$WB_HartJohnstoneForestClassesMap)) {
      # The classifier may be loaded but not have produced its first map yet.
      if (allowDefer && drainageHasClassifier(sim)) return(sim)
      stop("Drainage training needs standtype in plotPoints or a current forest-class map.")
    }
    mapNames <- c(standtype = "WB_HartJohnstoneForestClassesMap", mapNames)
  }
  # Extract from training coverage before the static layers are aligned for prediction.
  maps <- setNames(lapply(mapNames, function(nm) sim[[nm]]), names(mapNames))
  if ("standtype" %in% names(maps))
    maps$standtype <- canonicalDrainageForest(maps$standtype)
  sim$WB_VegBasedDrainageModel <- fit_WB_VegBasedDrainageModel(
    plotPoints = sim$plotPoints, covariateMapList = maps,
    pixelDist = P(sim)$searchDistInPixelNb,
    blockKm = if (is.null(P(sim)$validationBlockKm)) 50 else P(sim)$validationBlockKm)
  if (is.null(sim$WB_VegBasedDrainageModel)) stop("Drainage model fitting returned no model.")
  outputPath <- if (isTRUE(P(sim)$reuseSavedModel)) {
    sharedDrainageModelPath()
  } else {
    drainageModelPath(P(sim)$drainageModelOutputPath, "drainageModelOutputPath")
  }
  if (nzchar(outputPath)) {
    saveDrainageModel(sim$WB_VegBasedDrainageModel, outputPath)
  }
  sim
}

#' Locate the drainage model shared by runs with the same input directory
#' @return Full model filename under the SpaDES input directory. Does not create
#'   files or directories; stops if the input directory is unavailable.
sharedDrainageModelPath <- function() {
  # Store the fit with project inputs, not with per-run outputs or cache files.
  inputDir <- getPaths()$inputPath
  if (length(inputDir) != 1L || is.na(inputDir) || !dir.exists(inputDir)) {
    stop("reuseSavedModel requires an existing SpaDES inputPath directory.")
  }
  file.path(inputDir, "WB_VegBasedDrainageModel.rds")
}

#' Align only the static rasters needed for drainage prediction
#' @param sim SpaDES state containing the fitted model and predictor rasters.
#' @param template Single-layer prediction grid.
#' @return Updated state with required static rasters aligned; unused inputs are untouched.
#' @details Checks declared units before reprojection. Uses nearest-neighbor for
#'   categorical rasters and ecoprovince codes, and bilinear interpolation
#'   otherwise. Reprojection may write temporary files.
alignDrainagePredictionInputs <- function(sim, template) {
  validateDrainageRaster(template, "prediction grid")
  required <- intersect(names(drainagePredictorSchema(sim$WB_VegBasedDrainageModel)), names(drainagePredictorMaps()))
  maps <- setNames(lapply(drainagePredictorMaps()[required], function(nm) sim[[nm]]), required)
  checkDrainageModelUnits(sim$WB_VegBasedDrainageModel, maps)
  # Match named predictors to their simulation objects and align them as needed.
  for (predictor in required) {
    nm <- drainagePredictorMaps()[[predictor]]
    x <- maps[[predictor]]
    validateDrainageRaster(x, nm)
    if (!terra::compareGeom(x, template, stopOnError = FALSE)) {
      # Province codes are categories; interpolation would invent invalid codes.
      method <- if (nm == "EcoProvincesMap" || terra::is.factor(x)) "near" else "bilinear"
      x <- terra::project(x, template, method = method)
    }
    sim[[nm]] <- x
  }
  sim
}

#' Predict drainage for the current forest map
#' @param sim SpaDES state with the current forest grid and drainage inputs.
#' @return Updated state containing the fitted model and drainage class raster,
#'   plus class-score and ambiguity maps if `outputDrainageDiagnostics` is TRUE.
#' @details Fits a model if necessary, aligns the required predictors, and may
#'   start temporary prediction workers if configured. The optional outputs
#'   are updated in the simulation state, not explicitly saved to disk.
reComputeDrainageMap <- function(sim) {
  # The forest grid is required even if stand type is not a model predictor.
  if (is.null(sim$WB_HartJohnstoneForestClassesMap))
    stop("Drainage prediction requires WB_HartJohnstoneForestClassesMap; the classifier must run first.")
  sim <- fitDrainageModelIfReady(sim)
  sim <- alignDrainagePredictionInputs(sim, sim$WB_HartJohnstoneForestClassesMap)
  message("Recomputing sim$WB_VegBasedDrainageMap for ", 
          format(ncell(sim$WB_HartJohnstoneForestClassesMap), scientific = FALSE), " pixels..")
  diagnostics <- isTRUE(P(sim)$outputDrainageDiagnostics)
  prediction <- computeDrainageMap(
    WB_VegBasedDrainageModel = sim$WB_VegBasedDrainageModel,
    HJForestClassesMap = sim$WB_HartJohnstoneForestClassesMap,
    TWIMap = sim$TWIMap,
    DownslopeDistMap = sim$DownslopeDistMap,
    AspectMap = sim$AspectMap,
    WB_VBD_ClayMap = sim$WB_VBD_ClayMap,
    WB_VBD_SandMap = sim$WB_VBD_SandMap,
    WB_VBD_SiltMap = sim$WB_VBD_SiltMap,
    WB_VBD_BDMap = sim$WB_VBD_BDMap,
    EcoProvincesMap = sim$EcoProvincesMap,
    predictionWorkers = P(sim)$predictionWorkers,
    outputDrainageDiagnostics = diagnostics
  )

  # Publish diagnostics separately so downstream modules still receive the class map.
  if (diagnostics) {
    sim$WB_VegBasedDrainageMap <- prediction$classMap
    sim$WB_VegBasedDrainageProbabilityMap <- prediction$probabilityMap
    sim$WB_VegBasedDrainageAmbiguityMap <- prediction$ambiguityMap
  } else {
    sim$WB_VegBasedDrainageMap <- prediction
  }
  return(invisible(sim))
}

#' Prepare and validate the inputs for drainage prediction and optional training
#' @param sim SpaDES simulation state containing any supplied inputs.
#' @return Updated simulation state with the prepared predictors and any fitted model.
#' @details May read a model RDS or write a newly fitted one when requested.
#'   Missing inputs may require downloads, cache writes, and WhiteboxTools.
#'   A supplied DEM bypasses MRDEM acquisition and is staged only if needed.
#'   A positive MRDEM buffer expands only the automatically acquired DEM's
#'   study rectangle before the plot union and uses separate terrain output files.
.inputObjects <- function(sim) {
  # Validate the DEM settings before preparing inputs.
  demPolicy <- resolveMRDEMMode(P(sim)$MRDEMMode)
  demBufferCells <- resolveMRDEMBufferCells(P(sim)$MRDEMBufferCells)
  userTags <- c(currentModule(sim), "function:.inputObjects") 
  # Load before selecting layers so reusing a model never prepares training inputs.
  reuse <- P(sim)$reuseSavedModel
  if (is.null(reuse)) reuse <- FALSE
  if (!is.logical(reuse) || length(reuse) != 1L || is.na(reuse)) {
    stop("reuseSavedModel must be TRUE or FALSE.")
  }
  inputPath <- drainageModelPath(P(sim)$drainageModelInputPath, "drainageModelInputPath")
  outputPath <- drainageModelPath(P(sim)$drainageModelOutputPath, "drainageModelOutputPath")
  if (reuse && (nzchar(inputPath) || nzchar(outputPath) || !is.null(sim$WB_VegBasedDrainageModel))) {
    stop("reuseSavedModel cannot be combined with an explicit model path or a supplied WB_VegBasedDrainageModel.")
  }
  if ((nzchar(inputPath) && !is.null(sim$WB_VegBasedDrainageModel)) ||
      (nzchar(outputPath) && (nzchar(inputPath) || !is.null(sim$WB_VegBasedDrainageModel)))) {
    stop("Choose only one drainage model option: supply a model, load an RDS, or save a new fit.")
  }
  if (nzchar(inputPath)) sim$WB_VegBasedDrainageModel <- loadDrainageModel(inputPath)
  if (nzchar(outputPath)) checkNewDrainageModelPath(outputPath)
  if (reuse) {
    # Only an absent file triggers fitting; an occupied but invalid path must fail.
    sharedPath <- sharedDrainageModelPath()
    link <- Sys.readlink(sharedPath)
    if (file.exists(sharedPath) || (!is.na(link) && nzchar(link))) {
      sim$WB_VegBasedDrainageModel <- loadDrainageModel(sharedPath)
    }
  }
  ##############################################################################
  # A loaded classifier is a provider even before its first classification event.
  ##############################################################################
  if (is.null(sim$WB_HartJohnstoneForestClassesMap) && !drainageHasClassifier(sim))
    stop("WB_VegBasedDrainage requires an externally supplied WB_HartJohnstoneForestClassesMap or a loaded WB_HartJohnstoneForestClasses provider.")

  if (!is.null(sim$WB_HartJohnstoneForestClassesMap)){
    baseRast <- sim$WB_HartJohnstoneForestClassesMap
  }
  else if (!is.null(sim$pixelGroupMap)){
    baseRast <- sim$pixelGroupMap
  }
  else if (!is.null(sim$rasterToMatch)){
    baseRast <- sim$rasterToMatch
  }
  else {
    stop(paste("At least one of WB_HartJohnstoneForestClassesMap, pixelGroupMap or ",
               "rasterToMatch must be defined in sim before WB_VegBasedDrainage can be initialized..."))
  }
  validateDrainageRaster(baseRast, "drainage initialization grid")
  baseExtent <- ext(baseRast)
  baseCRS <- crs(baseRast)
  baseExtentPoly <- vect(baseExtent, crs = baseCRS)

  ##############################################################################
  # Use our own plotPoints data if none is supplied
  ##############################################################################
  needsTraining <- is.null(sim$WB_VegBasedDrainageModel)
  predictorMaps <- drainagePredictorMaps()[intersect(
    names(drainagePredictorSchema(sim$WB_VegBasedDrainageModel)), names(drainagePredictorMaps()))]
  checkDrainageModelUnits(sim$WB_VegBasedDrainageModel,
                          lapply(predictorMaps, function(nm) sim[[nm]]))
  requiredMaps <- unname(predictorMaps)
  if (is.null(sim$plotPoints) && needsTraining){
    message("##############################################################################")   
    message("plotPoints not supplied.")   
    message("You must provide a CSV table with \"drainage\", \"latitude\", \"longitude\" ")
    message("and \"standtype\" following the WB_HartJohnstone classification in order to ")
    message("fit the WB_VegBasedDrainageModel.")
    plotFilePath <- file.path(getPaths()$modulePath, currentModule(sim), "data/plotData.csv")
    sim$plotPoints <- getAndcleanPlotData(plotFilePath, baseCRS)
    message("Loaded default plot data points as sim$plotPoints (n=", nrow(sim$plotPoints), ")...")
    # writeVector(sim$plotPoints, "G:/Home/temp/plotPoints.shp", overwrite=TRUE)
  }
  
  ##############################################################################
  # Compute the joined area covered by the plot data AND the pixelGroupMap raster
  # (actually WB_HartJohnstoneForestClassesMap here) in order to prepInputs() 
  # covariates to this area to fit the model. Once the model is fitted, we crop 
  # the covariate back to the pixelGroupMap area
  ##############################################################################
  
  # A supplied model needs only study-area predictors, not training-plot coverage.
  plotAndPixelGroupArea <- baseExtentPoly
  if (needsTraining) {
    plotPoints100KmBuffers <- terra::aggregate(terra::buffer(sim$plotPoints, width = 100000))
    plotAndPixelGroupArea <- terra::aggregate(rbind(plotPoints100KmBuffers, baseExtentPoly))
  }

  # mapView(plotAndPixelGroupArea)
  # writeVector(plotAndPixelGroupArea, file.path(getPaths()$cache, "plotAndPixelGroupArea.shp"), overwrite = TRUE)
  
  # Ecoprovince starts as polygons and needs a raster template covering both areas.
  plotAndPixelGroupAreaRast <- terra::extend(baseRast, plotAndPixelGroupArea)
  
  
  ##############################################################################
  # Define a function to download a portion of a VRT raster
  ##############################################################################
  # cropVRTToDisk <- function(vrtURL, cropTo, destinationPath){
  #   vsicurlURL = paste0("/vsicurl?max_retry=3&retry_delay=1&list_dir=no&url=", vrtURL)
  #   vrt <- terra::rast(vsicurlURL)
  #   cropTo <- terra::project(cropTo, crs(vrt))
  #   cropped_rast <- terra::crop(vrt, cropTo)
  #   writeRaster(cropped_rast, destinationPath, overwrite = TRUE)
  #   return(rast(destinationPath))
  # }
  
  ##############################################################################
  # Download and postProcess the Medium Resolution Digital Elevation Model (MRDEM)
  # for Canada if required
  ##############################################################################
  terrainMaps <- intersect(c("TWIMap", "DownslopeDistMap", "AspectMap"), requiredMaps)
  missingTerrain <- terrainMaps[!vapply(terrainMaps, suppliedElsewhere, logical(1), sim = sim)]
  suppliedDEM <- suppliedElsewhere("MRDEMMap", sim)
  if (length(missingTerrain) && suppliedDEM) {
    # Use stable, DEM-specific paths for both Whitebox inputs and outputs.
    staged <- stageSuppliedDrainageDEM(sim$MRDEMMap, getPaths()$cachePath, missingTerrain)
    plotAndPixelGroupAreaDemPath <- staged$path
    terrainCacheInput <- staged$checksum
    terrainOutputDir <- dirname(staged$path)
  } else if (length(missingTerrain)) {
    # Keep the original crop and mask at zero. Otherwise expand the study
    # rectangle before joining it with the unchanged training buffers.
    demCropArea <- plotAndPixelGroupArea
    if (demBufferCells > 0) {
      demCropArea <- vect(bufferMRDEMStudyExtent(baseRast, demBufferCells), crs = baseCRS)
      if (needsTraining) {
        demCropArea <- terra::aggregate(rbind(plotPoints100KmBuffers, demCropArea))
      }
    }

    message("##############################################################################")   
    message("MRDEMMap not supplied.")   
    message("Preparing native-grid MRDEM for the study area",
            if (demBufferCells > 0) paste0(" + ", demBufferCells, " initialization cells per side"),
            if (needsTraining) " and the 100 km training plot buffers", "...")
    
    # message("------------------------------------------------------------------------------")   
    # message("Downloading a cropped version of MRDEM...")
    # croppedDEMPath <- file.path(getPaths()$cachePath, "mrdem-30-dtm_cropped.tif")
    # sim$MRDEMMap <- Cache(
    #   cropVRTToDisk,
    #   vrtURL = extractURL("MRDEMMap", sim),
    #   cropTo = plotAndPixelGroupArea,
    #   destinationPath = croppedDEMPath
    # )
    # 
    # message("------------------------------------------------------------------------------")   
    # message("Projecting and masking MRDEM...")
    # Keep native-grid terrain files separate from the previous prepared DEM and derivatives.
    terrainOutputDir <- file.path(getPaths()$cachePath, "nativeMRDEM")
    if (demBufferCells > 0) {
      # Isolate all prepared files by buffer size and crop geometry, while sharing
      # the source download and its checksum registration with unbuffered runs.
      areaKey <- digest::digest(
        list(crs = baseCRS, geom = terra::geom(demCropArea)), algo = "xxhash64"
      )
      terrainOutputDir <- file.path(
        terrainOutputDir, paste0("buffer-", sprintf("%.17g", demBufferCells), "-cells"), areaKey
      )
    }
    if (!dir.exists(terrainOutputDir) &&
        !dir.create(terrainOutputDir, recursive = TRUE, showWarnings = FALSE)) {
      stop("Cannot create the native-grid MRDEM cache directory: ", terrainOutputDir)
    }
    plotAndPixelGroupAreaDemPath <- file.path(terrainOutputDir, "plotAndPixelGroupAreaDem.tif")
    # sim$MRDEMMap <- Cache(
    #   postProcess,
    #   from = croppedDEMPath,
    #   projectTo = plotAndPixelGroupAreaRast,
    #   align_only = TRUE,
    #   maskTo = plotAndPixelGroupArea,
    #   writeTo = plotAndPixelGroupAreaDemPath,
    #   userTags = c(userTags, "MRDEMMap")
    # )
      
    if (demPolicy$localOnly) {
      # Bypass remote preparation entirely when only the verified local DEM is allowed.
      localDem <- file.path(getPaths()$cachePath, "mrdem-30-dtm.tif")
      if (!file.exists(localDem)) stop("Local-only MRDEM file is missing: ", localDem)
      message("Processing MRDEM exclusively from local file: ", localDem)
      if (demPolicy$registered) {
        sourceFingerprint <- fingerprintLocalDEM(localDem,
          reverify = demPolicy$reverify)
        sim$MRDEMMap <- Cache(
          processFingerprintedDEM,
          sourcePathRaw = charToRaw(normalizePath(localDem, winslash = "/", mustWork = TRUE)),
          sourceFingerprint = sourceFingerprint,
          processingVersion = localDEMProcessingVersion(),
          cropTo = demCropArea,
          maskTo = demCropArea,
          method = "bilinear",
          writeTo = plotAndPixelGroupAreaDemPath,
          overwrite = TRUE,
          cachePath = getPaths()$cachePath,
          userTags = c(userTags, "MRDEMMap", "local-only", "immutable-source")
        )
      } else {
        sim$MRDEMMap <- Cache(
          reproducible::postProcessTo,
          from = terra::rast(localDem),
          cropTo = demCropArea,
          maskTo = demCropArea,
          method = "bilinear",
          writeTo = plotAndPixelGroupAreaDemPath,
          overwrite = TRUE,
          cachePath = getPaths()$cachePath,
          userTags = c(userTags, "MRDEMMap", "local-only")
        )
      }
    } else {
      sim$MRDEMMap <- Cache(
        prepInputs,
        url = extractURL("MRDEMMap", sim),
        targetFile = "mrdem-30-dtm.tif",
        destinationPath = getPaths()$cachePath,
        fun = terra::rast,
        cropTo = demCropArea,
        maskTo = demCropArea,
        method = "bilinear",
        writeTo = plotAndPixelGroupAreaDemPath,
        userTags = c(userTags, "MRDEMMap"),
        purge = demPolicy$purge,
        verbose = 3,
        overwrite = TRUE
      )
    }
    terrainCacheInput <- sim$MRDEMMap
  }

  ##############################################################################
  # Generate a TWI map from the MRDEM if it is not supplied
  ##############################################################################
  if ("TWIMap" %in% missingTerrain) {
    message("##############################################################################")   
    message("TWIMap not supplied.")   
    sim$TWIMap <- Cache(
      generateTWIMap(
        dem = terrainCacheInput,
        dem_path = plotAndPixelGroupAreaDemPath,
        dem_filled_path = file.path(terrainOutputDir, "plotAndPixelGroupAreaDem_filled.tif"),
        slope_path = file.path(terrainOutputDir, "plotAndPixelGroupAreaDem_slope.tif"),
        flow_acc_path = file.path(terrainOutputDir, "plotAndPixelGroupAreaDem_flowAccum.tif"),
        final_twi_path = file.path(terrainOutputDir, "plotAndPixelGroupAreaDem_TWI.tif"),
        cachePath = getPaths()$cache,
        userTags = userTags
      ),
      cachePath = getPaths()$cache,
      userTags = c(userTags,  "plotAndPixelGroupAreaDem_TWI.tif")
    )
    whiteboxRasterSource(sim$TWIMap, "wbt_wetness_index", plotAndPixelGroupAreaDemPath)
  }
  
  ##############################################################################
  # Generate a downslope distance to water map from the MRDEM if it is not supplied
  ##############################################################################
  if ("DownslopeDistMap" %in% missingTerrain) {
    message("##############################################################################")   
    message("DownslopeDistMap not supplied.")
    sim$DownslopeDistMap <- Cache(
      generateDownslopeDistMap(
        dem = terrainCacheInput,
        dem_path = plotAndPixelGroupAreaDemPath,
        dem_breach_filled_path = file.path(terrainOutputDir, "plotAndPixelGroupAreaDem_breachFilledDep.tif"),
        bf_flow_acc_path = file.path(terrainOutputDir, "plotAndPixelGroupAreaDem_breachFilledFlowAccum.tif"),
        streams_path = file.path(terrainOutputDir, "plotAndPixelGroupAreaDem_streams.tif"),
        downslope_dist_path = file.path(terrainOutputDir, "plotAndPixelGroupAreaDem_downslopeDist.tif"),
        cachePath = getPaths()$cache,
        userTags = userTags
      ),
      cachePath = getPaths()$cache,
      userTags = c(userTags, "plotAndPixelGroupAreaDem_downslopeDist.tif")
    )
    whiteboxRasterSource(sim$DownslopeDistMap, "wbt_downslope_distance_to_stream", plotAndPixelGroupAreaDemPath)
  }
  
  ##############################################################################
  # Generate an aspect map from the MRDEM if it is not supplied
  ##############################################################################
  if ("AspectMap" %in% missingTerrain) {
    message("##############################################################################")   
    message("AspectMap not supplied.")   
    message("Computing AspectMap from MRDEMMap...")
    aspect_path <- file.path(terrainOutputDir, "plotAndPixelGroupAreaDem_aspect.tif")
    sim$AspectMap <- Cache(
      cacheableWhiteboxFct,
      cacheable_input = terrainCacheInput,
      fun_name = "wbt_aspect",
      dem = plotAndPixelGroupAreaDemPath,
      output = aspect_path,
      cachePath = getPaths()$cache,
      userTags = c(userTags, "plotAndPixelGroupAreaDem_aspect.tif")
    )
    whiteboxRasterSource(sim$AspectMap, "wbt_aspect", plotAndPixelGroupAreaDemPath)
    names(sim$AspectMap) <- "aspect"
  }
  
  ##############################################################################
  # Download, process and cache CANSIS soil data if it is not supplied
  #
  # https://sis.agr.gc.ca/cansis/nsdb/slc/index.html
  # https://sis.agr.gc.ca/cansis/nsdb/psm/index.html
  # https://www.nature.com/articles/s41597-025-05460-4
  # https://open.canada.ca/data/en/dataset/4d39c9f9-a85c-4bf2-b920-138fdd423384
  # https://agriculture.canada.ca/atlas/data_donnees/griddedSoilsCanada/supportdocument_documentdesupport/en/ISO_19131_Soil_Landscape_Grids_of_Canada_100m_%e2%80%93_Data_Product_Specifications.pdf
  # https://agriculture.canada.ca/atlas/data_donnees/griddedSoilsCanada/data_donnees/raster/Silt/
  #
  ##############################################################################
  CANSISMapToProcess <- c("Clay", "Sand", "Silt", "BD") # BD is bulk_density
  equivSoilGridsMaps <- c("clay", "sand", "silt", "bdod") # bdod is bulk_density

  neededSoils <- CANSISMapToProcess[paste0("WB_VBD_", CANSISMapToProcess, "Map") %in% requiredMaps]
  sapply(neededSoils, function(mapName){
    varMapName <- paste0("WB_VBD_", mapName, "Map") # e.g. WB_VBD_clayMap
    if (!suppliedElsewhere(varMapName, sim)){
      message("##############################################################################")   
      message(varMapName, " not supplied.")   
      
      # Assign NULL to dynamically assigned maps using their explicit names
      # so SpaDES stop complaining. 
      if (mapName == "Clay") {
        sim$WB_VBD_ClayMap <- NULL
      } else if (mapName == "Sand") {
        sim$WB_VBD_SandMap <- NULL
      } else if (mapName == "Silt") {
        sim$WB_VBD_SiltMap <- NULL
      } else if (mapName == "BD") {
        sim$WB_VBD_BDMap <- NULL
      }

      sim[[varMapName]] <- Cache(
        getAndPatchCANSISSoilMap(
          mapName = mapName,
          plotAndPixelGroupArea = plotAndPixelGroupArea,
          equivSoilGridsMaps = equivSoilGridsMaps,
          CANSISMapToProcess = CANSISMapToProcess,
          destinationPath = getPaths()$cache,
          cachePath = getPaths()$cache,
          userTags = userTags
        ),
        cachePath = getPaths()$cache,
        userTags = userTags
      )
    }
  })

  ##############################################################################
  # Download, process and cache ecoprovince if it is not supplied
  # https://www.epa.gov/eco-research/ecoregions-north-america
  ##############################################################################
  if ("EcoProvincesMap" %in% requiredMaps && !suppliedElsewhere("EcoProvincesMap", sim)) {
    message("##############################################################################")   
    message("EcoProvincesMap not supplied.")   
    message("Downloading and projecting raster NAs with SoilGrids values...")
    ecoProv <- Cache(
      prepInputs,
      url = extractURL("EcoProvincesMap", sim),
      targetFile = "NA_CEC_Eco_Level3.shp",
      destinationPath = getPaths()$cache,
      projectTo = plotAndPixelGroupAreaRast,
      cropTo = plotAndPixelGroupArea,
      writeTo = file.path(getPaths()$cache, "NA_CEC_Eco_Level3_postProcessed.shp"),
      fun = terra::vect,
      userTags = c(userTags, "NA_CEC_Eco_Level3_postProcessed.shp"),
      overwrite = TRUE
    )

    ecoProv <- ecoProv[, c("NA_L3NAME")]
    ecoProv$NA_L3NAME <- as.factor(ecoProv$NA_L3NAME)
    names(ecoProv)[names(ecoProv) == "NA_L3NAME"] <- "ecoprov"
    sim$EcoProvincesMap <- rasterize(ecoProv, plotAndPixelGroupAreaRast, field = "ecoprov")
    
    # Alternative dataset from Canada Open
    # # https://open.canada.ca/data/en/dataset/98fa7335-fbfe-4289-9a0e-d6bf3874b424
    # sim$EcoProvincesMap <- Cache(
    #   prepInputs,
    #   url = "https://agriculture.canada.ca/atlas/data_donnees/nationalEcologicalFramework/data_donnees/geoJSON/ep/nef_ca_ter_ecoprovince_v2_2.geojson",
    #   targetFile = "nef_ca_ter_ecoprovince_v2_2.geojson",
    #   destinationPath = getPaths()$cache,
    #   projectTo = plotAndPixelGroupAreaRast,
    #   cropTo = plotAndPixelGroupArea,
    #   writeTo = file.path(getPaths()$cache, paste0("nef_ca_ter_ecoprovince_v2_2_postProcessed.geojson")),
    #   fun = terra::vect
    # )
    # sim$EcoProvincesMap <- sim$EcoProvincesMap[, c("ECOPROVINCE_NAME_EN")]
    # sim$EcoProvincesMap$ECOPROVINCE_NAME_EN <- as.factor(sim$EcoProvincesMap$ECOPROVINCE_NAME_EN)
  }

  ##############################################################################
  # Fit a model of drainage based on :
  #
  #   - sim$plotPoints - Must contains the drainage, standtype, latitude, 
  #     longitude attributes.
  #     If plot data is not provided, use the default plot data points (covers 
  #     some part of Canada western boreal) to fit a default model. 
  #     If plot data is provided but standtype is not part of it, determine 
  #     standtype from sim$WB_HartJohnstoneForestClassesMap.
  #
  #   - sim$TWIMap
  #
  #   - Soil data (sim$WB_VBD_ClayMap, sim$WB_VBD_SandMap, sim$WB_VBD_SiltMap 
  #     and sim$WB_VBD_BDMap).
  #     This dataset contains many NA areas. Those areas are considered water or
  #     rock.
  #
  #   - sim$DownslopeDistMap
  #
  #   - sim$AspectMap
  #
  #   - sim$EcoProvincesMap
  #
  #   Prepared maps retain plot coverage until fitting; only prediction aligns
  #   them to the study-area forest grid.
  #
  ##############################################################################

  # Keep the full plot + study-area coverage until extraction/fitting succeeds.
  # If stand types require the first classification, fitting is deferred to 8.6.
  sim <- fitDrainageModelIfReady(sim, allowDefer = TRUE)
  if (!is.null(sim$WB_VegBasedDrainageModel))
    sim <- alignDrainagePredictionInputs(sim, baseRast)
  # ! ----- STOP EDITING ----- ! #
  return(invisible(sim))
}
