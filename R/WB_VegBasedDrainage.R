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
    EcoProvincesMap 
){
  if (is.null(WB_VegBasedDrainageModel))
    stop("Drainage prediction requires a fitted WB_VegBasedDrainageModel.")
  newForestClassesMap <- canonicalDrainageForest(HJForestClassesMap)
  maps <- list(standtype = newForestClassesMap, twi = TWIMap,
    downslope_dist = DownslopeDistMap, aspect = AspectMap, clay = WB_VBD_ClayMap,
    sand = WB_VBD_SandMap, silt = WB_VBD_SiltMap, bd = WB_VBD_BDMap,
    ecoprov = EcoProvincesMap)
  for (nm in names(maps)) {
    validateDrainageRaster(maps[[nm]], nm)
    if (!terra::compareGeom(newForestClassesMap, maps[[nm]], stopOnError = FALSE))
      stop("Drainage predictor geometry does not match forest map: ", nm)
  }
  predictors <- do.call(c, unname(maps))
  # Model columns must not depend on the names carried by incoming rasters.
  names(predictors) <- names(maps)
  workers <- parallel::makeCluster(4L)
  on.exit(parallel::stopCluster(workers), add = TRUE)
  # Prediction workers need the same project packages as the main R session.
  parallel::clusterCall(workers, function(paths) .libPaths(paths), .libPaths())
  
  # Recompute the drainage map
  WB_VegBasedDrainageMap <- terra::predict(
    predictors, 
    WB_VegBasedDrainageModel, 
    na.rm = TRUE,
    cores = workers,
    cpkgs = c("caret", "randomForest")
  )
  
  # Convert to factor and add proper labels
  WB_VegBasedDrainageMap <- terra::as.factor(WB_VegBasedDrainageMap)
  levels(WB_VegBasedDrainageMap) <- data.frame(value = c(1, 2),
                                               class = c("poorly.drained", "well.drained"))
  
  # Assign it a name 
  names(WB_VegBasedDrainageMap) <- "drainage"
  return(WB_VegBasedDrainageMap)
}

validateDrainageRaster <- function(x, name) {
  if (!inherits(x, "SpatRaster") || terra::nlyr(x) != 1L)
    stop("Drainage requires one SpatRaster layer for ", name, ".")
  invisible(x)
}

canonicalDrainageForest <- function(x) {
  validateDrainageRaster(x, "WB_HartJohnstoneForestClassesMap")
  # Arithmetic makes a local numeric raster, without modifying caller categories.
  out <- x * 1
  codes <- terra::values(out, mat = FALSE)
  if (any(!is.na(codes) & !(codes %in% 1:7)))
    stop("Forest map must contain only class codes 1 through 7 or NA.")
  # Drainage-qualified spruce would feed the answer back into the predictors.
  out[out == 7L] <- 6L
  out <- terra::as.factor(out)
  levels(out) <- data.frame(value = 1:6,
    class = c("deci", "mixed", "conimix", "jackpine", "larch", "spruce"))
  names(out) <- "standtype"
  out
}

resolveDrainageInterval <- function(interval = NA_real_, coreInterval = NULL,
                                   classifierInterval = NULL) {
  valid <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0
  unspecified <- function(x) length(x) == 1L &&
    (is.numeric(x) || is.logical(x)) && is.na(x) && !is.nan(x)
  if (!is.null(coreInterval) && !valid(coreInterval))
    stop("Biomass_core successionTimestep must be finite and positive.")
  if (!is.null(classifierInterval)) {
    if (unspecified(classifierInterval))
      classifierInterval <- if (is.null(coreInterval)) 10 else coreInterval
    if (!valid(classifierInterval)) stop("Classifier interval must be finite and positive.")
    if (!is.null(coreInterval) && !isTRUE(all.equal(classifierInterval, coreInterval)))
      stop("Classifier interval must match Biomass_core successionTimestep.")
  }
  # Follow the coupled modules unless an explicit matching interval was supplied.
  target <- if (!is.null(coreInterval)) coreInterval else classifierInterval
  if (unspecified(interval)) interval <- if (is.null(target)) 10 else target
  if (!valid(interval)) stop("Drainage interval must be a single finite positive number (or NA).")
  if (!is.null(target) && !isTRUE(all.equal(as.numeric(interval), as.numeric(target))))
    stop("WB_VegBasedDrainageTimeStep must match the core/classifier interval.")
  interval
}

drainagePredictorMaps <- function() {
  c(twi = "TWIMap", downslope_dist = "DownslopeDistMap", aspect = "AspectMap",
    clay = "WB_VBD_ClayMap", sand = "WB_VBD_SandMap", silt = "WB_VBD_SiltMap",
    bd = "WB_VBD_BDMap", ecoprov = "EcoProvincesMap")
}

##############################################################################
# Function to read and clean the plot data used to fit the WB_VegBasedDrainageModel
##############################################################################
getAndcleanPlotData <- function(plotFile, crs) {
    plotDF <- read.csv(plotFile)

    # Purge standtype of drainage info
    if ("standtype" %in% names(plotDF)){
      plotDF$standtype <- sub("Poorly-drained ", "", plotDF$standtype)
      plotDF$standtype <- sub("Well-drained ", "", plotDF$standtype)
    }

    # Convert character columns to factor and fix values (factor names)
    plotDF[] <- lapply(plotDF, function(col){
    newCol <- col
      if (is.character(newCol)) {
        newCol <- factor(newCol)
        levels(newCol) <- make.names(levels(newCol))
      }
      newCol
    })

    # Reassign factors to match WB_HartJohnstone classification used in the 
    # WB_WB_HartJohnstoneClasse module
    labels = c("deci", "mixed", "conimix", "jackpine", "larch", "spruce", "nonforested")
    # levels = c(1L, 2L, 3L, 4L, 5L, 6L, 7L)
    new_codes <- c(3L, 1L, 2L, 4L, 5L, 7L, 6L)[as.integer(plotDF$standtype)]
    
    # Assign new codes and levels
    # plotDF$standtype <- factor(new_codes, levels = 1:7, labels = terra::levels(plotDF$standtype))
    plotDF$standtype <- factor(new_codes, levels = 1:7, labels = labels)
    
    # Convert the dataframe to a SpatVector object
    plotPoints <- vect(plotDF, geom = c("Longitude", "Latitude"), crs = "EPSG:4326")  # WGS84
    plotPoints <- project(plotPoints, crs)

    return(plotPoints)
  }

##############################################################################
# Define a wrapper function around whitebox functions to make their arguments
# and result cacheable
##############################################################################
cacheableWhiteboxFct <- function(fun_name, ...){
  dots <- list(...)
  dots["cacheable_input"] <- NULL
  # output <- dots$output
  # dots["output"] <- NULL
  # do.call(fun_name, output = output, dots)
  do.call(fun_name, dots)
  return (rast(dots$output))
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
){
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

  message("------------------------------------------------------------------------------")   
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
  
  message("------------------------------------------------------------------------------")   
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
  
  message("------------------------------------------------------------------------------")   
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
  return (TWIMap)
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
){
    message("Computing DownslopeDistMap (1/4) from MRDEMMap: Breaching depressions...")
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
    
    message("------------------------------------------------------------------------------")   
    message("Computing DownslopeDistMap (2/4) from MRDEMMap: Flow accumulation from breach filled...")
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
    
    message("------------------------------------------------------------------------------")   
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

    message("------------------------------------------------------------------------------")   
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
    return (downslopeDistMap)
}

##############################################################################
# Define a wrapper around gdalTranslate for this specific dataset so it's 
# output becomes cacheable
##############################################################################
cacheableGdalTranslateVRT <- function(mapName, destinationPath){
  baseURL="/vsicurl?max_retry=3&retry_delay=1&list_dir=no&url=https://files.isric.org/soilgrids/latest/data/"
  vrt_rast <- rast(paste0(baseURL, mapName, "/", mapName, "_0-5cm_mean.vrt"))
  cropped_rast <- crop(vrt_rast, ext(-13597717, -10879995, 5233135, 7513741))
  
  processedFilePath <- file.path(destinationPath, paste0('SoilGrids_', mapName, "_0-5cm_mean.tif"))
  writeRaster(cropped_rast, processedFilePath, overwrite = TRUE)
  
  return(rast(processedFilePath))
}

##############################################################################
# Download and patch CANSIS soil maps with SoilGrids data
##############################################################################
writeSoilGridsFloatInput <- function(from, filename) {
  # UInt32's maximum-value NoData code can leak into disk-backed reprojection.
  # Re-encode missing cells before any interpolation, not after it.
  terra::writeRaster(from, filename, datatype = "FLT4S", NAflag = -9999,
                     gdal = c("COMPRESS=LZW", "TILED=YES"), overwrite = FALSE)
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
){
  varMapName <- paste0("WB_VBD_", mapName, "Map") # e.g. WB_VBD_clayMap
  message("Downloading/cropping/reprojecting/resampling and masking ", varMapName, "...")

  baseURL = "https://sis.agr.gc.ca/cansis/nsdb/psm"
  nameEnd <- "_X0_5_cm_100m1980-2000v1"
  ext <- ".tif"

  fileName <- paste0(mapName, nameEnd, ext)
  rast <- Cache(
    prepInputs,
    url = paste0(baseURL, "/", mapName, "/", fileName),
    targetFile = fileName,
    destinationPath = destinationPath,
    fun = terra::rast,
    cropTo = plotAndPixelGroupArea,
    projectTo = plotAndPixelGroupAreaRast,
    maskTo = plotAndPixelGroupArea,
    writeTo = paste0("CANSIS_", mapName, nameEnd, "_postProcessed", ext),
    method = "bilinear",
    cachePath = cachePath,
    userTags = c(userTags, paste0("CANSIS_", mapName, nameEnd, "_postProcessed", ext)),
    overwrite = TRUE
  )
  
  # Ensure the raster variable has the right name
  names(rast) <- tolower(mapName)

  #-------------------------------------------------------------------------------
  # Download, process and cache SoilGrids soil data to patch CANSIS one
  # https://www.isric.org/explore/soilgrids
  # https://files.isric.org/soilgrids/latest/data/
  SGMapName <- equivSoilGridsMaps[[which(CANSISMapToProcess == mapName)]]
  message("------------------------------------------------------------------------------")   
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
    filename = file.path(destinationPath,
      paste0("SoilGrids_", SGMapName, "_0-5cm_mean_native_float32.tif")),
    cachePath = cachePath,
    userTags = c(userTags, paste0("SoilGrids_", SGMapName, "_native_float32"))
  )

  message("------------------------------------------------------------------------------")   
  message("Cropping/reprojecting/resampling and masking SoilGrids ", SGMapName, "...") 
  patchRast <- Cache(
    postProcess,
    sgrast,
    cropTo = plotAndPixelGroupArea,
    projectTo = plotAndPixelGroupAreaRast,
    maskTo = plotAndPixelGroupArea,
    writeTo = file.path(destinationPath, paste0("SoilGrids_", SGMapName, "_0-5cm_mean_postProcessed_float32.tif")),
    method = "bilinear",
    datatype = "FLT4S",
    NAflag = -9999,
    cachePath = cachePath,
    userTags = c(userTags, paste0('SoilGrids_0-5cm_mean_', SGMapName, "_postProcessed.tif")),
    overwrite = FALSE
  )
  
  message("------------------------------------------------------------------------------")   
  message("Patching CANSIS soil ", mapName, " raster NAs with SoilGrids values...")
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
extractDrainagePredictors <- function(plotPoints, covariateMapList, pixelDist = 0) {
  predictorNames <- names(covariateMapList)
  if (is.null(predictorNames) || anyNA(predictorNames) ||
      any(!nzchar(predictorNames)) || anyDuplicated(predictorNames))
    stop("Covariate maps must have unique, nonempty predictor names.")
  for (predictor in predictorNames) {
    raster <- covariateMapList[[predictor]]
    if (is.null(raster) || terra::nlyr(raster) != 1L)
      stop("Expected one raster layer for predictor: ", predictor)
    # File-backed layer names are not part of the model's predictor schema.
    names(raster) <- predictor
    extracted <- terra::extract(raster, plotPoints, method = "bilinear",
      search_radius = pixelDist * mean(terra::res(raster)), ID = FALSE)
    if (!predictor %in% names(extracted) || nrow(extracted) != nrow(plotPoints))
      stop("Unexpected extraction result for predictor: ", predictor)
    # Keep only the measurement, not optional distance/cell diagnostic columns.
    plotPoints[[predictor]] <- extracted[[predictor]]
  }
  plotPoints
}

fit_WB_VegBasedDrainageModel <- function(
  plotPoints,
  covariateMapList,
  pixelDist = 0
){
  nbPlotPoints <- nrow(plotPoints)
  message("Fitting a model using the plot points provided in the data folder (n=", nbPlotPoints, "), soil (clay, silt, ")
  message("sand and bulked density), aspect, downslope distance to water, ecoprovince and TWI maps...")
  message("------------------------------------------------------------------------------")   
  plotPoints <- extractDrainagePredictors(plotPoints, covariateMapList, pixelDist)
  message("------------------------------------------------------------------------------")   

  # Keep rows where specified columns are not NA
  modelData <- as.data.frame(plotPoints)
  varToKeep <- names(covariateMapList)
  if ("drainage" %in% names(plotPoints)){
    varToKeep <- c(varToKeep, "drainage")
  }
  keeps <- complete.cases(modelData[, varToKeep])
  modelData <- modelData[keeps, ]
  
  if (nrow(modelData) < nbPlotPoints){
    message("------------------------------------------------------------------------------")   
    message("WARNING: Removed ", nbPlotPoints - nrow(modelData), " plot points where ")
    message("covariates could not be extracted. n went from ", nbPlotPoints)
    message(" to ", nrow(modelData), ". To fix this, make sure plot points fall ")
    message("into soil and sim$WB_HartJohnstoneForestClassesMap combined extents ")
    message("and into pixels having values (not NA) or increase the value of the ")
    message("\"searchDistInPixelNb\" parameter...")
    message("Point removed (", paste(as.character(modelData[!keeps, "plot"]), collapse = ", "), 
            ") were saved to a shapefile in the output folder (plotPointsEliminated.shp)")
    message("------------------------------------------------------------------------------")   
    writeVector(plotPoints[!keeps, ], file.path(getPaths()$output, "plotPointsRemoved.shp"), overwrite = TRUE)
  }
  
  # Remove the "X" and the "plot" columns
  modelData <- modelData[, !(names(modelData) %in% c("X", "plot"))]
  
  # Convert the standtype from factor to numeric so the model recognize the standtype raster values
  #modelData$standtype <- as.integer(modelData$standtype)
  
  # Split the plot data into training and test data
  set.seed(1990)
  inTraining <- caret::createDataPartition(modelData$drainage, p = 0.7, list = FALSE)
  trainSet <- modelData[inTraining, ]
  testSet <- modelData[-inTraining, ]
  message("Plot points (n=", nrow(modelData), ") were split between training (n=", 
          nrow(trainSet), ") and test (n=", nrow(testSet), ")...")
  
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

  message("------------------------------------------------------------------------------")   
  print(confusionMatrix(predict(drainageModel, testSet), testSet$drainage))

  message("------------------------------------------------------------------------------")   
  print(varImp(drainageModel))
  return(drainageModel)
}

