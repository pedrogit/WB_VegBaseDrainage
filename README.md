# WB_VegBasedDrainage

## Introduction

WB_VegBasedDrainage is a [SpaDES](https://spades.predictiveecology.org/) module complementing the [LandR](https://landr-manual.predictiveecology.org/) ecosystem of modules for forest biomass and succession simulation. It is part of an ensemble of modules that provide to LandR the statistical prediction of terrestrial lichen biomass from stand type, time-since fire, and terrestrial ecoprovince.

These modules are an implementatiom of [Greuel and Degré-Timmons et al (2021)](https://esajournals-onlinelibrary-wiley-com.acces.bibl.ulaval.ca/doi/full/10.1002/ecs2.3481), developed to support lichen biomass modelling for woodland caribou conservation in the Northwest Territories. The geographical area wherein the model may reasonably be applied should be assessed from Figure 2 of the cited paper. 

The components of the module ensemble are:

- [WB_HartJohnstoneForestClasses](https://github.com/pedrogit/WB_HartJohnstoneForestClasses) - Generates a map classifying LandR forested pixels to 6 (or 7) classes.
- [WB_VegBasedDrainage](https://github.com/pedrogit/WB_VegBasedDrainage) - This module. Generates a map of two drainage classes.
- [WB_NonForestedVegClasses](https://github.com/pedrogit/WB_NonForestedVegClasses) - Generates a map of land cover classes for areas LandR considers to be non-forested.
- [WB_LichenBiomass](https://github.com/pedrogit/WB_LichenBiomass) - Generates a wall-to-wall map of predicted lichen biomass density for forested and non-forested pixels.

These modules are derived from extensive empirical research in the northwest boreal of North America, as described in [Greuel and Degré-Timmons et al (2021)](https://esajournals-onlinelibrary-wiley-com.acces.bibl.ulaval.ca/doi/full/10.1002/ecs2.3481), Casheiro-Guilhem et. al (in prep.) and foundational papers by [Hart and Johnstone et al. (2018)](https://onlinelibrary.wiley.com/doi/abs/10.1111/gcb.14550).

## WB_VegBasedDrainage Module Overview

At each simulation step, WB_VegBasedDrainage creates a binary SpatRaster of drainage class for pixels that, according to LandR, are forested. The two drainage classes are:

| Class Code | Description |
|-----------|-------------|
| 1 | Poorly-drained |
| 2 | Well-drained |
| NA | Non-forested or missing predictor values |


The purpose of the WB_VegBasedDrainage module is to refine the vegetation classes produced by the WB_HartJohnstoneForestClasses module by considering drainage class. Among the broad forest stand classes produced by that module, only spruce is stratified by drainage class: the published Hart & Johnstone classes include well-drained and poorly drained spruce, here coded classes 6 and 7, respectively. The present is module is necessary because a) the lichen biomass models differ between spruce drainage classes; and b) drainage classes can not be determined from LandR. 

The drainage classification is predicted from a machine learning algorithm trained on a sample of drainage classes observed in the field, or from a supplied model. The model uses both static and dynamic explanatory variables. Static variables include Topographic Wetness Index (TWI), downslope distance, aspect, categorical ecoprovince and mapped soils attributes (clay, sand, silt, and bulk density). The only dynamic covariate is forest class as determined from LandR state by the WB_HartJohnstoneForestClasses module.

The interval follows the coupled core or classifier interval, falling back to 10 years when neither supplies one. At initialization and each shared simulation step, the coupled events run at the same time in this order:

1. At priority **8.5**, WB_HartJohnstoneForestClasses classifies the forest into classes 1–6 without drainage refinement.
2. At priority **8.6**, WB_VegBasedDrainage predicts drainage from that current forest map and the static covariates.
3. At priority **8.7**, the classifier refines spruce into well- or poorly-drained classes 6 and 7 using the current drainage map.

To avoid feeding the predicted drainage back into its own predictor, forest maps used for training extraction and prediction are converted locally to canonical `standtype` classes: 1–6 are `deci`, `mixed`, `conimix`, `jackpine`, `larch`, and `spruce`; class 7 is collapsed to 6. Only codes 1–7 and NA are accepted, and the input forest raster is not changed. Supplied plot stand types should likewise be drainage-independent.

WB_VegBasedDrainage is dynamic because it depends on forest classes produced by WB_HartJohnstoneForestClasses which is itself dynamic. As relative tree species' biomass change through time, the forest classification is updated, which in turn influences the predicted drainage classes.

### Authors and Citation

* Pierre Racine <pierre.racine@sbf.ulaval.ca> [aut, cre]
* Andres Caseiro Guilhem <andres.caseiro-guilhem.1@ulaval.ca> [aut]
* Steven G. Cumming <stevec.boreal@gmail.com> [aut]

Racine, P., Caseiro Guilhem, A., Cumming, S.G. (2026) *WB_VegBasedDrainage: A SpaDES module for drainage classification in western boreal forests of Canada.* SpaDES Module.


### Module Parameters

| Parameter | Class | Default | Description |
| --- | --- | --- | --- |
| WB_VegBasedDrainageTimeStep | numeric | `NA_real_` | Return interval in years. `NA` follows the core or classifier interval, or 10 if neither is available. An explicit finite positive interval must match the coupled interval. |
| searchDistInPixelNb | numeric | 1 | Search distance for non-NA values during plot extraction, in pixels (multiplied by mean raster resolution). |
| predictionWorkers | numeric | 1 | Positive integer worker count for prediction. 1 uses the main R process; larger values start and stop a worker cluster per prediction event. Extra workers may be slower because of startup and data transfer overhead. |
| MRDEMPurge | numeric | 7 | `prepInputs` purge option for MRDEM; the default forces a fresh approximately 80 GB download on every run. Use 0 to reuse a verified local copy in the cache. |
| MRDEMLocalOnly | logical | `FALSE` | When MRDEM preparation is needed, process only `cachePath/mrdem-30-dtm.tif` and bypass remote DEM access. Initialization stops if this file is missing. |

Local-only DEM processing is cached in `cachePath`, including the local source raster and processing arguments in the cache key. Cache lookup still fingerprints the approximately 80 GB source file, which can take several minutes even on a hit. Local-only applies to the DEM, not to other inputs: missing soil and ecoprovince data may still require network access. If all three terrain derivatives are supplied, MRDEM preparation is unnecessary. Currently, supplying `MRDEMMap` alone while requesting a missing derivative can fail because the DEM path used by derivative generation is only defined in the MRDEM preparation branch; supply the derivatives too or let the module prepare MRDEM.


### Expected Module Inputs

| Input Object | Class | Description |
| --- | --- | --- |
| WB_HartJohnstoneForestClassesMap | SpatRast | Forest classification map, supplied or produced by the loaded classifier; required at prediction. |
| pixelGroupMap | SpatRast | Optional initialization grid if the classifier has not yet produced its map. |
| rasterToMatch | SpatRast | Optional fallback initialization grid when neither forest map nor `pixelGroupMap` is available. |
| plotPoints | data.table | Plot data for training, with `drainage` and optionally `standtype`; see the runtime type caveat below. |
| MRDEMMap | SpatRast | Optional Canadian MRDEM or equivalent DEM. |
| TWIMap | SpatRast | Optional TWI; otherwise derived from MRDEM. |
| DownslopeDistMap | SpatRast | Optional downslope distance to water; otherwise derived from MRDEM. |
| AspectMap | SpatRast | Optional aspect; otherwise derived from MRDEM. |
| WB_VBD_ClayMap | SpatRast | Optional clay raster; otherwise prepared from provincial soils and SoilGrids. |
| WB_VBD_SandMap | SpatRast | Optional sand raster; otherwise prepared from provincial soils and SoilGrids. |
| WB_VBD_SiltMap | SpatRast | Optional silt raster; otherwise prepared from provincial soils and SoilGrids. |
| WB_VBD_BDMap | SpatRast | Optional bulk density raster; otherwise prepared from provincial soils and SoilGrids. |
| WB_VegBasedDrainageModel | Not specified | Optional fitted model compatible with the module's prediction columns. Its metadata class and description are empty. |
| EcoProvincesMap | SpatRaster | Optional categorical ecoprovince predictor; otherwise derived from CEC Level 3 ecoregions. |

The class column reflects the module metadata. Runtime raster validation requires single-layer `SpatRaster` objects. For initialization, the grid preference is forest map, `pixelGroupMap`, then `rasterToMatch`; without an existing forest map, a classifier provider must also be loaded.

Although metadata declares `plotPoints` as a `data.table`, the training path buffers it with `terra` and expects spatial points. The default CSV is converted to a projected `SpatVector` using its `Longitude` and `Latitude` columns; a supplied plain table is not automatically converted. Provide compatible spatial points with a `drainage` attribute and, optionally, drainage-independent `standtype`. If `standtype` is absent, it is extracted from the forest map, with fitting deferred until that map exists if necessary. Extra point attributes can become predictors because fitting uses `drainage ~ .` (only `X` and `plot` are removed); supply only appropriate model attributes.

If a model is supplied, fitting, default plot loading, and the 100 km plot-buffer coverage are skipped; plots are not required. Predictor preparation and a forest map at prediction are still required. Otherwise the default plot data are loaded if no plots are supplied, and fitting uses a random forest with a 70/30 training/test split. Prediction defaults to the main R process; set `params$WB_VegBasedDrainage$predictionWorkers` to a larger positive integer to enable parallel prediction. This setting does not control model training. Random-forest vote ties retain the model's existing random tie-breaking behaviour and can differ between worker counts.

#### Covariate sources

Missing soil layers are prepared from AAFC/CANSIS provincial 0–5 cm, 100 m soil grids. Jurisdictions intersecting the study/plot area plus a 10 km buffer are selected; CANSIS gaps are patched with SoilGrids `clay`, `sand`, `silt`, or `bdod` values. The SoilGrids source crop currently uses a fixed extent, so coverage outside it is limited. Missing `EcoProvincesMap` is rasterized from the CEC North American Level 3 `NA_L3NAME` field. Prediction alignment uses nearest-neighbour for ecoprovince and bilinear interpolation for the other static predictors.

### Module Outputs

| Output Object | Class | Description |
| --- | --- | --- |
| WB_VegBasedDrainageMap | SpatRast | Raster map classified into 2 drainage classes (1 = poorly-drained, 2 = well-drained). |

The fitted model is stored as `sim$WB_VegBasedDrainageModel` but is not declared as a module output.

### Code

The code is available here: https://github.com/pedrogit/WB_VegBasedDrainage

### Minimal Self Contained Workflow Example

Soon...



