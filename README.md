# `WB_VegBasedDrainage`

## Introduction

`WB_VegBasedDrainage` is a [SpaDES](https://spades.predictiveecology.org/) module complementing the [`LandR`](https://landr-manual.predictiveecology.org/) ecosystem of modules for forest biomass and succession simulation. It is part of an ensemble of modules that provide to `LandR` the statistical prediction of terrestrial lichen biomass from stand type, time-since fire, and terrestrial ecoprovince.

These modules are an implementatiom of [Greuel and Degré-Timmons et al (2021)](https://esajournals-onlinelibrary-wiley-com.acces.bibl.ulaval.ca/doi/full/10.1002/ecs2.3481), developed to support lichen biomass modelling for woodland caribou conservation in the Northwest Territories. The geographical area wherein the model may reasonably be applied should be assessed from Figure 2 of the cited paper. 

The components of the module ensemble are:

- [`WB_HartJohnstoneForestClasses`](https://github.com/pedrogit/WB_HartJohnstoneForestClasses) - Generates a map classifying `LandR` forested pixels to 6 (or 7) classes.
- [`WB_VegBasedDrainage`](https://github.com/pedrogit/WB_VegBasedDrainage) - This module. Generates a map of two drainage classes.
- [`WB_NonForestedVegClasses`](https://github.com/pedrogit/WB_NonForestedVegClasses) - Generates a map of land cover classes for areas `LandR` considers to be non-forested.
- [`WB_LichenBiomass`](https://github.com/pedrogit/WB_LichenBiomass) - Generates a wall-to-wall map of predicted lichen biomass density for forested and non-forested pixels.

These modules are derived from extensive empirical research in the northwest boreal of North America, as described in [Greuel and Degré-Timmons et al (2021)](https://esajournals-onlinelibrary-wiley-com.acces.bibl.ulaval.ca/doi/full/10.1002/ecs2.3481), Casheiro-Guilhem et. al (in prep.) and foundational papers by [Hart and Johnstone et al. (2018)](https://onlinelibrary.wiley.com/doi/abs/10.1111/gcb.14550).

## `WB_VegBasedDrainage` Module Overview

At each simulation step, `WB_VegBasedDrainage` creates a binary `SpatRaster` of drainage class for pixels that, according to `LandR`, are forested. The two drainage classes are:

| Class Code | Description |
|-----------|-------------|
| `1` | Poorly-drained |
| `2` | Well-drained |
| `NA` | Non-forested or missing predictor values |


The purpose of the `WB_VegBasedDrainage` module is to refine the vegetation classes produced by the `WB_HartJohnstoneForestClasses` module by considering drainage class. Among the broad forest stand classes produced by that module, only spruce is stratified by drainage class: the published Hart & Johnstone classes include well-drained and poorly drained spruce, here coded classes 6 and 7, respectively. The present is module is necessary because a) the lichen biomass models differ between spruce drainage classes; and b) drainage classes can not be determined from LandR. 

The drainage classification is predicted from a machine learning algorithm trained on a sample of drainage classes observed in the field, or from a supplied model. The model uses both static and dynamic explanatory variables. Static variables include Topographic Wetness Index (TWI), downslope distance, aspect, categorical ecoprovince and mapped soils attributes (clay, sand, silt, and bulk density). The only dynamic covariate is forest class as determined from `LandR` state by the `WB_HartJohnstoneForestClasses` module.

The interval follows the coupled core or classifier interval, falling back to 10 years when neither supplies one. At initialization and each shared simulation step, the coupled events run at the same time in this order:

1. At priority **8.5**, `WB_HartJohnstoneForestClasses` classifies the forest into classes 1–6 without drainage refinement.
2. At priority **8.6**, `WB_VegBasedDrainage` predicts drainage from that current forest map and the static covariates.
3. At priority **8.7**, the classifier refines spruce into well- or poorly-drained classes 6 and 7 using the current drainage map.

To avoid feeding the predicted drainage back into its own predictor, forest maps used for training extraction and prediction are converted locally to canonical `standtype` classes: 1–6 are `deci`, `mixed`, `conimix`, `jackpine`, `larch`, and `spruce`; class 7 is collapsed to 6. Only codes 1–7 and `NA` are accepted, and the input forest raster is not changed. Supplied plot stand types should likewise be drainage-independent.

A supplied `caret` or `randomForest` classifier is checked for its required raster columns. The module prepares and aligns only those layers; for example, a model using only `twi` does not need soils, aspect, downslope distance, or ecoprovince. The forest raster still supplies the prediction grid and mask, even if `standtype` is not a predictor. A required layer that is unavailable at prediction, an unsupported model column, an unexpected category in a populated cell, or an infinite predictor value produces a named error. Missing cells remain unpredicted. When fitting a new model, the module still prepares the default training covariates.

`WB_VegBasedDrainage` is dynamic because it depends on forest classes produced by `WB_HartJohnstoneForestClasses` which is itself dynamic. As relative tree species' biomass change through time, the forest classification is updated, which in turn influences the predicted drainage classes.

### Authors and Citation

* Pierre Racine <pierre.racine@sbf.ulaval.ca> [aut, cre]
* Andres Caseiro Guilhem <andres.caseiro-guilhem.1@ulaval.ca> [aut]
* Steven G. Cumming <stevec.boreal@gmail.com> [aut]

Racine, P., Caseiro Guilhem, A., Cumming, S.G. (2026) *WB_VegBasedDrainage: A SpaDES module for drainage classification in western boreal forests of Canada.* SpaDES Module.


### Module Parameters

| Parameter | Class | Default | Description |
| --- | --- | --- | --- |
| `WB_VegBasedDrainageTimeStep` | `numeric` | `NA_real_` | Return interval in years. `NA` follows the core or classifier interval, or 10 if neither is available. An explicit finite positive interval must match the coupled interval. |
| `searchDistInPixelNb` | `numeric` | `1` | Maximum center-to-center distance in native pixels when substituting a missing cell. Set to `0` to disable substitutions. |
| `validationBlockKm` | `numeric` | `50` | Positive side length in kilometres of the square blocks used for spatial validation. Applies only to new fits. |
| `predictionWorkers` | `numeric` | `1` | Positive integer worker count for prediction. `1` uses the main R process; larger values start and stop a worker cluster per prediction event. Extra workers may be slower because of startup and data transfer overhead. |
| `outputDrainageDiagnostics` | `logical` | `FALSE` | Add class-score and classification-ambiguity maps at each drainage update. The class map is unchanged. |
| `MRDEMMode` | `character` | `"reuse"` | DEM source and verification policy: `"refresh"`, `"reuse"`, `"localOnly"`, `"localVerify"` or `"localTrusted"`. See below. |
| `MRDEMBufferCells` | `numeric` | `50` | Nonnegative whole initialization-grid cells added to each side of the study rectangle when cropping MRDEM for missing required terrain predictors. |
| `reuseSavedModel` | `logical` | `FALSE` | Use the shared model in the SpaDES input directory. Fit and save there only if the file is absent. |
| `drainageModelInputPath` | `character` | `""` | Load an existing model RDS with training provenance instead of fitting. |
| `drainageModelOutputPath` | `character` | `""` | Save the model fitted by this run to a new RDS in an existing directory. |

#### MRDEM source and verification modes

`MRDEMMode` makes the trade-off between **remote access, source verification, and repeated-run cost** explicit. The national Medium Resolution Digital Elevation Model (MRDEM) is large, and both downloading it and reading it to calculate a checksum can take substantial time—even when the prepared terrain data are already cached. Different workflows need different policies: initial setup may allow remote access, an offline run needs a local source, and repeated runs with a protected, unchanged source may reasonably reuse an earlier checksum.

One mode parameter keeps these choices together rather than requiring users to coordinate several switches. The default, `reuse`, allows ordinary remote-enabled preparation without deliberately purging existing downloads; it does not assume that a local source has been protected against changes. The faster `localTrusted` policy is therefore an explicit opt-in, not the default.

The modes below move from **requesting fresh data toward greater reuse of existing data and previously verified information**. This is a practical ordering, not a strict safety scale: source selection and verification are separate decisions.

The **checksum** is a short identifying code calculated from a file's contents to detect changes. Calculating a full-file checksum requires reading the whole file—approximately **84 GB (78 GiB)** for the national DEM used in testing. Reusing a previously calculated checksum avoids that repeated read. A registered checksum detects changes relative to the registered contents; it does not establish that the initial download is authentic, complete, or scientifically suitable.

**DEM preparation** includes obtaining the elevation data if needed, cropping it to the required area, and masking areas outside that coverage. Terrain calculations for wetness, downslope distance, and aspect use the native DEM grid, not the initialization grid. A matching cached result allows DEM preparation to be skipped.

| Mode | When to use it |
| --- | --- |
| `refresh` | Use this mode if you want to **request a fresh DEM download** when remote preparation runs and don't want to deliberately reuse the existing download. This sets `prepInputs()` `purge` to `7`, but a matching outer cache hit can skip that call, and preparation may read the remote raster directly. It does not guarantee a new full-file download on every run. |
| `reuse` **(default)** | Use this mode if you want to **allow existing downloads to be reused** and don't want to force another download. Remote DEM access is still allowed: DEM preparation may read the remote raster directly or download missing data. |
| `localOnly` | Use this mode if you want to **use only your local DEM with ordinary cache checking** and don't want any remote DEM access or a fixed registered-source requirement. Cache checking reads the source to calculate its checksum under the standard full-file settings used here. Changed local contents are accepted; DEM preparation runs again if no matching cached result exists. Stop if the local file is missing. |
| `localVerify` | Use this mode if you want to **recalculate and verify your local DEM's registered SHA-256 checksum whenever the module enters DEM preparation** and don't want changed contents accepted or any remote DEM access. Register the checksum on first use; stop on subsequent mismatches. The full verification happens before looking up the prepared DEM in the cache. Stop if the local file is missing. |
| `localTrusted` | Use this mode if you want **faster repeated runs with a local DEM you guarantee will remain unchanged** and don't want to read the entire source merely to check the cache. Register its SHA-256 checksum on first use, then reuse it while file metadata matches. Metadata changes trigger full verification; checksum mismatches stop execution. Changes that preserve the checked metadata can go undetected. A cache miss still requires reading source data to prepare the DEM. Stop if the local file is missing. |

All modes still use **`reproducible::Cache()`** to store and retrieve prepared results; choosing a mode does not turn caching off. In the `localOnly` path, ordinary source checking under the standard full-file checksum settings used here took **208 seconds** in one measured run. This is an example, not a guaranteed runtime. `localTrusted` reduces that checking cost by supplying a previously verified checksum; it does not replace caching. Initial registration and `localVerify` still read the complete source. Registered modes also include spatial preparation arguments and processing-software information in the cache dependencies, so an unchanged source alone does not guarantee a cache hit. The module does not enable a global quick-checksum option; `localOnly` follows the active reproducible cache settings rather than enforcing the registered modes' explicit SHA-256 procedure.

For all three local modes, the source must already exist at `cachePath/mrdem-30-dtm.tif`, where `cachePath` is the module's cache directory; there is no remote fallback. Only `localVerify` and `localTrusted` use the registration file `mrdem-30-dtm.tif.sha256.rds` beside it. Metadata checks compare the normalized path, size, modification time and creation/change time. For `localTrusted`, keep the source unchanged through **all hard-linked paths** and protect its checksum record. The mode does not automatically make the file read-only. Do not replace the source during a run. In registered modes, preserve the record and investigate a mismatch rather than deleting it to accept new contents; register an intentional replacement in a new path/cache directory. Unreadable or invalid checksum records and existing registration locks stop registered-mode execution. Use `localVerify` for a full recheck, or `localOnly` if changed local data should be accepted without a registration check.

Set, for example, `params$WB_VegBasedDrainage$MRDEMMode <- "localTrusted"`. This parameter replaces `MRDEMPurge`, `MRDEMLocalOnly`, `MRDEMImmutableSource` and `MRDEMReverify`; remove those old settings from run configurations. Internally, `refresh` requests `prepInputs()` purge 7 and `reuse` uses purge 0. Local modes prohibit remote access to the DEM—not downloads of other inputs.

The selected mode is validated during input setup, but its source acquisition and registration checks apply only when the `MRDEMMap` input variable is absent and at least one terrain derivative is missing. If all three derivatives are supplied, no DEM preparation or checksum verification is performed—even with `localVerify`.

When `MRDEMMap` is supplied and a derivative is missing, the module writes a candidate GeoTIFF and computes its SHA-256 checksum. It retains one copy at `cachePath/suppliedMRDEM/<checksum>/dem.tif` and removes the temporary candidate. Terrain outputs for that DEM are stored in the same checksum-specific directory, and `reproducible::Cache()` uses the checksum and stable paths for derivative reuse. Changing elevations changes the checksum and invalidates derivative reuse without overwriting outputs for the previous DEM. Even on a derivative cache hit, staging still writes and checks the candidate. This is separate from the `MRDEMMode` parameter and does not download, register, modify, or reproject the supplied DEM. Use a DEM whose coverage, grid and units are suitable for terrain processing.


**In brief:** If you supply all three terrain maps, the module leaves the DEM alone. If a map is missing, it uses your DEM if you supplied one; otherwise, it gets MRDEM according to the `MRDEMMode` parameter. With a supplied DEM, the module reuses cached terrain maps when the DEM is unchanged and recalculates the missing maps when it changes.

#### MRDEM study-area buffer

The `MRDEMBufferCells` parameter defaults to 50 initialization-grid cells on each side of the study rectangle: at 240 m resolution, that is 12 km per side. The module uses the x and y cell sizes separately and requires a projected initialization grid with known linear units for a positive buffer. It uses the forest-class map as the initialization grid when available, otherwise `pixelGroupMap`, then `rasterToMatch`.

The module expands the rectangle **before** combining it with any existing 100 km training-plot buffers. This changes only the crop and mask used when the module prepares MRDEM for missing required terrain predictors, in any source mode. It does not change the training-plot buffers, soil or ecoprovince coverage, supplied DEMs or terrain predictors, or the prediction grid. Set `params$WB_VegBasedDrainage$MRDEMBufferCells <- 0` to keep the original crop, mask, and cache paths. A positive buffer uses a separate `cachePath/nativeMRDEM/buffer-<cells>-cells/<crop-key>/` directory for the prepared DEM and terrain outputs, while keeping the source and its checksum registration in the same location. Changing the buffer or crop geometry can require preparing the DEM and terrain outputs again.

### Expected Module Inputs

| Input Object | Class | Description |
| --- | --- | --- |
| `WB_HartJohnstoneForestClassesMap` | `SpatRast` | Forest classification map, supplied or produced by the loaded classifier; required at prediction. |
| `pixelGroupMap` | `SpatRast` | Optional initialization grid if the classifier has not yet produced its map. |
| `rasterToMatch` | `SpatRast` | Optional fallback initialization grid when neither forest map nor `pixelGroupMap` is available. |
| `plotPoints` | `data.table` | Plot data for training, with `drainage` and optionally `standtype`; see the runtime type caveat below. |
| `MRDEMMap` | `SpatRast` | Optional Canadian MRDEM or equivalent DEM. |
| `TWIMap` | `SpatRast` | Optional TWI; otherwise derived from MRDEM. |
| `DownslopeDistMap` | `SpatRast` | Optional downslope distance to water; otherwise derived from MRDEM. |
| `AspectMap` | `SpatRast` | Optional aspect; otherwise derived from MRDEM. |
| `WB_VBD_ClayMap` | `SpatRast` | Optional clay raster; otherwise prepared from provincial soils and SoilGrids. |
| `WB_VBD_SandMap` | `SpatRast` | Optional sand raster; otherwise prepared from provincial soils and SoilGrids. |
| `WB_VBD_SiltMap` | `SpatRast` | Optional silt raster; otherwise prepared from provincial soils and SoilGrids. |
| `WB_VBD_BDMap` | `SpatRast` | Optional bulk density raster; otherwise prepared from provincial soils and SoilGrids. |
| `WB_VegBasedDrainageModel` | `caret` `train` or `randomForest` | Optional fitted classifier. Do not combine with `reuseSavedModel = TRUE` or either explicit model path. |
| `EcoProvincesMap` | `SpatRaster` | Optional categorical ecoprovince predictor; otherwise derived from CEC Level 3 ecoregions. |

The class column reflects the module metadata. Runtime raster validation requires single-layer `SpatRaster` objects. For initialization, the grid preference is forest map, `pixelGroupMap`, then `rasterToMatch`; without an existing forest map, a classifier provider must also be loaded.

Although metadata declares `plotPoints` as a `data.table`, the training path buffers it with `terra` and expects spatial points. The default CSV is converted to a projected `SpatVector` using its `Longitude` and `Latitude` columns; a supplied plain table is not automatically converted. Provide spatial points with a defined CRS, a `drainage` attribute and, optionally, drainage-independent `standtype`. If `standtype` is absent, it is extracted from the forest map, with fitting deferred until that map exists if necessary. Plot IDs and other extra point attributes are not fitted as predictors.

If a model is supplied, fitting, default plot loading, and the 100 km plot-buffer coverage are skipped; plots are not required. Predictor preparation and a forest map at prediction are still required. Prediction defaults to the main R process; set `params$WB_VegBasedDrainage$predictionWorkers` to a larger positive integer to enable parallel prediction. This setting does not control model training. Random-forest vote ties retain the model's existing random tie-breaking behaviour and can differ between worker counts.

#### Training data and spatial validation

When reading the bundled `data/plotData.csv` file, the module strips drainage prefixes from stand types and matches them by label, not by category order. Missing stand types remain missing; unrecognized labels stop training and are named in the error.

Fitting uses its own fixed seed for the split, tuning folds, and random forest. When fitting returns or stops with an error, the module restores the caller's R seed and generator settings, preserving the random stream used by forest succession under R's default generator settings.

**Training.** The module projects plot locations to each prepared predictor map's own grid rather than resampling the maps to the simulation grid first. It interpolates numeric values where the containing cell has data, and reads category labels without interpolation. If the containing cell is missing, it looks for a valid nearby cell within the `searchDistInPixelNb` limit; it does not search for plots outside the raster. The fit reports substitutions and remaining missing values by predictor. Its training record identifies the affected input rows and records the distance in pixels between cells and in metres from the plot to the replacement cell center. Plots missing a predictor or drainage label are excluded, counted, and written to `plotPointsRemoved.shp`.

**Validation.** The module checks predictions against the recorded drainage class (`poorly-drained` or `well-drained`) in the bundled `data/plotData.csv` file or supplied `plotPoints` input. It groups complete plots into square blocks on the Canada Atlas Lambert grid and holds out a contiguous group of blocks, aiming for about 30% of each class. The split needs at least five training and two test plots per class. Tuning uses only the training partition and keeps whole blocks together when feasible. The training record reports the holdout and tuning methods separately, including why either needed a random fallback. A random holdout does not test geographic transfer. There is no buffer between blocks, so some plots on opposite sides of a boundary may still be close together.

The extraction changes can affect the fitted model. The held-out scores measure performance on the tested areas; they are not used to tune or refit the model. No new data inputs are required. The simulation schedule is unchanged, and prediction rasters are still aligned to the forest grid separately.

#### Save and reuse a model in forward runs

Saving a fitted drainage model lets you compare forward scenarios, such as two forest succession scenarios, using the same drainage classifier. Each run still predicts drainage from its own simulated forest maps and other predictors, but differences in the resulting drainage maps cannot come from refitting the classifier. Reuse also skips model fitting and training-plot preparation; each run still needs its prediction rasters.

The saved training record lets you check which inputs and settings produced the model and catches some incompatible inputs. For example, a downslope-distance raster declared in kilometres is rejected if the model was trained using metres. If either raster has no declared units, that check is unavailable.

**For routine runs that share one fit**, set the `reuseSavedModel` parameter before calling `simInit()`:

```r
params$WB_VegBasedDrainage$reuseSavedModel <- TRUE
```

This uses one file for both saving and loading: `WB_VegBasedDrainageModel.rds` directly in the SpaDES `inputPath` directory (for example, `inputs/WB_VegBasedDrainageModel.rds` if you set `paths$inputPath` to `inputs`). Use the same project-specific input directory across runs that should share a fit. The file is not stored in a per-run output directory or in the cache. The input directory must exist and be writable when saving a new fit.

- **First run, file absent:** The module fits using the configured training inputs and saves the result. If fitting needs the first forest classification, it waits as usual and saves once the fit is ready.
- **Later runs, file present:** The module loads the saved fit instead of training. Changing the training plots or extraction settings does not refresh it. An unreadable or incompatible model stops the run; it is not silently replaced.
- **To retrain deliberately:** Archive the shared RDS under a different name, then run again with the `reuseSavedModel` parameter enabled. To keep the current shared fit in place and save an alternative, use an explicit output path instead.

**For named or alternative fits**, leave the boolean off and use an explicit path. This is useful when comparing different fitted classifiers, sharing a model with another project, or recording exactly which file a run used:

| Setting | What the module does |
| --- | --- |
| `drainageModelOutputPath` only | Fit and save to a new file in an existing directory. Do not overwrite an existing file. |
| `drainageModelInputPath` only | Load that exact RDS. If the file is absent, stop rather than fitting a new model. |
| Neither path, boolean off | Fit as usual without writing a model RDS, unless a fitted `WB_VegBasedDrainageModel` input is supplied. This is the default. |

Choose only one option: automatic reuse, one explicit path, or a supplied fitted model object. The module stops if options are combined. With automatic reuse, the module chooses whether to read or write the same file based on whether it exists. The two explicit paths request separate actions—load an existing fit or save a newly trained fit—so setting both is not the same as automatic reuse.

For example, with an existing `models` directory:

```r
# Training run: set before simInit().
params$WB_VegBasedDrainage$drainageModelOutputPath <- "models/drainage.rds"

# Later run: load the fitted model instead of training again.
params$WB_VegBasedDrainage$drainageModelOutputPath <- NULL
params$WB_VegBasedDrainage$drainageModelInputPath <- "models/drainage.rds"
```

The RDS contains the fitted classifier and its versioned `drainageProvenance` attribute. Inspect it with `attr(readRDS("models/drainage.rds"), "drainageProvenance")`. It records the fitted predictor columns and categorical labels, declared raster value units, response class order, raster source names when available, SHA-256 checksums of the input plots and extracted train/test tables, row counts, extraction diagnostics, search radius, seed and RNG kind, and R and package versions. It also includes the validation split and block assignments, tuning results, and the held-out confusion matrix. Older fits keep their original diagnostics and can still be reused. The checksums identify the recorded inputs; they do not verify new prediction rasters against training files.

Loading an absent, unreadable, or incompatible RDS stops the run rather than refitting. When both the training raster and the prediction raster declare value units, their labels must match (for example, `"m"` and `"km"` conflict). Set the raster's `terra::units()` metadata when the units are known. Missing units remain unchecked; the module neither infers them from the CRS nor converts values. The observed category checks still apply. Use only trusted RDS files. For an older model saved without provenance, keep using the `WB_VegBasedDrainageModel` input variable; provenance-based checks are unavailable. Existing output files are not overwritten.

#### Covariate sources

Missing soil layers are prepared from AAFC/CANSIS provincial 0–5 cm, 100 m soil grids. Jurisdictions intersecting the study/plot area plus a 10 km buffer are selected. CANSIS gaps are patched with SoilGrids `clay`, `sand`, `silt`, or `bdod` values aligned to the CANSIS grid. The SoilGrids source crop currently uses a fixed extent, so coverage outside it is limited. Terrain derivatives are generated on the prepared DEM grid. When not supplied, the `EcoProvincesMap` input is created by rasterizing the CEC North American Level 3 `NA_L3NAME` field; it has no original raster grid. Prediction alignment uses nearest-neighbour for categorical layers and bilinear interpolation for numeric layers.

### Module Outputs

**Whitebox terrain outputs.** Each tool must produce a fresh, readable single-layer raster on the input grid. A failed operation does not accept or replace a previous raster at the requested destination. Downstream Whitebox stages use the verified source returned by the cache, which can differ from the requested destination. If that source is missing, unreadable, or on the wrong grid, the module stops; restore it or use a new cache directory to regenerate terrain. These checks do not scan every raster value or verify a checksum on every cache hit. Supplied terrain rasters still bypass Whitebox preparation.

| Output Object | Class | Description |
| --- | --- | --- |
| `WB_VegBasedDrainageMap` | `SpatRast` | Raster map classified into `2` drainage classes (`1` = poorly-drained, `2` = well-drained). |
| `WB_VegBasedDrainageProbabilityMap` | `SpatRaster` | Optional two-layer map of model class scores: `poorly.drained` and `well.drained`. |
| `WB_VegBasedDrainageAmbiguityMap` | `SpatRaster` | Optional single-layer map of `1 - abs(poorly.drained - well.drained)`. A value near 1 means the class scores are close; 0 means all support is for one class. |

To enable both diagnostic maps without changing inputs or downstream behavior, set
`params$WB_VegBasedDrainage$outputDrainageDiagnostics <- TRUE` before `simInit()`.
The maps share the drainage class grid and missing-cell mask. The extra prediction
pass requires a classifier that returns both named class scores. The maps are
simulation objects, not automatically exported files. Ambiguity is not a
calibrated error probability, an extrapolation flag, or a measure of lichen
biomass uncertainty.

The fitted model is stored as `sim$WB_VegBasedDrainageModel` but is not declared as a module output.

### Code

The code is available here: https://github.com/pedrogit/WB_VegBasedDrainage

### Minimal Self Contained Workflow Example

Soon...



