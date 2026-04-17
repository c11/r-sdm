# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

R package **`rsdm`** for species distribution modeling (SDM) targeting ecologists. The package covers the full workflow from Google Earth Engine (GEE) imagery acquisition through Maxent modeling and landscape metric analysis.

## Planned Workflow

1. User specifies study area
2. Download corrected Landsat or Sentinel imagery (default: medoid composite over a user-specified time window) via GEE
3. Extract spectral values at user-specified presence locations
4. Extract random background spectral values
5. Run Maxent model: presence/background ~ reflectance
6. Run very simple landscape metrics, suggest: focal patch size (with ROC threshold), patch number, habitat amount, edge density (habitat: non-habitat). Landscape radii at the discretion of the user.
7. Run glm with:  presence/abs ~ patch size * habitat amount + patch number + edge density (but parameterization up to user).

## Development Environment

Use `renv` for dependency management:

```r
renv::restore()   # install dependencies from renv.lock
renv::snapshot()  # update renv.lock after adding packages
```

## Common Commands

```r
devtools::document()  # regenerate NAMESPACE and man/ from roxygen2 tags
devtools::check()     # full R CMD check (run before any commit)
devtools::test()      # run all tests
testthat::test_file("tests/testthat/test-sdm_area.R")  # single test file
devtools::install()   # install locally
```

Install from GitHub (once published):

```r
remotes::install_github("user/rsdm")
```

## Package Architecture

### Key dependencies

| Package | Role |
| --- | --- |
| `terra` | Raster I/O and spatial operations |
| `sf` | Vector geometries and CRS handling |
| `rgee` (Suggests) | Google Earth Engine interface — required only for `get_imagery()` |
| `maxnet` (Suggests) | Preferred Maxent engine |
| `dismo` (Suggests) | Fallback Maxent engine if `maxnet` is absent |
| `landscapemetrics` (Suggests) | Landscape metric computation in `calc_landscape_metrics()` |

### S3 classes

- **`sdm_area`** (`R/sdm_area.R`) — wraps an `sf` polygon + CRS; created by `sdm_area()`
- **`sdm_model`** (`R/run_maxent.R`) — wraps the fitted Maxent model plus training scores used for ROC thresholding
- **`sdm_landscape_glm`** (`R/run_landscape_glm.R`) — wraps the fitted `glm` with formula and joined data

### File map

| File | Public functions |
| --- | --- |
| `R/sdm_area.R` | `sdm_area()` |
| `R/get_imagery.R` | `get_imagery()` |
| `R/extract.R` | `extract_presence()`, `extract_background()` |
| `R/run_maxent.R` | `run_maxent()` |
| `R/predict_sdm.R` | `predict_sdm()` |
| `R/binarize_habitat.R` | `binarize_habitat()` |
| `R/calc_landscape_metrics.R` | `calc_landscape_metrics()` |
| `R/run_landscape_glm.R` | `run_landscape_glm()` |
| `R/run_sdm.R` | `run_sdm()` (end-to-end wrapper) |
| `R/utils.R` | Internal helpers only (`.gee_connect()`, `.medoid_composite()`, `.roc_threshold()`, `.validate_occurrences()`, etc.) |

### Data flow

```
sdm_area()
    └─► get_imagery()  ──► SpatRaster
            ├─► extract_presence()  ──► data.frame (presence = 1)
            └─► extract_background() ─► data.frame (presence = 0)
                        └─► run_maxent() ──► sdm_model
                                └─► predict_sdm() ──► SpatRaster (suitability)
                                        └─► binarize_habitat() ──► SpatRaster (binary)
                                                └─► calc_landscape_metrics() ──► data.frame
                                                        └─► run_landscape_glm() ──► sdm_landscape_glm
```

### GEE isolation

All GEE calls are confined to `R/get_imagery.R` and the private helpers `.gee_connect()`, `.build_image_collection()`, and `.medoid_composite()` in `R/utils.R`. Every downstream function works with local `SpatRaster` objects, making the package usable without a GEE account if imagery is supplied from another source.

### Test helpers

`tests/testthat/helper-synthetic.R` defines `make_raster()`, `make_points()`, `make_binary_raster()`, and `make_sdm_model()` — synthetic data constructors shared across all test files. Tests that require `maxnet` or `landscapemetrics` are guarded with `skip_if_not_installed()`.
