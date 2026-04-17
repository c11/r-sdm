#' rsdm: Species Distribution Modeling with Remote Sensing
#'
#' @description
#' Facilitates species distribution modeling (SDM) for ecologists by
#' integrating Google Earth Engine for satellite imagery acquisition and
#' Maxent for habitat suitability modeling. Optionally extends the workflow
#' with landscape metric analysis and a landscape-context GLM.
#'
#' @section Full workflow:
#' 1. Define study area: [sdm_area()]
#' 2. Download imagery: [get_imagery()]
#' 3. Extract training data: [extract_presence()], [extract_background()]
#' 4. Fit Maxent model: [run_maxent()]
#' 5. Predict suitability: [predict_sdm()]
#' 6. Binarize habitat: [binarize_habitat()]
#' 7. Compute landscape metrics: [calc_landscape_metrics()]
#' 8. Fit landscape GLM: [run_landscape_glm()]
#'
#' Or run the full pipeline with a single call to [run_sdm()].
#'
#' @section GEE authentication:
#' Functions that download imagery require an authenticated Google Earth
#' Engine session. Install `rgee` and run `rgee::ee_Initialize()` before
#' calling [get_imagery()] or [run_sdm()].
#'
#' @keywords internal
"_PACKAGE"
