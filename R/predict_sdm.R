#' Generate a habitat suitability map
#'
#' @description
#' Applies a fitted Maxent model to a raster stack to produce a continuous
#' habitat suitability surface across the study area.
#'
#' @param model An `sdm_model` object returned by [run_maxent()].
#' @param imagery A `SpatRaster` containing at least the bands used during
#'   model training (typically the same object passed to [extract_presence()]).
#' @param type Output transform applied to the raw Maxent scores:
#'   `"cloglog"` (default; 0–1 relative occurrence rate), `"logistic"`, or
#'   `"raw"` (untransformed). Ignored for `dismo` engine models.
#' @param filename Optional file path. When provided, the raster is written to
#'   disk via [terra::writeRaster()].
#'
#' @return A single-layer `SpatRaster` named `"suitability"`.
#'
#' @examples
#' \dontrun{
#' suit <- predict_sdm(model, imagery)
#' terra::plot(suit, main = "Habitat suitability")
#' }
#'
#' @export
predict_sdm <- function(model,
                        imagery,
                        type     = c("cloglog", "logistic", "raw"),
                        filename = NULL) {
  if (!inherits(model, "sdm_model")) {
    stop("'model' must be an sdm_model object from run_maxent().", call. = FALSE)
  }
  if (!inherits(imagery, "SpatRaster")) {
    stop("'imagery' must be a SpatRaster.", call. = FALSE)
  }
  type <- match.arg(type)

  .check_band_alignment(imagery, model)
  imagery <- imagery[[model$band_names]]

  pred_rast <- if (model$engine == "maxnet") {
    terra::predict(imagery, model$model, type = type, na.rm = TRUE)
  } else {
    # dismo::MaxEnt predict method — type argument handled internally
    terra::predict(imagery, model$model, na.rm = TRUE)
  }

  names(pred_rast) <- "suitability"

  if (!is.null(filename)) {
    terra::writeRaster(pred_rast, filename, overwrite = TRUE)
    message("Suitability raster written to: ", filename)
  }

  pred_rast
}
