#' Binarize a suitability raster into habitat / non-habitat
#'
#' @description
#' Converts a continuous suitability surface into a binary habitat / non-habitat
#' map by applying a threshold. The threshold can be derived automatically from
#' the ROC curve (Youden's J) or supplied by the user.
#'
#' @param prediction A single-layer `SpatRaster` from [predict_sdm()].
#' @param model An `sdm_model` object. Required when `method = "roc"` to
#'   reconstruct the ROC curve from training presence and background scores.
#' @param method Thresholding method:
#'   - `"roc"` (default): maximises sensitivity + specificity (Youden's J).
#'   - `"fixed"`: uses the value supplied in `threshold`.
#' @param threshold Numeric value in \[0, 1\]. Required when
#'   `method = "fixed"`, ignored otherwise.
#'
#' @return A binary `SpatRaster` (1 = habitat, 0 = non-habitat) named
#'   `"habitat"`. The chosen threshold is stored as `attr(result, "threshold")`.
#'
#' @examples
#' \dontrun{
#' hab <- binarize_habitat(suit, model)
#' attr(hab, "threshold")
#' terra::plot(hab)
#' }
#'
#' @export
binarize_habitat <- function(prediction,
                             model     = NULL,
                             method    = c("roc", "fixed"),
                             threshold = NULL) {
  if (!inherits(prediction, "SpatRaster")) {
    stop("'prediction' must be a SpatRaster from predict_sdm().", call. = FALSE)
  }
  method <- match.arg(method)

  if (method == "roc") {
    if (is.null(model) || !inherits(model, "sdm_model")) {
      stop("'model' must be an sdm_model when method = 'roc'.", call. = FALSE)
    }
    threshold <- .roc_threshold(model)
    message(sprintf("ROC threshold (Youden's J) = %.4f", threshold))
  } else {
    if (is.null(threshold) || !is.numeric(threshold) ||
        length(threshold) != 1L || threshold < 0 || threshold > 1) {
      stop(
        "'threshold' must be a single numeric value in [0, 1] when method = 'fixed'.",
        call. = FALSE
      )
    }
  }

  binary         <- terra::ifel(prediction >= threshold, 1L, 0L)
  names(binary)  <- "habitat"
  attr(binary, "threshold") <- threshold
  binary
}
