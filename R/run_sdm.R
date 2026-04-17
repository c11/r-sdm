#' End-to-end species distribution modeling pipeline
#'
#' @description
#' Convenience wrapper that runs the complete SDM workflow from imagery
#' acquisition through habitat suitability prediction. Landscape metric
#' analysis and the landscape GLM are included when `radii` is provided.
#'
#' @param occurrences Presence locations. Accepts any format supported by
#'   [extract_presence()].
#' @param area Bounding geometry. Passed to [sdm_area()] if not already an
#'   `sdm_area` object.
#' @param source Satellite source (`"landsat"` or `"sentinel"`). Forwarded to
#'   [get_imagery()].
#' @param start_date,end_date Date strings `"YYYY-MM-DD"`. Forwarded to
#'   [get_imagery()].
#' @param n_background Number of random background points. Forwarded to
#'   [extract_background()].
#' @param radii Numeric vector of landscape window radii (map units) forwarded
#'   to [calc_landscape_metrics()]. `NULL` (default) skips steps 6–8.
#' @param glm_formula Formula forwarded to [run_landscape_glm()]. `NULL` uses
#'   the default formula. Ignored when `radii = NULL`.
#' @param seed Integer random seed forwarded to [extract_background()].
#' @param ... Additional arguments forwarded to [run_maxent()].
#'
#' @return A named list with elements:
#'   \describe{
#'     \item{`area`}{The `sdm_area` object.}
#'     \item{`imagery`}{`SpatRaster` from [get_imagery()].}
#'     \item{`presence`}{Data frame from [extract_presence()].}
#'     \item{`background`}{Data frame from [extract_background()].}
#'     \item{`model`}{`sdm_model` from [run_maxent()].}
#'     \item{`prediction`}{Suitability `SpatRaster` from [predict_sdm()].}
#'     \item{`habitat`}{Binary `SpatRaster` from [binarize_habitat()].
#'       `NULL` when `radii = NULL`.}
#'     \item{`landscape_metrics`}{Data frame from [calc_landscape_metrics()].
#'       `NULL` when `radii = NULL`.}
#'     \item{`landscape_glm`}{`sdm_landscape_glm` from [run_landscape_glm()].
#'       `NULL` when `radii = NULL`.}
#'   }
#'
#' @examples
#' \dontrun{
#' result <- run_sdm(
#'   occurrences = my_points,
#'   area        = c(-120, 35, -118, 37),
#'   source      = "landsat",
#'   start_date  = "2022-06-01",
#'   end_date    = "2022-09-30",
#'   radii       = c(500, 1000, 2000)
#' )
#' terra::plot(result$prediction)
#' summary(result$landscape_glm$model)
#' }
#'
#' @export
run_sdm <- function(occurrences,
                    area,
                    source       = c("landsat", "sentinel"),
                    start_date,
                    end_date,
                    n_background = 10000,
                    radii        = NULL,
                    glm_formula  = NULL,
                    seed         = NULL,
                    ...) {
  source <- match.arg(source)
  if (!inherits(area, "sdm_area")) area <- sdm_area(area)

  message("[1/5] Downloading and compositing imagery...")
  imagery <- get_imagery(area, source, start_date, end_date, ...)

  message("[2/5] Extracting training data...")
  presence   <- extract_presence(imagery, occurrences)
  background <- extract_background(imagery, area, n = n_background, seed = seed)

  message("[3/5] Fitting Maxent model...")
  model <- run_maxent(presence, background, ...)

  message("[4/5] Predicting habitat suitability...")
  prediction <- predict_sdm(model, imagery)

  habitat           <- NULL
  landscape_metrics <- NULL
  landscape_glm     <- NULL

  if (!is.null(radii)) {
    message("[5/5] Computing landscape metrics and fitting landscape GLM...")
    habitat           <- binarize_habitat(prediction, model)
    landscape_metrics <- calc_landscape_metrics(habitat, occurrences, radii)
    landscape_glm     <- run_landscape_glm(
      occurrences, background, landscape_metrics,
      formula = glm_formula
    )
  } else {
    message("[5/5] Skipping landscape analysis (set radii = c(...) to enable).")
  }

  list(
    area              = area,
    imagery           = imagery,
    presence          = presence,
    background        = background,
    model             = model,
    prediction        = prediction,
    habitat           = habitat,
    landscape_metrics = landscape_metrics,
    landscape_glm     = landscape_glm
  )
}
