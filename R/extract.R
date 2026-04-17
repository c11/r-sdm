#' Extract spectral values at presence locations
#'
#' @description
#' Extracts predictor (band) values from a `SpatRaster` at known species
#' presence locations.
#'
#' @param imagery A `SpatRaster` returned by [get_imagery()].
#' @param occurrences An `sf` POINT data frame, or a data frame / matrix with
#'   longitude and latitude columns named `lon`/`longitude`/`x` and
#'   `lat`/`latitude`/`y` (decimal degrees, WGS 84 assumed if no CRS).
#'
#' @return A `data.frame` with one row per point, one column per band, and a
#'   `presence` column set to `1L`. Points that fall outside the raster extent
#'   are silently dropped after a warning.
#'
#' @examples
#' \dontrun{
#' pres <- extract_presence(imagery, occurrence_points)
#' head(pres)
#' }
#'
#' @export
extract_presence <- function(imagery, occurrences) {
  if (!inherits(imagery, "SpatRaster")) {
    stop("'imagery' must be a SpatRaster.", call. = FALSE)
  }
  pts  <- .validate_occurrences(occurrences)
  pts  <- sf::st_transform(pts, sf::st_crs(terra::crs(imagery)))
  vals <- terra::extract(imagery, terra::vect(pts), ID = FALSE)

  outside <- rowSums(is.na(vals)) == ncol(vals)
  if (any(outside)) {
    warning(
      sprintf("%d point(s) fell outside the raster extent and were dropped.", sum(outside)),
      call. = FALSE
    )
    vals <- vals[!outside, , drop = FALSE]
  }

  vals$presence <- 1L
  vals
}


#' Extract spectral values at random background locations
#'
#' @description
#' Samples random points within the study area and extracts predictor (band)
#' values from a `SpatRaster`. The random background represents the
#' environmental conditions accessible to the species.
#'
#' @param imagery A `SpatRaster` returned by [get_imagery()].
#' @param area An `sdm_area` object defining the sampling region.
#' @param n Number of background points to draw.
#' @param seed Integer random seed for reproducibility. `NULL` uses the current
#'   R random state.
#'
#' @return A `data.frame` with one row per point, one column per band, and a
#'   `presence` column set to `0L`. Cells with `NA` in any band are excluded.
#'
#' @examples
#' \dontrun{
#' bg <- extract_background(imagery, area, n = 10000, seed = 42)
#' nrow(bg)
#' }
#'
#' @export
extract_background <- function(imagery, area, n = 10000, seed = NULL) {
  if (!inherits(imagery, "SpatRaster")) {
    stop("'imagery' must be a SpatRaster.", call. = FALSE)
  }
  if (!inherits(area, "sdm_area")) {
    stop("'area' must be an sdm_area object created with sdm_area().", call. = FALSE)
  }
  if (!is.null(seed)) set.seed(seed)

  img_crs   <- terra::crs(imagery)
  area_vect <- terra::vect(sf::st_transform(area$geometry, sf::st_crs(img_crs)))
  masked    <- terra::mask(imagery, area_vect)

  pts  <- terra::spatSample(masked, size = n, method = "random",
                            na.rm = TRUE, as.points = TRUE)
  vals <- as.data.frame(terra::values(pts))
  vals$presence <- 0L
  vals
}
