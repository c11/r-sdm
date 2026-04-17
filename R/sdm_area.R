#' Define a study area
#'
#' @description
#' Creates an `sdm_area` object that defines the spatial extent used
#' throughout the modeling workflow.
#'
#' @param x One of:
#'   - a numeric vector `c(xmin, ymin, xmax, ymax)` in decimal degrees,
#'   - an `sf`/`sfc` geometry object,
#'   - an `sf` data frame (all features are dissolved to a single boundary).
#' @param crs Coordinate reference system as an EPSG integer or WKT string.
#'   Ignored if `x` already carries a CRS.
#'
#' @return An `sdm_area` S3 object with elements:
#'   - `geometry`: a single-feature `sf` POLYGON
#'   - `crs`: a CRS object from `sf::st_crs()`
#'
#' @examples
#' # From a bounding box (lon/lat)
#' area <- sdm_area(c(-120, 35, -118, 37))
#'
#' # From an sf polygon
#' poly <- sf::st_as_sf(sf::st_sfc(
#'   sf::st_polygon(list(
#'     cbind(c(-120, -118, -118, -120, -120), c(35, 35, 37, 37, 35))
#'   )),
#'   crs = 4326
#' ))
#' area <- sdm_area(poly)
#'
#' @export
sdm_area <- function(x, crs = 4326) {
  if (is.numeric(x)) {
    if (length(x) != 4L) {
      stop("When 'x' is numeric it must be c(xmin, ymin, xmax, ymax).",
           call. = FALSE)
    }
    geom <- sf::st_as_sf(sf::st_sfc(
      sf::st_polygon(list(cbind(
        c(x[1], x[3], x[3], x[1], x[1]),
        c(x[2], x[2], x[4], x[4], x[2])
      ))),
      crs = crs
    ))
  } else if (inherits(x, c("sf", "sfc"))) {
    geom <- if (inherits(x, "sfc")) sf::st_as_sf(sf::st_sfc(x)) else x
    if (is.na(sf::st_crs(geom))) sf::st_crs(geom) <- crs
    if (nrow(geom) > 1L) geom <- sf::st_as_sf(sf::st_union(geom))
  } else {
    stop(
      "'x' must be a numeric bbox vector c(xmin, ymin, xmax, ymax), ",
      "an sf object, or an sfc geometry.",
      call. = FALSE
    )
  }

  structure(
    list(geometry = geom, crs = sf::st_crs(geom)),
    class = "sdm_area"
  )
}

#' @export
print.sdm_area <- function(x, ...) {
  bb <- sf::st_bbox(x$geometry)
  cat("sdm_area\n")
  cat(sprintf(
    "  Bounding box : xmin=%.4f  ymin=%.4f  xmax=%.4f  ymax=%.4f\n",
    bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]]
  ))
  cat(sprintf("  CRS          : %s\n", x$crs$input))
  invisible(x)
}
