#' Download and composite satellite imagery from Google Earth Engine
#'
#' @description
#' Retrieves atmospherically corrected Landsat or Sentinel-2 imagery for a
#' study area and time window from Google Earth Engine, then returns a
#' composited `SpatRaster` clipped to the area.
#'
#' @param area An `sdm_area` object created with [sdm_area()].
#' @param source Satellite source: `"landsat"` (Landsat 9 Collection 2 Level-2
#'   surface reflectance) or `"sentinel"` (Sentinel-2 SR Harmonized).
#' @param start_date,end_date Character strings `"YYYY-MM-DD"` defining the
#'   compositing window.
#' @param composite Compositing method: `"medoid"` (default), `"median"`, or
#'   `"mean"`. The medoid selects for each pixel the real observation whose
#'   spectral vector is closest (Euclidean distance) to the temporal median,
#'   preserving true reflectance values while suppressing cloud artefacts.
#' @param bands Character vector of band names to retain. `NULL` keeps all
#'   surface-reflectance bands (`SR_B2`–`SR_B7` for Landsat;
#'   `B2`–`B8A`, `B11`, `B12` for Sentinel-2).
#' @param cloud_cover Maximum per-scene cloud cover percentage (0–100).
#' @param scale Output pixel resolution in metres. Defaults to `30` for
#'   Landsat and `10` for Sentinel-2.
#' @param ... Additional arguments passed to `rgee::ee_as_rast()`.
#'
#' @return A `SpatRaster` (terra) with one layer per band, clipped to and
#'   projected to the study area CRS.
#'
#' @details
#' Requires an authenticated Google Earth Engine session via the `rgee`
#' package. Call `rgee::ee_Initialize()` before use, or the session will be
#' initialised automatically.
#'
#' @examples
#' \dontrun{
#' area <- sdm_area(c(-120, 35, -118, 37))
#' img  <- get_imagery(area, "landsat", "2022-06-01", "2022-09-30")
#' terra::plot(img)
#' }
#'
#' @export
get_imagery <- function(area,
                        source      = c("landsat", "sentinel"),
                        start_date,
                        end_date,
                        composite   = c("medoid", "median", "mean"),
                        bands       = NULL,
                        cloud_cover = 20,
                        scale       = NULL,
                        ...) {
  if (!inherits(area, "sdm_area")) {
    stop("'area' must be an sdm_area object created with sdm_area().", call. = FALSE)
  }
  source    <- match.arg(source)
  composite <- match.arg(composite)

  .gee_connect()

  default_bands <- list(
    landsat  = c("SR_B2", "SR_B3", "SR_B4", "SR_B5", "SR_B6", "SR_B7"),
    sentinel = c("B2", "B3", "B4", "B5", "B6", "B7", "B8", "B8A", "B11", "B12")
  )
  bands <- bands %||% default_bands[[source]]
  scale <- scale %||% if (source == "landsat") 30L else 10L

  collection <- .build_image_collection(source, area, start_date, end_date, cloud_cover)
  n_images   <- collection$size()$getInfo()

  if (n_images == 0L) {
    stop(
      "No images found for the specified area, dates, and cloud cover threshold. ",
      "Try widening the date range or increasing 'cloud_cover'.",
      call. = FALSE
    )
  }

  message(sprintf(
    "Compositing %d %s image(s) using the '%s' method...",
    n_images, source, composite
  ))

  composite_img <- switch(
    composite,
    medoid = .medoid_composite(collection, bands),
    median = collection$select(bands)$median(),
    mean   = collection$select(bands)$mean()
  )

  ee_region     <- rgee::sf_as_ee(area$geometry)
  composite_img <- composite_img$clip(ee_region)

  epsg_str <- paste0("EPSG:", area$crs$epsg)
  rast <- rgee::ee_as_rast(
    image  = composite_img,
    region = ee_region,
    scale  = scale,
    crs    = epsg_str,
    via    = "drive",
    ...
  )

  terra::project(rast, epsg_str)
}
