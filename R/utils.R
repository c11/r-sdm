# Internal helpers — not exported

`%||%` <- function(x, y) if (is.null(x)) y else x

# ── GEE helpers ──────────────────────────────────────────────────────────────

.gee_connect <- function() {
  if (!requireNamespace("rgee", quietly = TRUE)) {
    stop(
      "Package 'rgee' is required for imagery download. ",
      "Install it with: install.packages('rgee')",
      call. = FALSE
    )
  }
  tryCatch(
    rgee::ee$String("ping")$getInfo(),
    error = function(e) rgee::ee_Initialize()
  )
}

.build_image_collection <- function(source, area, start_date, end_date, cloud_cover) {
  bbox      <- sf::st_bbox(sf::st_transform(area$geometry, 4326))
  ee_region <- rgee::ee$Geometry$Rectangle(
    coords   = c(bbox[["xmin"]], bbox[["ymin"]], bbox[["xmax"]], bbox[["ymax"]]),
    proj     = "EPSG:4326",
    geodesic = FALSE
  )

  collection_id  <- if (source == "landsat") {
    "LANDSAT/LC09/C02/T1_L2"
  } else {
    "COPERNICUS/S2_SR_HARMONIZED"
  }
  cloud_property <- if (source == "landsat") "CLOUD_COVER" else "CLOUDY_PIXEL_PERCENTAGE"

  rgee::ee$ImageCollection(collection_id)$
    filterBounds(ee_region)$
    filterDate(start_date, end_date)$
    filter(rgee::ee$Filter$lte(cloud_property, cloud_cover))
}

.medoid_composite <- function(collection, bands) {
  # For each image compute the negative squared spectral distance to the
  # temporal median; qualityMosaic() selects the maximum (= minimum distance).
  median_img <- collection$select(bands)$median()

  add_neg_dist <- function(image) {
    neg_dist <- image$select(bands)$subtract(median_img)$pow(2L)$
      reduce(rgee::ee$Reducer$sum())$multiply(-1L)$rename("neg_dist")
    image$addBands(neg_dist)
  }

  collection$map(add_neg_dist)$qualityMosaic("neg_dist")$select(bands)
}

# ── Input validation ──────────────────────────────────────────────────────────

.validate_occurrences <- function(x) {
  if (inherits(x, "sf")) {
    geom_types <- unique(sf::st_geometry_type(x))
    if (!all(geom_types %in% c("POINT", "MULTIPOINT"))) {
      stop("'occurrences' must contain only POINT geometries.", call. = FALSE)
    }
    return(x)
  }

  if (is.data.frame(x) || is.matrix(x)) {
    x       <- as.data.frame(x)
    lon_col <- intersect(c("lon", "longitude", "x", "X"), names(x))[1]
    lat_col <- intersect(c("lat", "latitude",  "y", "Y"), names(x))[1]
    if (is.na(lon_col) || is.na(lat_col)) {
      stop(
        "When 'occurrences' is a data frame it must have columns named ",
        "'lon'/'longitude'/'x' and 'lat'/'latitude'/'y'.",
        call. = FALSE
      )
    }
    return(sf::st_as_sf(x, coords = c(lon_col, lat_col), crs = 4326))
  }

  stop(
    "'occurrences' must be an sf object or a data frame with lon/lat columns.",
    call. = FALSE
  )
}

.check_band_alignment <- function(imagery, model) {
  missing <- setdiff(model$band_names, names(imagery))
  if (length(missing) > 0) {
    stop(
      "Imagery is missing band(s) used during model training: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
}

# ── ROC threshold ─────────────────────────────────────────────────────────────

#' @param model an sdm_model whose presence_scores / background_scores are used
#' @return numeric threshold maximising Youden's J (sensitivity + specificity - 1)
.roc_threshold <- function(model) {
  scores <- c(model$presence_scores, model$background_scores)
  labels <- c(rep(1L, length(model$presence_scores)),
              rep(0L, length(model$background_scores)))

  ord    <- order(scores, decreasing = TRUE)
  labels <- labels[ord]
  scores <- scores[ord]

  n_pos  <- sum(labels)
  n_neg  <- length(labels) - n_pos
  tpr    <- cumsum(labels)       / n_pos
  fpr    <- cumsum(1L - labels)  / n_neg
  j      <- tpr - fpr            # Youden's J

  scores[which.max(j)]
}

# ── Landscape window helper ───────────────────────────────────────────────────

.window_mask <- function(habitat, point_sf, radius) {
  buf  <- sf::st_buffer(point_sf, dist = radius)
  vbuf <- terra::vect(buf)
  terra::mask(terra::crop(habitat, vbuf), vbuf)
}
