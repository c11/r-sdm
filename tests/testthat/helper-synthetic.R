# Shared synthetic data used across test files.
# terra and sf are available as Imports.

make_raster <- function(nrow = 50, ncol = 50, nlyr = 4,
                        xmin = -120, xmax = -118,
                        ymin = 35,   ymax = 37,
                        seed = 1L) {
  set.seed(seed)
  r <- terra::rast(
    nrows = nrow, ncols = ncol,
    xmin = xmin, xmax = xmax,
    ymin = ymin, ymax = ymax,
    crs  = "EPSG:4326",
    nlyrs = nlyr
  )
  terra::values(r) <- matrix(runif(nrow * ncol * nlyr, 0, 1), ncol = nlyr)
  names(r) <- paste0("SR_B", seq(2L, length.out = nlyr))
  r
}

make_points <- function(n = 20, xmin = -120, xmax = -118,
                        ymin = 35, ymax = 37, seed = 1L) {
  set.seed(seed)
  sf::st_as_sf(
    data.frame(
      lon = runif(n, xmin, xmax),
      lat = runif(n, ymin, ymax)
    ),
    coords = c("lon", "lat"),
    crs    = 4326L
  )
}

make_binary_raster <- function(seed = 42L) {
  set.seed(seed)
  r <- terra::rast(
    nrows = 100, ncols = 100,
    xmin = 0, xmax = 10000,
    ymin = 0, ymax = 10000,
    crs  = "EPSG:32637"
  )
  terra::values(r) <- sample(c(0L, 1L), terra::ncell(r), replace = TRUE,
                             prob = c(0.5, 0.5))
  names(r) <- "habitat"
  r
}

make_sdm_model <- function(n_pres = 30L, n_bg = 100L, seed = 1L) {
  set.seed(seed)
  structure(
    list(
      model             = NULL,
      engine            = "mock",
      features          = "linear",
      regularization    = 1,
      band_names        = c("SR_B2", "SR_B3", "SR_B4", "SR_B5"),
      presence_scores   = runif(n_pres, 0.5, 1),
      background_scores = runif(n_bg,   0,   0.6)
    ),
    class = "sdm_model"
  )
}
