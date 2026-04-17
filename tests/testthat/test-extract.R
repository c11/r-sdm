test_that("extract_presence() returns a data.frame with correct columns", {
  r   <- make_raster()
  pts <- make_points()
  out <- extract_presence(r, pts)
  expect_s3_class(out, "data.frame")
  expect_true("presence" %in% names(out))
  expect_true(all(out$presence == 1L))
  expect_true(all(paste0("SR_B", 2:5) %in% names(out)))
})

test_that("extract_presence() warns when points fall outside raster extent", {
  r    <- make_raster()
  far  <- sf::st_as_sf(
    data.frame(lon = c(0, -119), lat = c(0, 36)),
    coords = c("lon", "lat"), crs = 4326L
  )
  expect_warning(extract_presence(r, far), "outside the raster extent")
})

test_that("extract_presence() accepts lon/lat data frame input", {
  r   <- make_raster()
  df  <- data.frame(lon = c(-119.5, -119.0), lat = c(35.5, 36.0))
  out <- extract_presence(r, df)
  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 2L)
})

test_that("extract_presence() errors on wrong imagery type", {
  pts <- make_points()
  expect_error(extract_presence("not_a_raster", pts), "SpatRaster")
})

test_that("extract_background() returns correct dimensions", {
  r    <- make_raster()
  area <- sdm_area(c(-120, 35, -118, 37))
  out  <- extract_background(r, area, n = 50, seed = 1L)
  expect_s3_class(out, "data.frame")
  expect_true(all(out$presence == 0L))
  # n may be slightly less than requested due to NA removal
  expect_lte(nrow(out), 50L)
  expect_gt(nrow(out),  0L)
})

test_that("extract_background() is reproducible with seed", {
  r    <- make_raster()
  area <- sdm_area(c(-120, 35, -118, 37))
  a    <- extract_background(r, area, n = 30, seed = 7L)
  b    <- extract_background(r, area, n = 30, seed = 7L)
  expect_equal(a, b)
})

test_that("extract_background() errors on wrong area type", {
  r <- make_raster()
  expect_error(extract_background(r, "bad_area"), "sdm_area")
})
