test_that("predict_sdm() returns a single-layer SpatRaster named 'suitability'", {
  skip_if_not_installed("maxnet")
  r    <- make_raster()
  area <- sdm_area(c(-120, 35, -118, 37))
  pres <- extract_presence(r, make_points(n = 20))
  bg   <- extract_background(r, area, n = 200, seed = 1L)
  mod  <- run_maxent(pres, bg)
  suit <- predict_sdm(mod, r)

  expect_s4_class(suit, "SpatRaster")
  expect_equal(terra::nlyr(suit), 1L)
  expect_equal(names(suit), "suitability")
  vals <- terra::values(suit, na.rm = TRUE)
  expect_true(all(vals >= 0 & vals <= 1))
})

test_that("predict_sdm() errors on missing bands", {
  skip_if_not_installed("maxnet")
  r      <- make_raster()
  area   <- sdm_area(c(-120, 35, -118, 37))
  pres   <- extract_presence(r, make_points(n = 20))
  bg     <- extract_background(r, area, n = 200, seed = 1L)
  mod    <- run_maxent(pres, bg)
  r_bad  <- r[[c("SR_B2", "SR_B3")]]   # remove bands used in training
  expect_error(predict_sdm(mod, r_bad), "missing band")
})

test_that("predict_sdm() writes to file when filename is set", {
  skip_if_not_installed("maxnet")
  r    <- make_raster()
  area <- sdm_area(c(-120, 35, -118, 37))
  pres <- extract_presence(r, make_points(n = 20))
  bg   <- extract_background(r, area, n = 200, seed = 1L)
  mod  <- run_maxent(pres, bg)
  tmp  <- tempfile(fileext = ".tif")
  on.exit(unlink(tmp))
  suit <- predict_sdm(mod, r, filename = tmp)
  expect_true(file.exists(tmp))
})
