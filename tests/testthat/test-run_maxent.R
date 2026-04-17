test_that("run_maxent() returns an sdm_model with expected structure", {
  skip_if_not_installed("maxnet")
  r    <- make_raster()
  area <- sdm_area(c(-120, 35, -118, 37))
  pres <- extract_presence(r, make_points(n = 20))
  bg   <- extract_background(r, area, n = 200, seed = 1L)
  mod  <- run_maxent(pres, bg)

  expect_s3_class(mod, "sdm_model")
  expect_equal(mod$engine, "maxnet")
  expect_length(mod$presence_scores,   nrow(pres))
  expect_length(mod$background_scores, nrow(bg))
  expect_true(all(mod$band_names %in% names(r)))
})

test_that("run_maxent() errors when band columns differ", {
  skip_if_not_installed("maxnet")
  pres <- data.frame(SR_B2 = runif(10), SR_B3 = runif(10), presence = 1L)
  bg   <- data.frame(SR_B2 = runif(50), SR_B4 = runif(50), presence = 0L)
  expect_error(run_maxent(pres, bg), "same band columns")
})

test_that("run_maxent() warns and removes NA rows", {
  skip_if_not_installed("maxnet")
  r    <- make_raster()
  area <- sdm_area(c(-120, 35, -118, 37))
  pres <- extract_presence(r, make_points(n = 20))
  bg   <- extract_background(r, area, n = 200, seed = 1L)
  # Introduce NAs
  pres[1L, "SR_B2"] <- NA
  expect_warning(run_maxent(pres, bg), "NA predictor")
})

test_that("print.sdm_model() outputs key fields", {
  skip_if_not_installed("maxnet")
  r    <- make_raster()
  area <- sdm_area(c(-120, 35, -118, 37))
  pres <- extract_presence(r, make_points(n = 20))
  bg   <- extract_background(r, area, n = 200, seed = 1L)
  mod  <- run_maxent(pres, bg)
  expect_output(print(mod), "sdm_model")
  expect_output(print(mod), "maxnet")
})
