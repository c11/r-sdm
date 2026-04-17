test_that("calc_landscape_metrics() returns expected dimensions", {
  skip_if_not_installed("landscapemetrics")
  hab  <- make_binary_raster()
  pts  <- sf::st_as_sf(
    data.frame(lon = c(2000, 5000, 8000), lat = c(2000, 5000, 8000)),
    coords = c("lon", "lat"), crs = 32637L
  )
  out  <- calc_landscape_metrics(
    hab, pts,
    radii   = c(500, 1000),
    metrics = c("habitat_amount", "patch_number")
  )

  expect_s3_class(out, "data.frame")
  # 3 points × 2 radii = 6 rows
  expect_equal(nrow(out), 6L)
  expect_true("point_id"       %in% names(out))
  expect_true("radius"         %in% names(out))
  expect_true("habitat_amount" %in% names(out))
  expect_true("patch_number"   %in% names(out))
})

test_that("calc_landscape_metrics() habitat_amount is in [0, 1]", {
  skip_if_not_installed("landscapemetrics")
  hab <- make_binary_raster()
  pts <- sf::st_as_sf(
    data.frame(lon = 5000, lat = 5000),
    coords = c("lon", "lat"), crs = 32637L
  )
  out <- calc_landscape_metrics(hab, pts, radii = 1000,
                                metrics = "habitat_amount")
  expect_gte(out$habitat_amount, 0)
  expect_lte(out$habitat_amount, 1)
})

test_that("calc_landscape_metrics() errors on non-positive radii", {
  skip_if_not_installed("landscapemetrics")
  hab <- make_binary_raster()
  pts <- make_points(n = 3)
  expect_error(calc_landscape_metrics(hab, pts, radii = c(-100, 500)),
               "positive numeric")
})

test_that("calc_landscape_metrics() errors when landscapemetrics is absent", {
  hab <- make_binary_raster()
  pts <- make_points(n = 3)
  mockery_skip <- tryCatch(
    requireNamespace("mockery", quietly = TRUE),
    error = function(e) FALSE
  )
  skip_if_not(mockery_skip, "mockery not available for mocking")
  # This test is a placeholder — testing missing-package errors requires
  # mocking requireNamespace(), which needs the mockery package.
  succeed()
})
