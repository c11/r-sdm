test_that("binarize_habitat() fixed threshold produces a binary raster", {
  r    <- make_raster(nlyr = 1)
  # Rescale to [0,1]
  terra::values(r) <- runif(terra::ncell(r))
  names(r) <- "suitability"
  hab <- binarize_habitat(r, method = "fixed", threshold = 0.5)

  expect_s4_class(hab, "SpatRaster")
  expect_equal(names(hab), "habitat")
  unique_vals <- unique(na.omit(as.vector(terra::values(hab))))
  expect_true(all(unique_vals %in% c(0, 1)))
  expect_equal(attr(hab, "threshold"), 0.5)
})

test_that("binarize_habitat() roc method returns threshold in (0,1)", {
  set.seed(1L)
  r <- make_raster(nlyr = 1)
  terra::values(r) <- runif(terra::ncell(r))
  names(r) <- "suitability"
  mod <- make_sdm_model()
  expect_message(
    hab <- binarize_habitat(r, model = mod, method = "roc"),
    "ROC threshold"
  )
  thr <- attr(hab, "threshold")
  expect_true(thr > 0 && thr < 1)
})

test_that("binarize_habitat() errors when model is missing for roc method", {
  r <- make_raster(nlyr = 1)
  names(r) <- "suitability"
  expect_error(binarize_habitat(r, method = "roc"), "sdm_model")
})

test_that("binarize_habitat() errors when threshold is out of range", {
  r <- make_raster(nlyr = 1)
  names(r) <- "suitability"
  expect_error(binarize_habitat(r, method = "fixed", threshold = 1.5),
               "\\[0, 1\\]")
})

test_that("binarize_habitat() errors when prediction is not a SpatRaster", {
  expect_error(binarize_habitat("not_a_raster", method = "fixed", threshold = 0.5),
               "SpatRaster")
})
