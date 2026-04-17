make_lm_data <- function(n_pres = 20L, radii = c(500, 1000), seed = 1L) {
  set.seed(seed)
  do.call(rbind, lapply(radii, function(r) {
    data.frame(
      point_id       = seq_len(n_pres),
      radius         = r,
      patch_size     = runif(n_pres, 100,  5e5),
      habitat_amount = runif(n_pres, 0,    1),
      patch_number   = sample(1:20, n_pres, replace = TRUE),
      edge_density   = runif(n_pres, 0,    50)
    )
  }))
}

make_occ_df <- function(n = 20L) {
  data.frame(presence = rep(1L, n))
}

make_bg_df <- function(n = 100L) {
  data.frame(presence = rep(0L, n), SR_B2 = runif(n))
}

test_that("run_landscape_glm() fits a glm with default formula", {
  lm_data <- make_lm_data(radii = 500)
  occ     <- make_occ_df()
  bg      <- make_bg_df()
  result  <- run_landscape_glm(occ, bg, lm_data, radius = 500)

  expect_s3_class(result, "sdm_landscape_glm")
  expect_s3_class(result$model, "glm")
  expect_equal(result$radius, 500)
})

test_that("run_landscape_glm() respects a user-supplied formula", {
  lm_data <- make_lm_data(radii = 500)
  occ     <- make_occ_df()
  bg      <- make_bg_df()
  f       <- presence ~ habitat_amount + edge_density
  result  <- run_landscape_glm(occ, bg, lm_data, formula = f, radius = 500)
  expect_equal(result$formula, f)
})

test_that("run_landscape_glm() errors when radius is not in landscape_metrics", {
  lm_data <- make_lm_data(radii = 500)
  occ     <- make_occ_df()
  bg      <- make_bg_df()
  expect_error(run_landscape_glm(occ, bg, lm_data, radius = 9999),
               "radius = 9999")
})

test_that("run_landscape_glm() accepts sf occurrences", {
  lm_data <- make_lm_data(radii = 500)
  occ_sf  <- make_points(n = 20)
  bg      <- make_bg_df()
  result  <- run_landscape_glm(occ_sf, bg, lm_data, radius = 500)
  expect_s3_class(result$model, "glm")
})

test_that("print.sdm_landscape_glm() outputs key fields", {
  lm_data <- make_lm_data(radii = 500)
  occ     <- make_occ_df()
  bg      <- make_bg_df()
  result  <- run_landscape_glm(occ, bg, lm_data, radius = 500)
  expect_output(print(result), "sdm_landscape_glm")
  expect_output(print(result), "Formula")
})
