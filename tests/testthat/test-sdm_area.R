test_that("sdm_area() creates correct object from bbox vector", {
  area <- sdm_area(c(-120, 35, -118, 37))
  expect_s3_class(area, "sdm_area")
  expect_s3_class(area$geometry, "sf")
  bb <- sf::st_bbox(area$geometry)
  expect_equal(as.numeric(bb[["xmin"]]), -120)
  expect_equal(as.numeric(bb[["xmax"]]), -118)
  expect_equal(as.numeric(bb[["ymin"]]),   35)
  expect_equal(as.numeric(bb[["ymax"]]),   37)
})

test_that("sdm_area() accepts an sf polygon", {
  poly <- sf::st_as_sf(sf::st_sfc(
    sf::st_polygon(list(
      cbind(c(-120, -118, -118, -120, -120), c(35, 35, 37, 37, 35))
    )),
    crs = 4326L
  ))
  area <- sdm_area(poly)
  expect_s3_class(area, "sdm_area")
  expect_equal(sf::st_crs(area$geometry)$epsg, 4326L)
})

test_that("sdm_area() dissolves multi-feature sf to a single polygon", {
  multi <- sf::st_as_sf(data.frame(id = 1:2), geometry = sf::st_sfc(
    sf::st_polygon(list(cbind(c(0,1,1,0,0), c(0,0,1,1,0)))),
    sf::st_polygon(list(cbind(c(1,2,2,1,1), c(0,0,1,1,0))))
  ), crs = 4326L)
  area <- sdm_area(multi)
  expect_equal(nrow(area$geometry), 1L)
})

test_that("sdm_area() errors on wrong-length numeric input", {
  expect_error(sdm_area(c(-120, 35, -118)), "c\\(xmin, ymin, xmax, ymax\\)")
})

test_that("sdm_area() errors on unsupported input type", {
  expect_error(sdm_area("not a valid input"), class = "simpleError")
})

test_that("print.sdm_area() returns x invisibly", {
  area <- sdm_area(c(-120, 35, -118, 37))
  expect_output(out <- print(area), "sdm_area")
  expect_identical(out, area)
})
