test_that("get_gsl_change_cal works", {
  actual <- gsl_change_historic_cal[1]
  names(actual) <- NULL
  expect_equal(actual, get_gsl_change_cal(1900))
})

test_that("get_gsl_change_water works", {
  actual <- gsl_change_historic_water[1]
  names(actual) <- NULL
  expect_equal(actual, get_gsl_change_water(1900))
})

test_that("get_sst_cal works", {
  actual <- sst_historic_cal[1]
  names(actual) <- NULL
  expect_equal(actual, get_sst_cal(1900))
})

test_that("get_sst_water works", {
  actual <- sst_historic_water[1]
  names(actual) <- NULL
  expect_equal(actual, get_sst_water(1900))
})

test_that("get_prcp_cal works", {
  actual <- prcp_historic_cal[1]
  names(actual) <- NULL
  expect_equal(actual, get_prcp_cal(1900))
})

test_that("get_prcp_water works", {
  actual <- prcp_historic_water[1]
  names(actual) <- NULL
  expect_equal(actual, get_prcp_water(1900))
})
