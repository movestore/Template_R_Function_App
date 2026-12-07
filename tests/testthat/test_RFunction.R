test_data <- test_data("input3_move2loc_LatLon.rds")

test_that("happy path", {
  actual <- rFunction(data = test_data, sdk = "unit test", year = 1998, min_locations = 1e9)
  expect_equal(unique(lubridate::year(mt_time(actual))), 1998)
})

test_that("year not included", {
  actual <- rFunction(data = test_data, sdk = "unit test", year = 1900, min_locations = 1e9)
  expect_null(actual)
})

test_that("alerts once the result has min_locations locations", {
  # arrange
  alerted <- NULL
  local_mocked_bindings(alert = function(text) alerted <<- text, .package = "moveapps")

  # act
  actual <- rFunction(data = test_data, sdk = "unit test", year = 1998, min_locations = 1)

  # assert
  expect_match(alerted, as.character(nrow(actual)))
})

test_that("no alert below min_locations", {
  # arrange
  alerted <- NULL
  local_mocked_bindings(alert = function(text) alerted <<- text, .package = "moveapps")

  # act
  rFunction(data = test_data, sdk = "unit test", year = 1998, min_locations = 1e9)

  # assert
  expect_null(alerted)
})
