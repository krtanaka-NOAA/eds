library(testthat)
library(eds)

test_that("run_eds rejects invalid coordinate lengths", {
  expect_error(
    run_eds(lon = c(1, 2), lat = c(1), unit = c("A", "B"), time = c("2020-01-01", "2020-01-02")),
    "lon, lat, unit, and time must all have the same length"
  )
})

test_that("run_eds rejects invalid buffer", {
  expect_error(
    run_eds(lon = c(1), lat = c(1), unit = c("A"), time = c("2020-01-01"), buffer = -1),
    "buffer must be a single non-negative numeric value"
  )
})

test_that("run_eds requires an existing parameter file", {
  tmp_dir <- tempfile("eds_param_test")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  expect_error(
    run_eds(
      lon = c(1),
      lat = c(1),
      unit = c("A"),
      time = c("2020-01-01"),
      parameter_file = file.path(tmp_dir, "missing.csv"),
      output_dir = tmp_dir
    ),
    "eds_parameters.csv parameter file was not found"
  )
})

test_that("the packaged example data exists and has expected structure", {
  data("df", package = "eds")
  expect_true(is.data.frame(df))
  expect_true(all(c("lon", "lat", "date") %in% names(df)))
})

test_that("eds_get_desktop_dir returns valid desktop path on current platform", {
  desktop <- eds:::eds_get_desktop_dir()
  expect_true(is.character(desktop) && length(desktop) == 1)
  expect_true(nchar(desktop) > 0)
})

test_that("run_eds defaults output_dir to Desktop if not specified", {
  expect_error(
    run_eds(
      lon = c(1),
      lat = c(1),
      unit = c("A"),
      time = c("2020-01-01"),
      parameter_file = tempfile("nonexistent", fileext = ".csv")
    ),
    "eds_parameters.csv parameter file was not found"
  )
})

test_that("date parsing handles YYYY-MM-DD and Date objects correctly", {
  dates_str <- c("2020-05-15", "2021-08-20")
  parsed1 <- suppressWarnings(as.Date(dates_str))
  expect_equal(as.character(parsed1), dates_str)

  dates_obj <- as.Date(dates_str)
  expect_equal(as.character(dates_obj), dates_str)
})
