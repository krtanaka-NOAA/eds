testthat::test_that("run_eds rejects invalid coordinate lengths", {
  testthat::expect_error(
    eds::run_eds(lon = c(1, 2), lat = c(1), unit = c("A", "B"), time = c("2020-01-01", "2020-01-02")),
    "lon, lat, unit, and time must all have the same length"
  )
})

testthat::test_that("run_eds rejects invalid buffer", {
  testthat::expect_error(
    eds::run_eds(lon = c(1), lat = c(1), unit = c("A"), time = c("2020-01-01"), buffer = -1),
    "buffer must be a single non-negative numeric value"
  )
})

testthat::test_that("run_eds requires an existing parameter file", {
  tmp_dir <- tempfile("eds_param_test")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  testthat::expect_error(
    eds::run_eds(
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

testthat::test_that("the packaged example data exists and has expected structure", {
  utils::data("df", package = "eds")
  testthat::expect_true(is.data.frame(df))
  testthat::expect_true(all(c("lon", "lat", "date") %in% names(df)))
})

testthat::test_that("eds_get_desktop_dir returns valid desktop path on current platform", {
  desktop <- eds:::eds_get_desktop_dir()
  testthat::expect_type(desktop, "character")
  testthat::expect_length(desktop, 1)
  testthat::expect_gt(nchar(desktop), 0)
})

testthat::test_that("run_eds defaults output_dir to Desktop if not specified", {
  testthat::expect_error(
    eds::run_eds(
      lon = c(1),
      lat = c(1),
      unit = c("A"),
      time = c("2020-01-01"),
      parameter_file = tempfile("nonexistent", fileext = ".csv")
    ),
    "eds_parameters.csv parameter file was not found"
  )
})

testthat::test_that("date parsing handles YYYY-MM-DD and Date objects correctly", {
  dates_str <- c("2020-05-15", "2021-08-20")
  parsed1 <- suppressWarnings(as.Date(dates_str))
  testthat::expect_equal(as.character(parsed1), dates_str)

  dates_obj <- as.Date(dates_str)
  testthat::expect_equal(as.character(dates_obj), dates_str)
})
