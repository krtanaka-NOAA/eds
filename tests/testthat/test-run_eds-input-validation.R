testthat::test_that("run_eds rejects invalid coordinate lengths", {
  testthat::expect_error(
    eds::run_eds(lon = c(1, 2), lat = c(1), unit = c("A", "B"), time = c("2020-01-01", "2020-01-02"), output_dir = tempdir()),
    "lon, lat, unit, and time must all have the same length"
  )
})

testthat::test_that("run_eds rejects invalid buffer", {
  testthat::expect_error(
    eds::run_eds(lon = c(1), lat = c(1), unit = c("A"), time = c("2020-01-01"), buffer = -1, output_dir = tempdir()),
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
  utils::data("ncrmp_sites", package = "eds")
  testthat::expect_true(is.data.frame(ncrmp_sites))
  testthat::expect_true(all(c("lon", "lat", "date") %in% names(ncrmp_sites)))
})

testthat::test_that("the packaged site sample has the expected scope", {
  utils::data("sites_df", package = "eds")

  testthat::expect_equal(nrow(sites_df), 100)
  testthat::expect_true(all(sites_df$region == "MHI"))
  testthat::expect_true(all(sites_df$year %in% c("2017", "2018", "2019")))
})

testthat::test_that("the bundled parameter file is available", {
  parameter_file <- system.file("extdata", "eds_parameters.csv", package = "eds")

  testthat::expect_true(nzchar(parameter_file))
  testthat::expect_true(file.exists(parameter_file))
})

testthat::test_that("run_eds requires an explicit output directory", {
  testthat::expect_error(
    eds::run_eds(
      lon = 1,
      lat = 1,
      unit = "A",
      time = "2020-01-01",
      parameter_file = tempfile(fileext = ".csv")
    ),
    "argument \"output_dir\" is missing"
  )
})

testthat::test_that("run_eds validates output_dir", {
  testthat::expect_error(
    eds::run_eds(
      lon = c(1),
      lat = c(1),
      unit = c("A"),
      time = c("2020-01-01"),
      parameter_file = tempfile("nonexistent", fileext = ".csv"),
      output_dir = ""
    ),
    "output_dir must be a single non-empty character path"
  )
})

testthat::test_that("run_eds validates progress", {
  testthat::expect_error(
    eds::run_eds(
      lon = 1,
      lat = 1,
      unit = "A",
      time = "2020-01-01",
      output_dir = tempdir(),
      progress = NA
    ),
    "progress must be a single TRUE or FALSE value"
  )
})

testthat::test_that("date parsing handles YYYY-MM-DD and Date objects correctly", {
  dates_str <- c("2020-05-15", "2021-08-20")
  parsed1 <- suppressWarnings(as.Date(dates_str))
  testthat::expect_equal(as.character(parsed1), dates_str)

  dates_obj <- as.Date(dates_str)
  testthat::expect_equal(as.character(dates_obj), dates_str)
})
