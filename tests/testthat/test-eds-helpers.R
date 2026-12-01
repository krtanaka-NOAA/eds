testthat::test_that("parameter validation normalizes downloads and accepts valid rows", {
  parameters <- data.frame(
    Dataset = "SST",
    Download = " yes ",
    Frequency = "Daily",
    URL = "https://example.com/erddap/",
    Dataset_ID = "sst_id",
    Fields = "sst",
    Summaries = "mean;q05",
    Mask = "FALSE"
  )

  validated <- eds:::eds_validate_parameters(parameters)

  testthat::expect_identical(validated$Download, "YES")
  testthat::expect_identical(validated$Dataset_ID, "sst_id")
})

testthat::test_that("explicit datasets override Download flags", {
  parameters <- data.frame(
    Dataset = c("SST", "Waves"),
    Download = c("NO", "YES"),
    Frequency = c("Daily", "Daily"),
    URL = c("https://example.com/erddap/", "https://example.com/erddap/"),
    Dataset_ID = c("sst_id", "waves_id"),
    Fields = c("sst", "waves"),
    Summaries = c("mean", "mean"),
    Mask = c("FALSE", "FALSE")
  )

  selected <- eds:::eds_validate_parameters(parameters, datasets = "SST")

  testthat::expect_identical(selected$Dataset, "SST")
})

testthat::test_that("explicit datasets must be present in the parameter file", {
  parameters <- data.frame(
    Dataset = "SST",
    Download = "YES",
    Frequency = "Daily",
    URL = "https://example.com/erddap/",
    Dataset_ID = "sst_id",
    Fields = "sst",
    Summaries = "mean",
    Mask = "FALSE"
  )

  testthat::expect_error(
    eds:::eds_validate_parameters(parameters, datasets = "Waves"),
    "not in the parameter file"
  )
})

testthat::test_that("dataset listing returns unique values in file order", {
  parameter_file <- tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(Dataset = c("SST", "Waves", "SST")),
    parameter_file,
    row.names = FALSE
  )
  on.exit(unlink(parameter_file), add = TRUE)

  testthat::expect_identical(
    eds::eds_list_datasets(parameter_file),
    c("SST", "Waves")
  )
})

testthat::test_that("dataset listing rejects files without a Dataset column", {
  parameter_file <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(Name = "SST"), parameter_file, row.names = FALSE)
  on.exit(unlink(parameter_file), add = TRUE)

  testthat::expect_error(
    eds::eds_list_datasets(parameter_file),
    "must contain a 'Dataset' column"
  )
})

testthat::test_that("parameter table returns all or selected datasets", {
  parameter_file <- tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(
      Dataset = c("SST", "Waves", "SST"),
      Frequency = c("Daily", "Weekly", "Daily")
    ),
    parameter_file,
    row.names = FALSE
  )
  on.exit(unlink(parameter_file), add = TRUE)

  all_parameters <- eds::eds_parameter_table(parameter_file)
  selected_parameters <- eds::eds_parameter_table(parameter_file, "Waves")

  testthat::expect_equal(nrow(all_parameters), 3)
  testthat::expect_identical(selected_parameters$Dataset, "Waves")
  testthat::expect_identical(selected_parameters$Frequency, "Weekly")
})

testthat::test_that("parameter table rejects unknown datasets", {
  parameter_file <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(Dataset = "SST"), parameter_file, row.names = FALSE)
  on.exit(unlink(parameter_file), add = TRUE)

  testthat::expect_error(
    eds::eds_parameter_table(parameter_file, "Waves"),
    "not in the parameter file"
  )
})

testthat::test_that("parameter validation rejects unsupported summaries", {
  parameters <- data.frame(
    Dataset = "SST",
    Download = "YES",
    Frequency = "Daily",
    URL = "https://example.com/erddap/",
    Dataset_ID = "sst_id",
    Fields = "sst",
    Summaries = "mean;unsupported",
    Mask = "FALSE"
  )

  testthat::expect_error(
    eds:::eds_validate_parameters(parameters),
    "Unsupported summary function"
  )
})

testthat::test_that("ERDDAP errors include request context and the original error", {
  message <- eds:::eds_format_erddap_error(
    operation = "metadata request",
    dataset = "sst_id",
    url = "https://example.com/erddap/",
    error = simpleError("connection timed out"),
    unit = "MHI"
  )

  testthat::expect_match(message, "ERDDAP metadata request failed")
  testthat::expect_match(message, "Dataset: sst_id")
  testthat::expect_match(message, "Spatial unit: MHI")
  testthat::expect_match(message, "connection timed out")
  testthat::expect_match(message, "server may be unavailable")
})

testthat::test_that("manifest entries are preserved and matched", {
  manifest_path <- tempfile(fileext = ".json")
  manifest <- eds:::eds_read_manifest(manifest_path)
  metadata <- list(type = "timeseries_block", dataset_id = "sst", unit = "MHI")
  manifest <- eds:::eds_update_manifest(manifest, "SST/file.nc", metadata)
  eds:::eds_write_manifest(manifest, manifest_path)
  restored <- eds:::eds_read_manifest(manifest_path)

  testthat::expect_true(
    eds:::eds_manifest_matches(restored, "SST/file.nc", metadata)
  )
  testthat::expect_true(
    eds:::eds_manifest_matches(restored, "SST/file.nc", metadata)
  )
  testthat::expect_false(
    eds:::eds_manifest_matches(
      restored,
      "SST/file.nc",
      list(type = "timeseries_block", dataset_id = "other", unit = "MHI")
    )
  )
})

testthat::test_that("nearest grid matching handles out-of-range values", {
  indices <- eds:::eds_nearest_indices(c(0.1, 2.6, 5), c(0, 1, 2), buffer = 0.5)

  testthat::expect_equal(indices, c(1L, NA_integer_, NA_integer_))
})

testthat::test_that("hourly frequency uses one twenty-fourth of a day", {
  testthat::expect_equal(eds:::eds_frequency_timestep("1hour"), 1 / 24)
})

testthat::test_that("observation matching records matched coordinates and offsets", {
  observations <- data.frame(
    lon = c(-1, 1.1),
    lat = c(10, 10.1),
    date_r = as.Date(c("2020-01-01", "2020-01-03"))
  )

  matched <- eds:::eds_match_indices(
    observations,
    longitude = c(359, 1),
    latitude = c(10, 11),
    dates = as.Date(c("2020-01-01", "2020-01-03"))
  )

  testthat::expect_equal(matched$indices$x_i, c(1L, 2L))
  testthat::expect_equal(matched$indices$y_j, c(1L, 1L))
  testthat::expect_equal(matched$audit$temporal_offset_days, c(0, 0))
})

testthat::test_that("window starts are bounded by the first observation", {
  starts <- eds:::eds_window_starts(time_index = c(1, 5), timestep_days = 1)

  testthat::expect_true(all(starts >= 1))
  testthat::expect_equal(starts$DY01, c(1, 5))
})

testthat::test_that("time-series summaries are computed for each requested window", {
  raw_values <- array(c(1:5, 10:14), dim = c(2, 1, 5))
  indices <- data.frame(x_i = c(1L, 2L), y_j = c(1L, 1L), t_k = c(5L, 5L))
  window_starts <- data.frame(
    DY01 = c(5, 5), WK01 = c(1, 1), MO01 = c(1, 1), MO03 = c(1, 1),
    MO06 = c(1, 1), YR01 = c(1, 1), YR03 = c(1, 1), YR05 = c(1, 1),
    YR10 = c(1, 1)
  )

  summaries <- eds:::eds_summarize_timeseries(
    raw_values,
    indices,
    window_starts,
    summaries = c("mean", "max"),
    dataset = "SST"
  )

  testthat::expect_equal(summaries$mean_SST_DY01, c(13, 14))
  testthat::expect_equal(summaries$max_SST_ALLB4, c(13, 14))
  testthat::expect_equal(ncol(summaries), 22)
})
