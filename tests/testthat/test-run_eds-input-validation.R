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

test_that("run_eds rejects invalid download limits", {
  for (value in list(0, -1, 1.5, NA_real_, Inf, c(1, 2), "2")) {
    expect_error(
      run_eds(1, 1, "A", "2020-01-01", num_cores = value),
      "num_cores must be a single positive integer"
    )
    expect_error(
      run_eds(1, 1, "A", "2020-01-01", download_block_days = value),
      "download_block_days must be a single positive integer"
    )
  }
})

test_that("download blocks bound request spans and cover the entire date range", {
  start <- as.Date("2019-12-01")
  end <- as.Date("2021-01-15")
  blocks <- eds:::eds_time_blocks(start, end, 183L)
  expect_equal(blocks$start[1], start)
  expect_equal(tail(blocks$end, 1), end)
  expect_true(all(as.numeric(blocks$end - blocks$start) <= 183))
  expect_equal(head(blocks$end, -1), tail(blocks$start, -1))
  covered <- unique(do.call(c, Map(
    function(from, to) seq(from, to, by = "day"), blocks$start, blocks$end
  )))
  expect_equal(covered, seq(start, end, by = "day"))

  one_day <- eds:::eds_time_blocks(start, start, 183L)
  expect_equal(one_day, data.frame(start = start, end = start))
  exact <- eds:::eds_time_blocks(start, start + 366, 183L)
  expect_equal(nrow(exact), 2L)
})

test_that("NetCDF downloads are disk-only and preserve requested dates", {
  testthat::local_mocked_bindings(
    eds_griddap = function(args) do.call(rerddap::griddap, args),
    .package = "eds"
  )
  tmp_dir <- tempfile("eds_download_test")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  target <- file.path(tmp_dir, "A_dataset_2020-01-01_2020-07-02.nc")
  requested_time <- c("2020-01-01", "2020-07-02")
  calls <- 0L
  testthat::local_mocked_bindings(
    griddap = function(datasetx, url, fields, time, longitude, latitude,
                       fmt, store, read, callopts) {
      calls <<- calls + 1L
      expect_false(read)
      expect_equal(store$store, "disk")
      expect_equal(fmt, "nc")
      expect_equal(time, requested_time)
      file <- file.path(tmp_dir, "download.nc")
      file.create(file)
      list(summary = list(filename = file))
    },
    .package = "rerddap"
  )
  request <- list(
    datasetx = "dataset", url = "https://example.org/erddap/", fields = "sst",
    time = requested_time, longitude = c(-160, -159), latitude = c(20, 21),
    target = target
  )
  expect_equal(unlist(eds:::eds_download_requests(list(request), 1L)), target)
  expect_true(file.exists(target))
  expect_equal(eds:::eds_download_nc(request), target)
  expect_equal(calls, 1L)
})

test_that("failed downloads retain the underlying error and never report success", {
  testthat::local_mocked_bindings(
    eds_griddap = function(args) do.call(rerddap::griddap, args),
    .package = "eds"
  )
  calls <- 0L
  testthat::local_mocked_bindings(
    griddap = function(...) {
      calls <<- calls + 1L
      stop("HTTP 503: service unavailable")
    },
    .package = "rerddap"
  )
  target <- tempfile(fileext = ".nc")
  expect_error(
    eds:::eds_download_nc(list(datasetx = "dataset", target = target)),
    "after 3 attempts: HTTP 503: service unavailable"
  )
  expect_equal(calls, 3L)
  expect_false(file.exists(target))
})

test_that("socket workers return paths and are cleaned up on success and failure", {
  tmp_dir <- tempfile("eds_workers_test")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  paths <- file.path(tmp_dir, c("A.nc", "B.nc"))
  file.create(paths)
  requests <- lapply(paths, function(path) list(target = path))
  expect_equal(unlist(eds:::eds_download_requests(requests, 2L)), paths)
  expect_equal(foreach::getDoParWorkers(), 1L)

  # No dimensions: rerddap rejects this request before any network access.
  invalid <- list(datasetx = "dataset", target = file.path(tmp_dir, "missing.nc"))
  expect_error(
    eds:::eds_download_requests(list(invalid, invalid), 2L),
    "(?s)after 3 attempts:.*no dimension arguments passed", perl = TRUE
  )
  expect_equal(foreach::getDoParWorkers(), 1L)
})

test_that("run_eds merges only current blocks without losing overlapping timesteps", {
  testthat::local_mocked_bindings(
    eds_griddap = function(args) do.call(rerddap::griddap, args),
    .package = "eds"
  )
  tmp_dir <- tempfile("eds_merge_test")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  parameters <- data.frame(
    Dataset = c("Bathymetry", "Temperature"), Download = "YES",
    Frequency = c("Climatology", "Daily"), URL = "https://example.org/erddap/",
    Dataset_ID = c("bathymetry", "temperature"), Fields = c("z", "sst"),
    Summaries = c(NA, "mean"), Mask = FALSE
  )
  parameter_file <- file.path(tmp_dir, "parameters.csv")
  write.csv(parameters, parameter_file, row.names = FALSE)
  output <- file.path(tmp_dir, "eds_output")
  block_dir <- file.path(output, "Temperature", "Block_Level_Data")
  dir.create(block_dir, recursive = TRUE)
  # A stale block must not be selected just because its filename matches the unit.
  file.create(file.path(block_dir, "A_old_block.nc"))
  block_downloads <- 0L
  testthat::local_mocked_bindings(
    info = function(...) list(alldata = list(
      longitude = data.frame(attribute_name = "actual_range", value = "0,360"),
      NC_GLOBAL = data.frame(
        attribute_name = c("time_coverage_start", "time_coverage_end"),
        value = c("2020-01-01T00:00:00Z", "2020-01-06T00:00:00Z")
      )
    )),
    griddap = function(datasetx, longitude, latitude, fields, time = NULL, ...) {
      longitude_dim <- ncdf4::ncdim_def("longitude", "degrees_east", longitude)
      latitude_dim <- ncdf4::ncdim_def("latitude", "degrees_north", latitude)
      dims <- list(longitude_dim, latitude_dim)
      values <- rep(-100, 4)
      if (!is.null(time)) {
        if (!identical(time, c("last", "last"))) {
          block_downloads <<- block_downloads + 1L
        }
        dates <- if (identical(time, c("last", "last"))) {
          as.Date("2020-01-06")
        } else seq(as.Date(time[1]), as.Date(time[2]), by = "day")
        dims[[3]] <- ncdf4::ncdim_def("zlev", "m", 0)
        dims[[4]] <- ncdf4::ncdim_def(
          "time", "seconds since 1970-01-01T00:00:00Z", as.numeric(dates) * 86400
        )
        values <- rep(as.numeric(dates - as.Date("2020-01-01")) + 1, each = 4)
      }
      path <- tempfile(tmpdir = tmp_dir, fileext = ".nc")
      nc <- ncdf4::nc_create(path, ncdf4::ncvar_def(fields, "units", dims))
      ncdf4::ncvar_put(nc, fields, values)
      ncdf4::nc_close(nc)
      list(summary = list(filename = path))
    },
    .package = "rerddap"
  )
  run_eds(c(-159.9, -157.9), c(20.1, 20.1), c("A", "B"), rep("2020-01-06", 2),
          parameter_file = parameter_file, output_dir = output,
          num_cores = 1L, download_block_days = 2L)
  merged_path <- list.files(
    file.path(output, "Temperature", "Unit_Level_Data"), full.names = TRUE
  )
  expect_length(merged_path, 2L)
  nc <- ncdf4::nc_open(merged_path[1])
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  expect_equal(as.numeric(ncdf4::ncvar_get(nc, "time")), as.numeric(as.Date("2020-01-01") + 0:5) * 86400)
  expect_equal(dim(ncdf4::ncvar_get(nc, "sst", collapse_degen = FALSE)), c(2L, 2L, 6L))
  results <- read.csv(file.path(output, "eds_time.csv"))
  expect_equal(results$mean_Temperature_01dy, rep(6, 2))
  expect_equal(results$mean_Temperature_all_before, rep(3.5, 2))
  downloads_after_first_run <- block_downloads

  testthat::local_mocked_bindings(
    eds_get_desktop_dir = function() tmp_dir,
    .package = "eds"
  )
  run_eds(c(-159.9, -157.9), c(20.1, 20.1), c("A", "B"), rep("2020-01-06", 2))
  expect_equal(read.csv(file.path(output, "eds_time.csv")), results)
  expect_equal(read.csv(file.path(output, "eds_parameters.csv")), parameters)
  expect_equal(block_downloads, downloads_after_first_run)

  run_eds(c(-159.9, -157.9), c(20.1, 20.1), c("A", "B"), rep("2020-01-06", 2),
          parameter_file = file.path(output, ".", "eds_parameters.csv"),
          output_dir = output)
  expect_equal(read.csv(file.path(output, "eds_time.csv")), results)

  write.csv(parameters[2, ], parameter_file, row.names = FALSE)
  sst_output <- file.path(tmp_dir, "sst_only")
  run_eds(c(-159.9, -157.9), c(20.1, 20.1), c("A", "B"), rep("2020-01-06", 2),
          parameter_file = parameter_file, output_dir = sst_output,
          num_cores = 1L)
  expect_equal(read.csv(file.path(sst_output, "eds_time.csv")), results)
  climatology <- new.env()
  load(file.path(sst_output, "eds_clim.RData"), envir = climatology)
  expect_false("Bathymetry" %in% names(climatology$df_clim))

  run_eds(c(-159.9, -157.9), c(20.1, 20.1), c("A", "B"), rep("2020-01-06", 2),
          parameter_file = parameter_file, output_dir = output,
          num_cores = 1L)
  load(file.path(output, "eds_clim.RData"), envir = climatology)
  expect_false("Bathymetry" %in% names(climatology$df_clim))
})

test_that("abrupt ERDDAP process exits are caught and retries use fresh caches", {
  run_child <- callr::r
  caches <- character()
  testthat::local_mocked_bindings(
    r = function(func, args, ...) {
      caches <<- c(caches, args$args$store$path)
      run_child(function() {
        cat("Curl transport failure", file = stderr())
        quit(save = "no", status = 1L)
      })
    },
    .package = "callr"
  )
  target <- tempfile(fileext = ".nc")
  expect_error(
    eds:::eds_download_nc(list(datasetx = "dataset", target = target)),
    "(?s)after 3 attempts:.*Curl transport failure", perl = TRUE
  )
  expect_length(unique(caches), 3L)
  expect_false(any(dir.exists(caches)))
  expect_false(file.exists(target))
})
