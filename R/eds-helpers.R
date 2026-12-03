eds_supported_frequencies <- c(
  "Climatology", "Monthly", "14day", "8day", "5day", "Weekly", "Daily", "1hour"
)

eds_supported_summaries <- c("mean", "q05", "q95", "sd", "min", "max", "median", "sum")

eds_time_blocks <- function(start, end, block_days) {
  start <- as.Date(start)
  end <- as.Date(end)
  boundaries <- unique(c(seq(start, end, by = block_days), end))
  if (length(boundaries) == 1L) {
    return(data.frame(start = start, end = end))
  }
  # Share endpoints so nearest-grid matching cannot leave gaps between requests.
  data.frame(start = head(boundaries, -1L), end = tail(boundaries, -1L))
}

eds_griddap <- function(args) {
  if (is.null(args$store)) {
    probe_dir <- tempfile("eds_probe_")
    dir.create(probe_dir)
    on.exit(unlink(probe_dir, recursive = TRUE), add = TRUE)
    args$store <- rerddap::disk(path = probe_dir)
  }
  # rerddap can call quit() on curl failures, so isolate its process lifetime.
  callr::r(
    function(args) do.call(rerddap::griddap, args),
    args = list(args = args), libpath = .libPaths()
  )
}

eds_download_nc <- function(request, download = eds_griddap) {
  target <- request$target
  if (file.exists(target)) {
    return(target)
  }
  request$target <- NULL
  download_dir <- tempfile("eds_download_")
  dir.create(download_dir)
  on.exit(unlink(download_dir, recursive = TRUE), add = TRUE)
  staged_file <- tempfile("eds_", tmpdir = dirname(target), fileext = ".nc")
  on.exit(unlink(staged_file), add = TRUE)
  for (attempt in seq_len(3L)) {
    attempt_dir <- file.path(download_dir, as.character(attempt))
    dir.create(attempt_dir)
    args <- c(request, list(
      fmt = "nc", store = rerddap::disk(path = attempt_dir),
      read = FALSE, callopts = list(timeout = 300)
    ))
    result <- tryCatch(
      download(args),
      error = function(e) e
    )
    if (!inherits(result, "error")) {
      if (!file.copy(result$summary$filename, staged_file, overwrite = TRUE) ||
          !file.rename(staged_file, target)) {
        stop("Unable to copy downloaded NetCDF file to ", target, call. = FALSE)
      }
      return(target)
    }
    if (attempt < 3L) Sys.sleep(2)
  }
  stop(
    "Failed to download ", target, " after 3 attempts: ",
    conditionMessage(result),
    if (!is.null(result$stderr) && nzchar(result$stderr)) paste0("\n", result$stderr),
    call. = FALSE
  )
}

eds_download_requests <- function(requests, num_cores) {
  workers <- min(num_cores, length(requests))
  if (workers > 1L) {
    cluster <- parallel::makePSOCKcluster(workers)
    on.exit({
      parallel::stopCluster(cluster)
      foreach::registerDoSEQ()
    }, add = TRUE)
    doParallel::registerDoParallel(cluster)
  } else {
    foreach::registerDoSEQ()
  }
  foreach::foreach(
    request = requests, .packages = c("rerddap", "callr"),
    .export = c("eds_download_nc", "eds_griddap")
  ) %dopar% {
    eds_download_nc(request, download = eds_griddap)
  }
}

eds_validate_parameters <- function(parameters) {
  required_columns <- c("Dataset", "Download", "Frequency", "URL", "Dataset_ID", "Fields", "Summaries", "Mask")
  missing_columns <- setdiff(required_columns, names(parameters))
  if (length(missing_columns) > 0) {
    stop("The parameter file is missing required columns: ", paste(missing_columns, collapse = ", "), call. = FALSE)
  }

  parameters$Download <- toupper(trimws(as.character(parameters$Download)))
  if (any(is.na(parameters$Download)) || any(!parameters$Download %in% c("YES", "NO"))) {
    stop("Download must contain only YES or NO.", call. = FALSE)
  }

  selected <- parameters[parameters$Download == "YES", , drop = FALSE]
  if (nrow(selected) == 0) {
    stop("The parameter file does not select any datasets for download.", call. = FALSE)
  }

  invalid_frequency <- setdiff(unique(selected$Frequency), eds_supported_frequencies)
  if (length(invalid_frequency) > 0) {
    stop("Unsupported Frequency value(s): ", paste(invalid_frequency, collapse = ", "), call. = FALSE)
  }

  for (column in c("Dataset", "URL", "Dataset_ID", "Fields")) {
    if (any(is.na(selected[[column]]) | !nzchar(trimws(as.character(selected[[column]]))))) {
      stop("Selected datasets require a non-empty ", column, " value.", call. = FALSE)
    }
  }
  if (any(!grepl("^https?://", selected$URL))) {
    stop("Selected dataset URL values must begin with http:// or https://.", call. = FALSE)
  }

  mask <- tolower(trimws(as.character(selected$Mask)))
  if (any(is.na(mask) | !mask %in% c("true", "false", "t", "f", "1", "0", "yes", "no"))) {
    stop("Mask must contain logical values.", call. = FALSE)
  }

  time_series <- selected$Frequency != "Climatology"
  summaries <- selected$Summaries[time_series]
  if (any(is.na(summaries) | !nzchar(trimws(summaries)))) {
    stop("Non-climatology datasets require one or more summaries in the Summaries column.", call. = FALSE)
  }
  summary_names <- unique(trimws(unlist(strsplit(summaries, ";", fixed = TRUE))))
  unsupported_summaries <- setdiff(summary_names, eds_supported_summaries)
  if (length(unsupported_summaries) > 0) {
    stop("Unsupported summary function(s): ", paste(unsupported_summaries, collapse = ", "), call. = FALSE)
  }

  selected
}

eds_nearest_indices <- function(values, grid, buffer) {
  indices <- vapply(values, function(value) which.min(abs(grid - value)), integer(1))
  outside <- values < min(grid, na.rm = TRUE) - buffer | values > max(grid, na.rm = TRUE) + buffer
  indices[outside] <- NA_integer_
  indices
}

eds_match_indices <- function(observations, longitude, latitude, dates) {
  requested_longitude <- as.numeric(observations$lon)
  grid_longitude <- as.numeric(longitude)
  if (max(grid_longitude, na.rm = TRUE) > 180) {
    requested_longitude[requested_longitude < 0] <- requested_longitude[requested_longitude < 0] + 360
  }

  requested_date <- as.Date(observations$date_r)
  grid_dates <- as.Date(dates)
  longitude_buffer <- stats::median(abs(diff(grid_longitude)), na.rm = TRUE) / 2
  latitude_buffer <- stats::median(abs(diff(latitude)), na.rm = TRUE) / 2
  date_buffer <- stats::median(abs(diff(as.numeric(grid_dates))), na.rm = TRUE) / 2

  matched <- data.frame(
    x_i = eds_nearest_indices(requested_longitude, grid_longitude, longitude_buffer),
    y_j = eds_nearest_indices(as.numeric(observations$lat), as.numeric(latitude), latitude_buffer),
    t_k = eds_nearest_indices(as.numeric(requested_date), as.numeric(grid_dates), date_buffer)
  )

  valid <- stats::complete.cases(matched)
  audit <- data.frame(
    requested_lon = observations$lon[valid],
    requested_lat = observations$lat[valid],
    requested_date = requested_date[valid],
    matched_lon = grid_longitude[matched$x_i[valid]],
    matched_lat = as.numeric(latitude)[matched$y_j[valid]],
    matched_date = grid_dates[matched$t_k[valid]],
    spatial_distance_degrees = sqrt(
      (requested_longitude[valid] - grid_longitude[matched$x_i[valid]])^2 +
        (as.numeric(observations$lat[valid]) - as.numeric(latitude)[matched$y_j[valid]])^2
    ),
    temporal_offset_days = as.numeric(grid_dates[matched$t_k[valid]] - requested_date[valid])
  )

  list(indices = matched, audit = audit)
}

eds_window_starts <- function(time_index, timestep_days) {
  starts <- data.frame(
    DY01 = time_index,
    WK01 = time_index - (7 / timestep_days - 1),
    MO01 = round(time_index - (30.42 / timestep_days - 1)),
    MO03 = round(time_index - (91.25 / timestep_days - 1)),
    MO06 = round(time_index - (182.5 / timestep_days - 1)),
    YR01 = round(time_index - (365.25 / timestep_days - 1)),
    YR03 = round(time_index - (3 * 365.25 / timestep_days - 1)),
    YR05 = round(time_index - (5 * 365.25 / timestep_days - 1)),
    YR10 = round(time_index - (10 * 365.25 / timestep_days - 1))
  )
  starts[starts < 1] <- 1
  starts
}

eds_summary_function <- function(name) {
  switch(
    name,
    mean = function(x) mean(x, na.rm = TRUE),
    q05 = function(x) stats::quantile(x, 0.05, na.rm = TRUE, names = FALSE),
    q95 = function(x) stats::quantile(x, 0.95, na.rm = TRUE, names = FALSE),
    sd = function(x) stats::sd(x, na.rm = TRUE),
    min = function(x) min(x, na.rm = TRUE),
    max = function(x) max(x, na.rm = TRUE),
    median = function(x) stats::median(x, na.rm = TRUE),
    sum = function(x) sum(x, na.rm = TRUE)
  )
}

eds_summarize_timeseries <- function(raw_values, indices, window_starts, summaries, dataset) {
  window_names <- c("DY01", "WK01", "MO01", "MO03", "MO06", "YR01", "YR03", "YR05", "YR10")
  window_values <- lapply(window_names, function(window_name) {
    start_indices <- as.integer(window_starts[[window_name]])
    Map(
      function(x_index, y_index, start_index, end_index) {
        raw_values[x_index, y_index, start_index:end_index]
      },
      indices$x_i, indices$y_j, start_indices, indices$t_k
    )
  })
  names(window_values) <- window_names
  window_values$YR10YR01 <- Map(
    function(x_index, y_index, start_index, end_index) {
      raw_values[x_index, y_index, start_index:end_index]
    },
    indices$x_i, indices$y_j, as.integer(window_starts$YR10), as.integer(window_starts$YR01)
  )
  window_values$ALLB4 <- Map(
    function(x_index, y_index, end_index) raw_values[x_index, y_index, seq_len(end_index)],
    indices$x_i, indices$y_j, indices$t_k
  )

  results <- list()
  for (summary_name in summaries) {
    summary_function <- eds_summary_function(summary_name)
    for (window_name in names(window_values)) {
      column_name <- paste(summary_name, dataset, window_name, sep = "_")
      results[[column_name]] <- vapply(window_values[[window_name]], summary_function, numeric(1))
    }
  }
  as.data.frame(results, check.names = FALSE)
}

eds_get_desktop_dir <- function() {
  home <- path.expand("~")
  user_profile <- Sys.getenv("USERPROFILE")
  home_drive_path <- if (nzchar(Sys.getenv("HOMEDRIVE")) && nzchar(Sys.getenv("HOMEPATH"))) {
    paste0(Sys.getenv("HOMEDRIVE"), Sys.getenv("HOMEPATH"))
  } else ""

  bases <- unique(c(user_profile, home_drive_path, home))
  bases <- bases[nzchar(bases)]

  candidates <- c()
  for (base in bases) {
    candidates <- c(
      candidates,
      file.path(base, "Desktop"),
      file.path(base, "OneDrive", "Desktop"),
      file.path(base, "OneDrive - Personal", "Desktop")
    )
  }

  existing <- candidates[dir.exists(candidates)]
  if (length(existing) > 0) {
    return(normalizePath(existing[1], winslash = "/", mustWork = FALSE))
  }

  fallback <- file.path(home, "Desktop")
  normalizePath(fallback, winslash = "/", mustWork = FALSE)
}