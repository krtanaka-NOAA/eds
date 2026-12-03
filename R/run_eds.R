#' Run Environmental Data Synthesis (EDS)
#'
#' Downloads and processes environmental netCDF files based on provided parameters.
#' This function merges multiple netCDF files into a single file and extracts relevant
#' climatological and time-series data for specified geographic points.
#'
#' @param lon Numeric vector of longitudes for the data points.
#' @param lat Numeric vector of latitudes for the data points.
#' @param unit Character vector specifying the unit (e.g., island name) for each point.
#' @param time Vector of dates corresponding to each data point.
#' @param buffer Numeric value specifying the buffer distance for spatial operations. Default is 0.25.
#' @param parameter_file Optional path to a custom `eds_parameters.csv` file. If
#'   omitted, the package's bundled parameter file is used.
#' @param output_dir Output directory for generated files. Created recursively if
#'   it does not exist.
#' @param datasets Character vector of dataset names to process. The names must
#'   match the `Dataset` column in the parameter file.
#' @param force Logical; if `TRUE`, redownload existing artifacts even when their
#'   manifest metadata matches. Defaults to `FALSE`.
#' @param progress Logical; if `TRUE`, display a progress bar while processing
#'   datasets. Defaults to `TRUE`.
#' @param num_cores Positive integer limiting concurrent downloads. Defaults to half the detected cores, capped at four. Set to 1 for sequential downloads.
#' @param download_block_days Positive integer limiting the time span of each time-series download in days. Defaults to 183 (approximately six months).
#'
#' @return The function writes merged netCDF files and saves extracted climatological
#' and time-series data to the selected output directory. It returns `NULL` invisibly.
#'
#' @importFrom raster raster crs<- merge writeRaster as.data.frame shift crs extent rotate
#' @importFrom sp coordinates
#' @importFrom foreach foreach %dopar% %do%
#' @importFrom doParallel registerDoParallel stopImplicitCluster
#' @importFrom methods slot
#' @importFrom stats complete.cases quantile var
#' @importFrom utils head install.packages read.csv tail
#'
#' @export
run_eds = function(lon, lat, unit, time, buffer = 0.25,
                  parameter_file = NULL, output_dir = NULL, datasets,
                  force = FALSE, progress = TRUE,
                  num_cores = NULL, download_block_days = 183L) {

  # Local copies are exported to parallel workers for artifact validation.
  eds_manifest_key <- function(path, root) {
    path <- normalizePath(path, winslash = "/", mustWork = FALSE)
    root <- normalizePath(root, winslash = "/", mustWork = FALSE)
    prefix <- paste0(root, "/")
    if (startsWith(path, prefix)) substring(path, nchar(prefix) + 1) else path
  }
  eds_manifest_matches <- function(manifest, key, metadata) {
    entry <- manifest$artifacts[[key]]
    !is.null(entry) && identical(
      jsonlite::toJSON(entry, auto_unbox = TRUE, null = "null"),
      jsonlite::toJSON(metadata, auto_unbox = TRUE, null = "null")
    )
  }
  eds_check_existing_artifact <- function(path, key, metadata, manifest, force) {
    if (!file.exists(path) || force) return(FALSE)
    if (eds_manifest_matches(manifest, key, metadata)) return(TRUE)
    stop(
      "An existing EDS artifact does not match the requested parameters: ",
      path,
      ". Use force = TRUE to replace it.",
      call. = FALSE
    )
  }

  length_no_na = function(x){return(length(x[!is.na(x)]))}

  expanding_extract = function(r, SpDF, Dists = c(0, 500, 1000)){

    OutDF = data.frame(values = rep(NA, nrow(SpDF)),
                       Dist = rep(NA, nrow(SpDF)),
                       N = rep(NA, nrow(SpDF)))

    nDists = length(Dists)
    cnt = 1

    NAi = which(is.na(OutDF$values))
    NAsLeft = length(NAi) > 0

    while(cnt <= nDists & NAsLeft){

      NAi = which(is.na(OutDF$values))

      pull = raster::extract(x = r, y = SpDF[NAi, ],
                             buffer = Dists[cnt],
                             small = TRUE,
                             na.rm = TRUE)

      Nper = unlist(lapply(pull, length_no_na))

      OutDF$values[NAi] = unlist(lapply(pull, mean, na.rm = TRUE))
      OutDF$Dist[NAi] = Dists[cnt]
      OutDF$N[NAi] = Nper

      NAi = which(is.na(OutDF$values))
      NAsLeft = length(NAi) > 0

      cnt = cnt + 1
    }

    return(OutDF)

  }

  maskfun = function(x, na.rm = F, depth_threshold = -30, percent_threshold = 5){

    denom = length(x)
    numer = length(which(x > depth_threshold))
    outp = numer/denom

    if(outp > (percent_threshold/100)){
      return(NA)
    } else {
      return(1)
    }

  }

  merge_times_nc = function(filename1, filename2, variable_name, outfilename){

    file1  <- ncdf4::nc_open(filename1)
    file2  <- ncdf4::nc_open(filename2)

    # Just for one variable for now
    mat1 = ncdf4::ncvar_get(file1, variable_name)
    mat2 = ncdf4::ncvar_get(file2, variable_name)
    # Preserve longitude/latitude/time axes, not singleton depth axes.
    dim(mat1) = c(file1$dim$longitude$len, file1$dim$latitude$len, file1$dim$time$len)
    dim(mat2) = c(file2$dim$longitude$len, file2$dim$latitude$len, file2$dim$time$len)

    #Check for Temporal Overlap, remove any overlapping times from mat2
    t1 = ncdf4::ncvar_get(file1, "time")
    t2 = ncdf4::ncvar_get(file2, "time")

    tINT = intersect(t1, t2)

    if(length(tINT) > 0) {
      tINTi = match(tINT, t2)
      mat2 = mat2[, , -tINTi, drop = FALSE]
    }

    dat_new = abind::abind(mat1, mat2, along = 3)

    var <- file1$var[[variable_name]]

    #Get dimensions - Keep in Same Orientation as first input file
    DEC_LON=file1$dim$longitude$vals[1]>file1$dim$longitude$vals[2]
    Dx = ncdf4::ncdim_def("longitude", "degrees_east", sort(unique(c(file1$dim$longitude$vals, file2$dim$longitude$vals)), decreasing = DEC_LON))

    DEC_LAT=file1$dim$latitude$vals[1]>file1$dim$latitude$vals[2]
    Dy = ncdf4::ncdim_def("latitude", "degrees_north", sort(unique(c(file1$dim$latitude$vals, file2$dim$latitude$vals)), decreasing = DEC_LAT))

    DEC_T=file1$dim$time$vals[1]>file1$dim$time$vals[2]
    if (is.na(DEC_T) == T) DEC_T = FALSE
    Dt = ncdf4::ncdim_def("time", "seconds since 1970-01-01T00:00:00Z", sort(unique(c(file1$dim$time$vals, file2$dim$time$vals)), decreasing = DEC_T))

    file_new  <- ncdf4::nc_create(
      filename = outfilename,
      vars = ncdf4::ncvar_def(
        name = variable_name,
        units = var$units,
        dim = list(Dx, Dy, Dt)))

    ncdf4::ncvar_put(
      nc = file_new,
      varid = variable_name,
      vals = dat_new)

    ncdf4::nc_close(file1)
    ncdf4::nc_close(file2)
    ncdf4::nc_close(file_new)
  }

  merge_times_nc_list = function(infilenamelist, variable_name, outfilename){

    Nfiles = length(infilenamelist)

    if(Nfiles == 0){
      print("No files to join")
      return(1)
    } else if (Nfiles == 1){
      cat("Single filename provided, copying/renaming file.\n")
      file.copy(from = infilenamelist[[1]], to = outfilename, overwrite = TRUE)
      return(1)
    } else if (Nfiles == 2){
      cat("Two filenames provided, calling 'merge_times_nc'.\n")
      status = merge_times_nc(filename1 = infilenamelist[[1]],
                              filename2 = infilenamelist[[2]],
                              variable_name = variable_name,
                              outfilename = outfilename)
      return(1)
    } else if (Nfiles > 2){
      cat("More than two filenames provided, calling 'merge_times_nc' successively.\n")
      status = merge_times_nc(filename1 = infilenamelist[[1]],
                              filename2 = infilenamelist[[2]],
                              variable_name = variable_name,
                              outfilename = outfilename)

      for(i in 3:length(infilenamelist)){
        print(paste0("First ", i-1, " files merged.."))
        status = merge_times_nc(filename1 = outfilename,
                                filename2 = infilenamelist[[i]],
                                variable_name = variable_name,
                                outfilename = outfilename)
      }
      print(paste0("All ", Nfiles, " complete. Written to ", outfilename))
    }
  }

  points_in_polys = function(pts.x, pts.y, bb){

    nbox = nrow(bb)
    npts = length(pts.x)
    InMat = matrix(0, ncol = nbox, nrow = npts)
    colnames(InMat) = bb$unit
    DataISL = rep("NONE_ASSIGNED", npts)

    for(i in 1:nbox){
      InMat[,i] = sp::point.in.polygon(pts.x,
                                      pts.y,
                                      bb[i,c("x_min","x_max","x_max","x_min")],
                                      bb[i,c("y_min","y_min","y_max","y_max")])
      DataISL[which(InMat[,i] >= 1)] = as.vector(bb$unit[i])
    }

    out = list(DataISL,InMat)
    names(out) = c("DATA_UNIT","IN_MATRIX")

    return(out)
  }

  xyt_to_ijk = function(xyt_df, x_grid, y_grid, t_grid, lon, lat, t){

    xyt_df = data.frame(x = as.numeric(xyt_df[, 1]),
                        y = as.numeric(xyt_df[, 2]),
                        t = as.Date(xyt_df[, 3]))

    xyt_df$x[xyt_df$x > 180] = xyt_df$x[xyt_df$x > 180] - 360

    x_grid = as.numeric(x_grid)
    x_grid[x_grid>180] = x_grid[x_grid > 180] - 360
    y_grid = as.numeric(y_grid)
    t_grid = as.Date(t_grid)

    n_pts = nrow(xyt_df)
    n_xg = length(x_grid)
    n_yg = length(y_grid)
    n_tg = length(t_grid)

    x_buffer = mean(diff(lon))/2
    y_buffer = mean(diff(lat))/2
    t_buffer = mean(diff(t))/2

    #X Match
    x_gMat = outer(rep(1, n_pts), x_grid)
    x_pMat = outer(xyt_df$x, rep(1, n_xg))
    x_i = apply(abs(x_pMat-x_gMat), 1, which.min)
    oob_x = which(xyt_df$x < (min(x_grid, na.rm = T) - x_buffer) | xyt_df$x > (max(x_grid, na.rm = T) + x_buffer))
    x_i[oob_x] = NA

    #Y Match
    y_gMat = outer(rep(1, n_pts), y_grid)
    y_pMat = outer(xyt_df$y, rep(1, n_yg))
    y_j = apply(abs(y_pMat-y_gMat), 1, which.min)
    oob_y = which(xyt_df$y < (min(y_grid, na.rm = T) - y_buffer) | xyt_df$y > (max(y_grid, na.rm = T) + y_buffer))
    y_j[oob_y] = NA

    #T Match
    t_gMat = outer(rep(1, n_pts), t_grid)
    t_pMat = outer(xyt_df$t, rep(1, n_tg))
    t_k = apply(abs(t_pMat-t_gMat), 1, which.min)
    oob_t = which(xyt_df$t < (min(t_grid, na.rm = T) - t_buffer) | xyt_df$t > (max(t_grid, na.rm = T) + t_buffer))
    t_k[oob_t] = NA

    ijk = data.frame(x_i, y_j, t_k)

    return(ijk)
  }

  na_stack_count = function(x){
    return(length(which(is.na(x))))
  }

  q05 = function(x, na.rm = T){
    return(quantile(x, .05, na.rm = T))
  }

  q95 = function(x, na.rm = T){
    return(quantile(x, .95, na.rm = T))
  }

  if (!is.numeric(lon) || !is.numeric(lat)) {
    stop("Invalid input parameters: lon and lat must be numeric vectors.")
  }

  if (length(lon) != length(lat) || length(lon) != length(unit) || length(lon) != length(time)) {
    stop("lon, lat, unit, and time must all have the same length.")
  }

  if (!is.character(unit) && !is.factor(unit)) {
    stop("Invalid input parameters: unit must be a character or factor vector.")
  }

  unit <- as.character(unit)
  if (!is.numeric(buffer) || length(buffer) != 1 || is.na(buffer) || buffer < 0) {
    stop("buffer must be a single non-negative numeric value.")
  }

  if (is.null(num_cores)) {
    detected_cores <- parallel::detectCores()
    num_cores <- if (is.na(detected_cores)) 1L else min(4L, max(1L, floor(detected_cores / 2)))
  }
  for (name in c("num_cores", "download_block_days")) {
    value <- get(name)
    if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
        value < 1 || value != floor(value)) {
      stop(name, " must be a single positive integer.", call. = FALSE)
    }
  }

  if (!is.character(datasets) || length(datasets) == 0 || any(is.na(datasets)) ||
      any(!nzchar(trimws(datasets)))) {
    stop("datasets must be a non-empty character vector.", call. = FALSE)
  }

  required_packages <- c(
    "callr", "rerddap", "readr", "ncdf4", "raster", "lubridate", "abind", "plyr",
    "dplyr", "doParallel", "foreach", "sp", "magrittr", "tidyselect"
  )

  missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages) > 0) {
    stop(
      "Missing required package(s): ",
      paste(missing_packages, collapse = ", "),
      ". Install them before running run_eds().",
      call. = FALSE
    )
  }

  select = dplyr::select

  if (!is.character(output_dir) || length(output_dir) != 1 ||
      is.na(output_dir) || !nzchar(output_dir)) {
    stop("output_dir must be a single non-empty character path.", call. = FALSE)
  }

  if (!is.logical(force) || length(force) != 1 || is.na(force)) {
    stop("force must be a single TRUE or FALSE value.", call. = FALSE)
  }

  if (!is.logical(progress) || length(progress) != 1 || is.na(progress)) {
    stop("progress must be a single TRUE or FALSE value.", call. = FALSE)
  }

  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  if (!dir.exists(output_dir)) {
    if (!dir.create(output_dir, recursive = TRUE)) {
      stop("Could not create output_dir: ", output_dir, call. = FALSE)
    }
  }

  if (is.null(parameter_file)) {
    parameter_file <- system.file(
      "extdata",
      "eds_parameters.csv",
      package = "eds"
    )

    if (!nzchar(parameter_file)) {
      stop("The bundled eds_parameters.csv file could not be found.", call. = FALSE)
    }
  }

  if (is.null(parameter_file) || !file.exists(parameter_file)) {
    stop(
      "The eds_parameters.csv parameter file was not found. Provide parameter_file = 'path/to/eds_parameters.csv'.",
      call. = FALSE
    )
  }

  parameter_file <- normalizePath(parameter_file, winslash = "/", mustWork = TRUE)
  destination_path <- normalizePath(
    file.path(output_dir, "eds_parameters.csv"), winslash = "/", mustWork = FALSE
  )
  if (parameter_file != destination_path) {
    if (!file.copy(from = parameter_file, to = destination_path, overwrite = TRUE)) {
      stop("Unable to copy the parameter file to ", destination_path, call. = FALSE)
    }
  }
  eds_path <- output_dir
  manifest_path <- file.path(eds_path, "eds_manifest.json")
  manifest <- eds_read_manifest(manifest_path)

  ParamDF <- readr::read_csv(destination_path, show_col_types = FALSE)
  ParamDF <- eds_validate_parameters(ParamDF, datasets = datasets)

  uP <- unique(ParamDF$Dataset)
  selected_datasets <- uP

  df <- as.data.frame(list(lon = lon, lat = lat, unit = unit, date_r = time))
  df <- df[!is.na(df$lon) & !is.na(df$lat) & !is.na(df$date_r), , drop = FALSE]

  df_dates <- suppressWarnings(as.Date(df$date_r))
  if (any(is.na(df_dates))) {
    df_dates <- suppressWarnings(as.Date(lubridate::parse_date_time(df$date_r, orders = c("ymd", "mdy", "dmy", "ymd HMS", "mdy HMS"), tz = "UTC")))
  }
  df$date_r <- df_dates

  df$unit <- gsub(" ", "_", as.character(df$unit))

  boxes <- stats::aggregate(
    cbind(lon, lat) ~ unit,
    data = df,
    FUN = function(x) x
  )
  boxes <- data.frame(
    unit = unique(df$unit),
    x_min = vapply(unique(df$unit), function(u) min(df$lon[df$unit == u]) - buffer, numeric(1)),
    x_max = vapply(unique(df$unit), function(u) max(df$lon[df$unit == u]) + buffer, numeric(1)),
    y_min = vapply(unique(df$unit), function(u) min(df$lat[df$unit == u]) - buffer, numeric(1)),
    y_max = vapply(unique(df$unit), function(u) max(df$lat[df$unit == u]) + buffer, numeric(1)),
    stringsAsFactors = FALSE
  )
  boxes$x_min <- round(boxes$x_min, 2)
  boxes$x_max <- round(boxes$x_max, 2)
  boxes$y_min <- round(boxes$y_min, 2)
  boxes$y_max <- round(boxes$y_max, 2)

  df_frame <- data.frame(unit = unique(df$unit), stringsAsFactors = FALSE)
  bbox <- merge(boxes, df_frame, by = "unit", all = TRUE)
  bbox$unit <- gsub(" ", "_", bbox$unit)

  uI <- unique(bbox$unit)

  ### download ERDDAP netCDF files ###
  cat("\nEDS is currently downloading netCDF files...\n")

  dataset_indices <- if (progress) {
    cli::cli_progress_along(uP, name = "Processing datasets")
  } else {
    seq_along(uP)
  }

  for (iP in dataset_indices){

    thisp <- ParamDF[ParamDF$Dataset == uP[iP], , drop = FALSE]
    cat(paste0("Downloading ", thisp$Dataset, "\n"))

    thisinfo <- tryCatch({
      rerddap::info(datasetid = thisp$Dataset_ID, url = thisp$URL, callopts = list(timeout = 30))
    }, error = function(e) {
      cat(eds_format_erddap_error(
        operation = "metadata request",
        dataset = thisp$Dataset_ID,
        url = thisp$URL,
        error = e
      ), "\n")
      return(NULL)
    })

    if (is.null(thisinfo)) {
      cat("Skipping this dataset.\n")
      next
    }

    longinfo = thisinfo$alldata$longitude
    longrange = longinfo[which(longinfo$attribute_name == "actual_range"), "value"]
    longrange_num = as.numeric(unlist(strsplit(longrange, ",")))

    if (min(longrange_num) < 0){ long180or360 = 180 } else { long180or360 = 360 }

    if (thisp$Frequency == "Climatology"){

      paramoutpath = file.path(eds_path, uP[iP])
      if (!dir.exists(paramoutpath)) dir.create(paramoutpath, recursive = T)

      pib_path = file.path(paramoutpath, "Block_Level_Data")
      if (!dir.exists(pib_path)) dir.create(pib_path)

      # num_cores <- min(4, max(1, parallel::detectCores()/2))
        num_cores <- 1
      doParallel::registerDoParallel(cores = num_cores)

      indices <- seq_along(uI)

      foreach::foreach(
        ii = indices,
        .packages = c("rerddap"),
        .export = c(
          "eds_manifest_key",
          "eds_manifest_matches",
          "eds_check_existing_artifact"
        )
      ) %dopar% {

        this_unit <- subset(bbox, unit == uI[ii])

        lon_vals <- as.numeric(c(this_unit$x_min, this_unit$x_max))
        if (long180or360 == 360) {
          thislong <- ifelse(lon_vals < 0, lon_vals + 360, lon_vals)
        } else {
          thislong <- lon_vals
        }

        # Clean Numeric Vectors explicitly sorted
        thislong_vec <- sort(as.numeric(thislong))
        thislat_vec <- sort(as.numeric(c(this_unit$y_min, this_unit$y_max)))

        targetfilename <- file.path(pib_path, paste0(this_unit$unit, "_", thisp$Dataset, ".nc"))

        metadata <- list(
          type = "climatology_unit",
          dataset = as.character(thisp$Dataset),
          dataset_id = as.character(thisp$Dataset_ID),
          url = as.character(thisp$URL),
          fields = as.character(thisp$Fields),
          unit = as.character(this_unit$unit),
          longitude = thislong_vec,
          latitude = thislat_vec,
          buffer = buffer
        )
        artifact_key <- eds_manifest_key(targetfilename, eds_path)

        if (!eds_check_existing_artifact(targetfilename, artifact_key, metadata, manifest, force)) {
          tryCatch({
            thisIP <- rerddap::griddap(
              datasetx  = thisp$Dataset_ID,
              url       = thisp$URL,
              fields    = thisp$Fields,
              longitude = thislong_vec,
              latitude  = thislat_vec,  # FIXED
              fmt       = "nc",
              store     = rerddap::disk(path = pib_path),
              callopts  = list(timeout = 60)
            )
            file.rename(thisIP$summary$filename, targetfilename)
            cat(paste0("Spatial unit ", this_unit$unit, " written to disk. ", ii, " of ", length(uI), "\n"))
          }, error = function(e) {
            cat(eds_format_erddap_error(
              operation = "spatial data request",
              dataset = thisp$Dataset_ID,
              url = thisp$URL,
              error = e,
              unit = this_unit$unit
            ), "\nSkipping this spatial unit.\n")
          })
        }
      }

      stopImplicitCluster()

      for (unit_name in uI) {
        unit_data <- subset(bbox, unit == unit_name)
        unit_lon <- as.numeric(c(unit_data$x_min, unit_data$x_max))
        if (long180or360 == 360) unit_lon <- ifelse(unit_lon < 0, unit_lon + 360, unit_lon)
        unit_file <- file.path(pib_path, paste0(unit_name, "_", thisp$Dataset, ".nc"))
        if (file.exists(unit_file)) {
          unit_metadata <- list(
            type = "climatology_unit",
            dataset = as.character(thisp$Dataset),
            dataset_id = as.character(thisp$Dataset_ID),
            url = as.character(thisp$URL),
            fields = as.character(thisp$Fields),
            unit = as.character(unit_name),
            longitude = sort(unit_lon),
            latitude = sort(as.numeric(c(unit_data$y_min, unit_data$y_max))),
            buffer = buffer
          )
          manifest <- eds_update_manifest(
            manifest,
            eds_manifest_key(unit_file, eds_path),
            unit_metadata
          )
        }
      }

      cat(paste0("Completed ", thisp$Dataset, ". Check: ", length(uI), " units data present.\n"))

      MergedRasterFileName = file.path(paramoutpath, paste0(uP[iP], "_all_units.nc"))

      merged_metadata <- list(
        type = "climatology_merged",
        dataset = as.character(thisp$Dataset),
        units = as.character(uI),
        buffer = buffer
      )
      merged_key <- eds_manifest_key(MergedRasterFileName, eds_path)

      if (!eds_check_existing_artifact(MergedRasterFileName, merged_key, merged_metadata, manifest, force)){
        cat(paste0("Completed each unit. Merging netCDF files now...\n"))
        ILnc = list.files(pib_path, pattern = "*.nc", full.names = T)

        if (length(ILnc) > 0) {
          raster_list <- lapply(ILnc, function(nc_file) {
            r <- raster::raster(nc_file)
            crs(r) <- "+proj=longlat +datum=WGS84"
            return(r)
          })

          r <- do.call(merge, c(raster_list, fun = mean))

          raster::writeRaster(x = r,
                              filename = MergedRasterFileName,
                              format = "CDF",
                              overwrite = T)
        }
      }
      if (file.exists(MergedRasterFileName)) {
        manifest <- eds_update_manifest(manifest, merged_key, merged_metadata)
      }
      cat(paste0("Completed ", thisp$Dataset, ". Check: all units merged netCDF file present.\n"))
    }

    if (thisp$Frequency != "Climatology"){

      paramoutpath = file.path(eds_path, uP[iP])
      if (!dir.exists(paramoutpath)) dir.create(paramoutpath, recursive = T)

      pib_path = file.path(paramoutpath, "Block_Level_Data")
      if (!dir.exists(pib_path)) dir.create(pib_path)

      for (ii in seq_along(uI)){

        this_unit <- subset(bbox, unit == uI[ii])

        targetfilename <- file.path(pib_path, paste0(this_unit$unit, "_", thisp$Dataset_ID, ".nc"))

        probe_metadata <- list(
          type = "timeseries_probe",
          dataset = as.character(thisp$Dataset),
          dataset_id = as.character(thisp$Dataset_ID),
          url = as.character(thisp$URL),
          fields = as.character(thisp$Fields),
          frequency = as.character(thisp$Frequency),
          unit = as.character(this_unit$unit),
          longitude = sort(as.numeric(c(this_unit$x_min, this_unit$x_max))),
          latitude = sort(as.numeric(c(this_unit$y_min, this_unit$y_max))),
          buffer = buffer
        )
        probe_key <- eds_manifest_key(targetfilename, eds_path)

        if (eds_check_existing_artifact(targetfilename, probe_key, probe_metadata, manifest, force)) {
          cat(paste0("NetCDF file for ", this_unit$unit, " already exists. Skipping...\n"))
          next
        }

        lon_vals <- as.numeric(c(this_unit$x_min, this_unit$x_max))
        if (long180or360 == 360) {
          thislong <- ifelse(lon_vals < 0, lon_vals + 360, lon_vals)
        } else {
          thislong <- lon_vals
        }

        # Vector format for standard download
        thislong_vec <- sort(as.numeric(thislong))
        thislat_vec <- sort(as.numeric(c(this_unit$y_min, this_unit$y_max)))

        cat(paste0("Processing unit ", this_unit$unit, " (", ii, " of ", length(uI), ")... "))

        test_ok <- tryCatch({
          eds_griddap(list(
            datasetx  = thisp$Dataset_ID,
            url       = thisp$URL,
            fields    = trimws(thisp$Fields),
            time      = c('last', 'last'),
            longitude = thislong_vec,
            latitude  = thislat_vec,
            read      = FALSE,
            callopts  = list(timeout = 30)
          ))
        }, error = function(e) {
          cat("\n", eds_format_erddap_error(
            operation = "time-series request",
            dataset = thisp$Dataset_ID,
            url = thisp$URL,
            error = e,
            unit = this_unit$unit
          ), "\n", sep = "")
          return(NULL)
        })

        if (is.null(test_ok)) {
          cat("Skipping this spatial unit.\n")
          next
        }

        NCG = thisinfo$alldata$NC_GLOBAL

        timestep <- eds_frequency_timestep(thisp$Frequency)

        ts_start_df <- NCG[NCG$attribute_name == "time_coverage_start", c("value"), drop = FALSE]
        ts_start_df$value <- substring(ts_start_df$value, 1, 10)
        ds_start <- as.Date(lubridate::parse_date_time(ts_start_df$value, orders = c("ymd", "mdy", "dmy"), tz = "UTC"))

        ts_end_df <- NCG[NCG$attribute_name == "time_coverage_end", c("value"), drop = FALSE]
        ts_end_df$value <- substring(ts_end_df$value, 1, 10)
        ds_end <- as.Date(lubridate::parse_date_time(ts_end_df$value, orders = c("ymd", "mdy", "dmy"), tz = "UTC"))

        # Restrict time window to observation dates + 10.5 year lookback window (3835 days)
        user_min_date <- min(df$date_r, na.rm = TRUE)
        user_max_date <- max(df$date_r, na.rm = TRUE)

        req_start <- max(ds_start, user_min_date - 3835)
        req_end <- min(ds_end, user_max_date)

        if (is.na(req_start) || is.na(req_end) || req_start > req_end) {
          req_start <- ds_start
          req_end <- ds_end
        }

        ts_start <- lubridate::parse_date_time(format(req_start, "%Y-%m-%d"), orders = "ymd", tz = "UTC")
        ts_end <- lubridate::parse_date_time(format(req_end, "%Y-%m-%d"), orders = "ymd", tz = "UTC")

        total_timesteps = as.numeric(round((ts_end - ts_start)/timestep, 0))

        # Keep time-series requests to at most approximately six months so
        # that ERDDAP responses remain manageable.
        block_days <- 183
        Nblocks <- ceiling(as.numeric(ts_end - ts_start, units = "days") / block_days)

        if (Nblocks %% 1 != 0 || Nblocks < 1) {
          Nblocks <- max(1, ceiling(Nblocks))
        }

        block_step <- (ts_end - ts_start) / Nblocks

        # Temporary diagnostic setting: run time-series blocks sequentially.
        # Add back parallel processing after diagnosis:
        # num_cores <- min(4, max(1, parallel::detectCores()/2))
        num_cores <- 1L
        doParallel::registerDoParallel(cores = num_cores)

        indices <- 1:Nblocks
        blockI <- 0L

        # Parallel version retained for later:
        # foreach::foreach(
        #   blockI = indices,
        #   .packages = c("lubridate", "rerddap"),
        #   .export = c(
        #     "eds_manifest_key",
        #     "eds_manifest_matches",
        #     "eds_check_existing_artifact"
        #   )
        # ) %dopar% {

        # Sequential diagnostic execution; restore %dopar% above for parallel processing later.
        foreach::foreach(
          blockI = indices,
          .packages = c("lubridate", "rerddap"),
          .export = c(
            "eds_manifest_key",
            "eds_manifest_matches",
            "eds_check_existing_artifact"
          )
        ) %do% {

          this_start = lubridate::floor_date(ts_start + (blockI-1) * block_step, unit = "day")
          if (blockI > 1) this_start = this_start + lubridate::days(1)

          this_end = lubridate::floor_date(ts_start + ((blockI) * block_step) - timestep, unit = "day")
          if (this_end > ts_end | blockI == Nblocks) this_end = ts_end

          targetfilename = file.path(pib_path, paste0(this_unit$unit, "_", thisp$Dataset, "_", this_start, "_", this_end, ".nc"))

          this_start_val = as.character(lubridate::floor_date(ts_start + (blockI-1) * block_step, unit = "day"))
          this_end_val   = as.character(lubridate::floor_date(ts_start + ((blockI) * block_step) - timestep, unit = "day"))

          block_metadata = list(
            type = "timeseries_block",
            dataset = as.character(thisp$Dataset),
            dataset_id = as.character(thisp$Dataset_ID),
            url = as.character(thisp$URL),
            fields = as.character(thisp$Fields),
            frequency = as.character(thisp$Frequency),
            unit = as.character(this_unit$unit),
            start = this_start_val,
            end = this_end_val,
            longitude = thislong_vec,
            latitude = thislat_vec,
            buffer = buffer
          )
          block_key = eds_manifest_key(targetfilename, eds_path)

          if (!eds_check_existing_artifact(targetfilename, block_key, block_metadata, manifest, force)) {

            continue_loop = TRUE
            retry_count = 0
            last_error = NULL

            while(continue_loop && retry_count < 3) {
              tryCatch({
                thisIP = rerddap::griddap(
                  datasetx  = thisp$Dataset_ID,
                  url       = thisp$URL,
                  fields    = c(thisp$Fields),
                  time      = c(this_start_val, this_end_val),
                  longitude = thislong_vec,
                  latitude  = thislat_vec,
                  fmt       = "nc",
                  store     = rerddap::disk(path = pib_path),
                  # Keep the NetCDF on disk; loading each block into R can
                  # accumulate memory across the historical downloads.
                  read      = FALSE,
                  callopts  = list(timeout = 120)
                )
                downloaded_file <- thisIP$summary$filename
                nc <- ncdf4::nc_open(downloaded_file)
                ncdf4::nc_close(nc)
                rm(nc)
                continue_loop = FALSE
                file.rename(downloaded_file, targetfilename)
                rm(downloaded_file)
                rm(thisIP)
                gc()

              }, error = function(e) {
                retry_count <- retry_count + 1
                last_error <<- conditionMessage(e)
                Sys.sleep(2)
              })
            }

            if (continue_loop) {
              cat(paste0(
                "ERDDAP block download failed after 3 attempts.\n",
                "Dataset: ", thisp$Dataset_ID, "\n",
                "Server: ", thisp$URL, "\n",
                "Spatial unit: ", this_unit$unit, "\n",
                "Block: ", blockI, "\n",
                "Original error: ", last_error, "\n",
                "The ERDDAP server may be unavailable, the request may have timed out, ",
                "or the dataset request may be invalid.\n"
              ))
            }
          }
        }

        doParallel::stopImplicitCluster()

        block_metadata <- list(
          type = "timeseries_block",
          dataset = as.character(thisp$Dataset),
          dataset_id = as.character(thisp$Dataset_ID),
          url = as.character(thisp$URL),
          fields = as.character(thisp$Fields),
          frequency = as.character(thisp$Frequency),
          unit = as.character(this_unit$unit),
          longitude = thislong_vec,
          latitude = thislat_vec,
          buffer = buffer
        )
        for (block_index in indices) {
          block_start <- lubridate::floor_date(
            ts_start + (block_index - 1) * block_step,
            unit = "day"
          )
          block_end <- lubridate::floor_date(
            ts_start + block_index * block_step - timestep,
            unit = "day"
          )
          if (block_end > ts_end || block_index == Nblocks) block_end <- ts_end
          block_file <- file.path(
            pib_path,
            paste0(this_unit$unit, "_", thisp$Dataset, "_", block_start, "_", block_end, ".nc")
          )
          if (file.exists(block_file)) {
            block_entry <- block_metadata
            block_entry$start <- as.character(lubridate::floor_date(
              ts_start + (block_index - 1) * block_step,
              unit = "day"
            ))
            block_entry$end <- as.character(lubridate::floor_date(
              ts_start + block_index * block_step - timestep,
              unit = "day"
            ))
            if (as.Date(block_entry$end) > as.Date(ts_end) || block_index == Nblocks) {
              block_entry$end <- as.character(ts_end)
            }
            manifest <- eds_update_manifest(
              manifest,
              eds_manifest_key(block_file, eds_path),
              block_entry
            )
          }
        }

        cat(paste0("Completed ", thisp$Dataset, ". Check: ", Nblocks, " blocks present for ", this_unit$unit, ". ", ii, " of ", length(uI), " units.\n"))

        pi_path = file.path(paramoutpath, "Unit_Level_Data")
        if (!dir.exists(pi_path)) dir.create(pi_path)

        outfile = file.path(pi_path, paste0(this_unit$unit, "_", thisp$Dataset, "_", lubridate::floor_date(ts_start, unit = "day"), "_", lubridate::floor_date(ts_end, unit = "day"), ".nc"))
        if (file.exists(outfile)) {
          cat("Merged time-series file already exists. Skipping downloads...\n")
          next
        }

        blocks <- eds_time_blocks(ts_start, ts_end, download_block_days)
        Nblocks <- nrow(blocks)
        requests <- lapply(seq_len(Nblocks), function(blockI) {
          this_start <- as.character(blocks$start[blockI])
          this_end <- as.character(blocks$end[blockI])
          list(
            datasetx = thisp$Dataset_ID, url = thisp$URL, fields = thisp$Fields,
            time = c(this_start, this_end),
            longitude = thislong_vec, latitude = thislat_vec,
            target = file.path(pib_path, paste0(
              this_unit$unit, "_", thisp$Dataset, "_", this_start, "_", this_end, ".nc"
            ))
          )
        })
        block_files <- unlist(eds_download_requests(requests, num_cores), use.names = FALSE)

        cat(paste0("Completed ", thisp$Dataset, ". Check: ", Nblocks, " blocks present for ", this_unit$unit, ". ", ii, " of ", length(uI), " units.\n"))

        merged_metadata = list(
          type = "timeseries_merged",
          dataset = as.character(thisp$Dataset),
          dataset_id = as.character(thisp$Dataset_ID),
          frequency = as.character(thisp$Frequency),
          unit = as.character(this_unit$unit),
          start = as.character(ts_start),
          end = as.character(ts_end),
          buffer = buffer
        )
        merged_key = eds_manifest_key(outfile, eds_path)

        if(!eds_check_existing_artifact(outfile, merged_key, merged_metadata, manifest, force)){
          AllBlock = list.files(pib_path, full.names = T, pattern = this_unit$unit)

          if(length(AllBlock) > 0) {
            out = merge_times_nc_list(infilenamelist = as.list(AllBlock),
                                      variable_name = thisp$Fields,
                                      outfilename = outfile)
          }
        }
        if (file.exists(outfile)) {
          manifest <- eds_update_manifest(manifest, merged_key, merged_metadata)
        }
        cat(paste0("Completed ", thisp$Dataset, ". Merged .nc time-series present for ", this_unit$unit, ".\n"))
      }
    }
  }

  ### extract climatology ###
  cat("\nEDS is currently extracting climatological data...\n")

  df_sp = df[,c("lon", "lat", "unit")]
  df_sp$lon = ifelse(df_sp$lon < 0, df_sp$lon + 360, df_sp$lon)
  df_sp = df_sp[complete.cases(df_sp[,c("lon", "lat")]), ]
  sp::coordinates(df_sp) <- ~lon + lat

  rasterlist = list.files(eds_path, recursive = T, pattern = "_all_units.nc", full.names = T)

  ParamDF <- readr::read_csv(file.path(eds_path, "eds_parameters.csv"), show_col_types = FALSE)
  ParamDF <- ParamDF[ParamDF$Dataset %in% selected_datasets, , drop = FALSE]
  climatology_datasets <- unique(
    ParamDF$Dataset[ParamDF$Frequency == "Climatology"]
  )

  rasterlist <- rasterlist[
    grep(paste(climatology_datasets, collapse = "|"), rasterlist)
  ]
  shift = raster::shift

  for (raster_i in seq_along(rasterlist)){

    rasname_full = rasterlist[raster_i]
    rasname_sp = strsplit(rasname_full, "/")[[1]]
    rasname = rasname_sp[length(rasname_sp)]
    rasname = gsub(rasname, pattern = "-", replacement = ".")
    rasname = gsub(rasname, pattern = "_all_units.nc", replacement = "")

    this_r = raster(rasterlist[raster_i])

    if (grepl("Bathymetry", rasname)) {
      this_r[this_r > 0] <- NA
    }

    if (this_r@extent@xmin < 0) this_r = shift(rotate(shift(this_r, 180)), 180)

    crs(df_sp) = crs(this_r)
    cat(paste0("Step ", raster_i, " of ", length(rasterlist), ": ", rasname, "\n"))

    this_Ex = expanding_extract(this_r, df_sp, Dists = seq(0, 100, 5))
    df_sp[[rasname]] <- this_Ex$values
    cat(paste0("Step ", raster_i, " of ", length(rasterlist), ": Extraction Complete.\n"))

  }

  df_clim = as.data.frame(df_sp)
  df_clim$lon = ifelse(df_clim$lon > 180, df_clim$lon - 360, df_clim$lon)
  df_clim = dplyr::mutate_all(df_clim, ~ifelse(is.nan(.), NA, .))

  ### extract timeseries ###
  cat("\nEDS is currently extracting timeseries data...\n")

  if (!inherits(df$date_r, "Date")) {
    df_dates <- suppressWarnings(as.Date(df$date_r))
    if (any(is.na(df_dates))) {
      df_dates <- suppressWarnings(as.Date(lubridate::parse_date_time(df$date_r, orders = c("ymd", "mdy", "dmy"), tz = "UTC")))
    }
    df$date_r <- df_dates
  }

  paramdir = eds_path
  parameters = list.files(path = paramdir, full.names = F)

  Parameter_Table = utils::read.csv(file.path(eds_path, "eds_parameters.csv"))
  Parameter_Table = Parameter_Table[
    Parameter_Table$Dataset %in% selected_datasets &
      Parameter_Table$Frequency != "Climatology",
    ,
    drop = FALSE
  ]
  parameters = unique(Parameter_Table$Dataset)

  PT = points_in_polys(df$lon, df$lat, bbox)
  df[["DATA_UNIT"]] = df[["unit"]]

  cat(paste("Dropping", length(which(df[["DATA_UNIT"]] == "NONE_ASSIGNED")),
            "points out of", nrow(df),
            "entered points due to being outside of the geographic scope.\n"))

  df = subset(df, df[["DATA_UNIT"]] != "NONE_ASSIGNED")
  df = df[!(is.na(df$lat) & is.na(df$lon)) & !is.na(df$date_r), ]
  df = df[!duplicated(df[c("lat", "lon", "date_r")]), ]

  unique_units = sort(unique(df[["DATA_UNIT"]]))
  match_audits = list()

  for(parameter_i in seq_along(parameters)){

    param.name = parameters[parameter_i]
    this_param_i = which(Parameter_Table$Dataset == param.name)
    godir = file.path(paramdir, param.name, "Unit_Level_Data")
    paramsum = unlist(strsplit(as.character(Parameter_Table[this_param_i, "Summaries"]), ";"))

    for(unit_i in seq_along(unique_units)){

      ncfile = list.files(godir, pattern = paste0(unique_units[unit_i], "_"), full.names = T)

      if(length(ncfile) == 0){
        cat(paste0("Skipping ", unique_units[unit_i], " as there is no available data.\n"))
        next
      }

      nc_p = ncdf4::nc_open(ncfile)
      rawvar = ncdf4::ncvar_get(nc = nc_p, varid = as.vector(Parameter_Table$Fields[this_param_i]))
      lon = ncdf4::ncvar_get(nc = nc_p, varid = "longitude")
      lat = ncdf4::ncvar_get(nc = nc_p, varid = "latitude")
      rawt = ncdf4::ncvar_get(nc = nc_p, varid = "time")
      ncdf4::nc_close(nc_p)

      t = lubridate::as_date(lubridate::as_datetime(as.numeric(rawt), origin = lubridate::ymd("1970/1/1")))

      df_i = which(df[["DATA_UNIT"]] == unique_units[unit_i])

      match_result = eds_match_indices(df[df_i, c("lon", "lat", "date_r")], lon, lat, t)
      ijk = match_result$indices
      valid_match = stats::complete.cases(ijk)
      if (nrow(match_result$audit) > 0) {
        match_audits[[length(match_audits) + 1]] = cbind(
          dataset = param.name,
          unit = unique_units[unit_i],
          original_row = df_i[valid_match],
          match_result$audit
        )
      }

      droprows = which(!valid_match)

      if (length(droprows) > 0){
        ijk = ijk[-droprows,, drop = FALSE]
        df_i = df_i[-droprows]
      }

      if (length(df_i) == 0) {
        cat(paste0("No timeseries data found for ", unique_units[unit_i], ". Consider trying higher-resolution data. Skipping to the next...\n"))
        next()
      } else {

        if (length(dim(rawvar)) == 1) {
          dim1 <- 1
          dim2 <- 1
          dim3 <- length(rawvar) / (dim1 * dim2)
          rawvar <- array(rawvar, dim = c(dim1, dim2, dim3))
        }

        naP_xy = plyr::aaply(rawvar, c(1,2), na_stack_count)/dim(rawvar)[3]
        i_masked = which(naP_xy[cbind(ijk$x_i, ijk$y_j)] > 0.8)
        cnt = 1

        for(i_infill in i_masked){
          pNA = naP_xy[cbind(ijk$x_i[i_infill], ijk$y_j[i_infill])]
          ij_ex = 1

          while(pNA > 0.8 & ij_ex < 3){
            ij_vec = -ij_ex:ij_ex
            max_x = dim(rawvar)[1]
            max_y = dim(rawvar)[2]

            ts_x = ijk$x_i[i_infill]+ij_vec
            ts_y = ijk$y_j[i_infill]+ij_vec

            ts_x = subset(ts_x, ts_x <= max_x & ts_x > 0)
            ts_y = subset(ts_y, ts_y <= max_y & ts_y > 0)

            ts = plyr::aaply(rawvar[ts_x, ts_y,], c(3), mean, na.rm = T)
            pNA = length(which(is.na(ts)))/length(ts)

            if(pNA < 0.9){
              rawvar[ijk$x_i[i_infill], ijk$y_j[i_infill],] = ts
              naP_xy = plyr::aaply(rawvar,c(1,2), na_stack_count)/dim(rawvar)[3]
              cat(paste("In-fill complete", cnt, "of", length(i_masked), ". Pixel +/-", ij_ex), "\n")
            }
            ij_ex = ij_ex + 1
          }
          cnt = cnt + 1
        }

        tstep <- eds_frequency_timestep(Parameter_Table$Frequency[this_param_i])

        ijk$t_01dy = ijk$t_k
        ijk$t_01wk = ijk$t_k - (7/tstep-1)
        ijk$t_01mo = round(ijk$t_k - (30.42/tstep-1))
        ijk$t_03mo = round(ijk$t_k - (91.25/tstep-1))
        ijk$t_06mo = round(ijk$t_k - (182.5/tstep-1))
        ijk$t_01yr = round(ijk$t_k - (1*365.25/tstep-1))
        ijk$t_03yr = round(ijk$t_k - (3*365.25/tstep-1))
        ijk$t_05yr = round(ijk$t_k - (5*365.25/tstep-1))
        ijk$t_10yr = round(ijk$t_k - (10*365.25/tstep-1))

        ijk[,c("t_k","t_01dy","t_01wk","t_01mo","t_03mo","t_06mo","t_01yr","t_03yr","t_05yr","t_10yr")][which(ijk[,c("t_k","t_01dy","t_01wk","t_01mo","t_03mo","t_06mo","t_01yr","t_03yr","t_05yr","t_10yr")] < 1, arr.ind = T)] = 1

        window_starts = eds_window_starts(ijk$t_k, tstep)
        summary_results = eds_summarize_timeseries(rawvar, ijk, window_starts, paramsum, param.name)
        for (column_name in names(summary_results)) {
          if (!column_name %in% names(df)) df[[column_name]] = NA_real_
          df[[column_name]][df_i] = summary_results[[column_name]]
        }
        save(df, file = file.path(eds_path, "eds_time.Rdata"))

        for(sum_i in integer(0)){

          paramsum.name = paste0(paramsum[sum_i], "_", param.name)

          if(!paramsum.name %in% substr(names(df), 1, nchar(paramsum.name))){
            eval(parse(text = paste0("df$",paramsum.name,"_DY01=-9991")))
            eval(parse(text = paste0("df$",paramsum.name,"_WK01=-9991")))
            eval(parse(text = paste0("df$",paramsum.name,"_MO01=-9991")))
            eval(parse(text = paste0("df$",paramsum.name,"_MO03=-9991")))
            eval(parse(text = paste0("df$",paramsum.name,"_MO06=-9991")))
            eval(parse(text = paste0("df$",paramsum.name,"_YR01=-9991")))
            eval(parse(text = paste0("df$",paramsum.name,"_YR03=-9991")))
            eval(parse(text = paste0("df$",paramsum.name,"_YR05=-9991")))
            eval(parse(text = paste0("df$",paramsum.name,"_YR10=-9991")))
            eval(parse(text = paste0("df$",paramsum.name,"_YR10YR01=-9991")))
            eval(parse(text = paste0("df$",paramsum.name,"_ALLB4=-9991")))
          }

          for(sumpt_i in seq_along(df_i)){
            ts_01dy = rawvar[ijk$x_i[sumpt_i], ijk$y_j[sumpt_i], ijk$t_01dy[sumpt_i]:ijk$t_k[sumpt_i]]
            ts_01wk = rawvar[ijk$x_i[sumpt_i], ijk$y_j[sumpt_i], ijk$t_01wk[sumpt_i]:ijk$t_k[sumpt_i]]
            ts_01mo = rawvar[ijk$x_i[sumpt_i], ijk$y_j[sumpt_i], ijk$t_01mo[sumpt_i]:ijk$t_k[sumpt_i]]
            ts_03mo = rawvar[ijk$x_i[sumpt_i], ijk$y_j[sumpt_i], ijk$t_03mo[sumpt_i]:ijk$t_k[sumpt_i]]
            ts_06mo = rawvar[ijk$x_i[sumpt_i], ijk$y_j[sumpt_i], ijk$t_06mo[sumpt_i]:ijk$t_k[sumpt_i]]
            ts_01yr = rawvar[ijk$x_i[sumpt_i], ijk$y_j[sumpt_i], ijk$t_01yr[sumpt_i]:ijk$t_k[sumpt_i]]
            ts_03yr = rawvar[ijk$x_i[sumpt_i], ijk$y_j[sumpt_i], ijk$t_03yr[sumpt_i]:ijk$t_k[sumpt_i]]
            ts_05yr = rawvar[ijk$x_i[sumpt_i], ijk$y_j[sumpt_i], ijk$t_05yr[sumpt_i]:ijk$t_k[sumpt_i]]
            ts_10yr = rawvar[ijk$x_i[sumpt_i], ijk$y_j[sumpt_i], ijk$t_10yr[sumpt_i]:ijk$t_k[sumpt_i]]
            ts_10yr01yr = rawvar[ijk$x_i[sumpt_i], ijk$y_j[sumpt_i], ijk$t_10yr[sumpt_i]:ijk$t_01yr[sumpt_i]]
            ts_ALLB4 = rawvar[ijk$x_i[sumpt_i], ijk$y_j[sumpt_i], 1:ijk$t_k[sumpt_i]]

            t_01dy = t[ijk$t_01dy[sumpt_i]:ijk$t_k[sumpt_i]]
            t_01wk = t[ijk$t_01wk[sumpt_i]:ijk$t_k[sumpt_i]]
            t_01mo = t[ijk$t_01mo[sumpt_i]:ijk$t_k[sumpt_i]]
            t_03mo = t[ijk$t_03mo[sumpt_i]:ijk$t_k[sumpt_i]]
            t_06mo = t[ijk$t_06mo[sumpt_i]:ijk$t_k[sumpt_i]]
            t_01yr = t[ijk$t_01yr[sumpt_i]:ijk$t_k[sumpt_i]]
            t_03yr = t[ijk$t_03yr[sumpt_i]:ijk$t_k[sumpt_i]]
            t_05yr = t[ijk$t_05yr[sumpt_i]:ijk$t_k[sumpt_i]]
            t_10yr = t[ijk$t_10yr[sumpt_i]:ijk$t_k[sumpt_i]]
            t_10yr01yr = t[ijk$t_10yr[sumpt_i]:ijk$t_01yr[sumpt_i]]
            t_ALLB4 = t[1:ijk$t_k[sumpt_i]]

            if(paramsum[sum_i] %in% c("mean", "q05", "q95","sd")){
              eval(parse(text = paste0("df$", paramsum.name, "_DY01[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_01dy, na.rm = T)")))
              eval(parse(text = paste0("df$", paramsum.name, "_WK01[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_01wk, na.rm = T)")))
              eval(parse(text = paste0("df$", paramsum.name, "_MO01[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_01mo, na.rm = T)")))
              eval(parse(text = paste0("df$", paramsum.name, "_MO03[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_03mo, na.rm = T)")))
              eval(parse(text = paste0("df$", paramsum.name, "_MO06[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_06mo, na.rm = T)")))
              eval(parse(text = paste0("df$", paramsum.name, "_YR01[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_01yr, na.rm = T)")))
              eval(parse(text = paste0("df$", paramsum.name, "_YR03[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_03yr, na.rm = T)")))
              eval(parse(text = paste0("df$", paramsum.name, "_YR05[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_05yr, na.rm = T)")))
              eval(parse(text = paste0("df$", paramsum.name, "_YR10[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_10yr, na.rm = T)")))
              eval(parse(text = paste0("df$", paramsum.name, "_YR10YR01[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_10yr01yr, na.rm = T)")))
              eval(parse(text = paste0("df$", paramsum.name, "_ALLB4[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_ALLB4, na.rm = T)")))
            }else{
              eval(parse(text = paste0("df$", paramsum.name, "_DY01[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_01dy, na.rm = T, t = t_01dy)")))
              eval(parse(text = paste0("df$", paramsum.name, "_WK01[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_01wk, na.rm = T, t = t_01wk)")))
              eval(parse(text = paste0("df$", paramsum.name, "_MO01[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_01mo, na.rm = T, t = t_01mo)")))
              eval(parse(text = paste0("df$", paramsum.name, "_MO03[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_03mo, na.rm = T, t = t_03mo)")))
              eval(parse(text = paste0("df$", paramsum.name, "_MO06[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_06mo, na.rm = T, t = t_06mo)")))
              eval(parse(text = paste0("df$", paramsum.name, "_YR01[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_01yr, na.rm = T, t = t_01yr)")))
              eval(parse(text = paste0("df$", paramsum.name, "_YR03[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_03yr, na.rm = T, t = t_03yr)")))
              eval(parse(text = paste0("df$", paramsum.name, "_YR05[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_05yr, na.rm = T, t = t_05yr)")))
              eval(parse(text = paste0("df$", paramsum.name, "_YR10[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_10yr, na.rm = T, t = t_10yr)")))
              eval(parse(text = paste0("df$", paramsum.name, "_YR10YR01[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_10yr01yr, na.rm = T, t = t_10yr01yr)")))
              eval(parse(text = paste0("df$", paramsum.name, "_ALLB4[df_i[sumpt_i]] = ", paramsum[sum_i], "(x = ts_ALLB4, na.rm = T, t = t_ALLB4)")))
            }
          }

          cat(paste("Processing", sumpt_i, "points for unit", unique_units[unit_i], "out of", length(unique_units), "units.", paramsum.name, "completed.\n"))
          save(df, file = file.path(eds_path, "eds_time.Rdata"))
        }
      }
    }
  }

  df[df == -9991] <- NA

  names(df) <- gsub("Daily", "daily", names(df))
  names(df) <- gsub("Weekly", "weekly", names(df))
  names(df) <- gsub("_8Day_", "_8days_", names(df))
  names(df) <- gsub("Monthly", "monthly", names(df))
  names(df) <- gsub("DHW.", "", names(df))
  names(df) <- gsub("Major_", "major_", names(df))
  names(df) <- gsub("Np10y_", "", names(df))
  names(df) <- gsub("MeanMax_", "mean_maximum_", names(df))
  names(df) <- gsub("CI95Max_", "ci95_maximum_", names(df))
  names(df) <- gsub("MeanDur_", "mean_durnal_", names(df))
  names(df) <- gsub("MaxMax_", "maximum_maximum_", names(df))
  names(df) <- gsub("_DY01", "_01dy", names(df))
  names(df) <- gsub("_WK01", "_01wk", names(df))
  names(df) <- gsub("_MO01", "_01mo", names(df))
  names(df) <- gsub("_MO03", "_03mo", names(df))
  names(df) <- gsub("_MO06", "_06mo", names(df))
  names(df) <- gsub("_YR10YR01", "_10yr_01yr", names(df))
  names(df) <- gsub("_YR01", "_01yr", names(df))
  names(df) <- gsub("_YR03", "_03yr", names(df))
  names(df) <- gsub("_YR05", "_05yr", names(df))
  names(df) <- gsub("_YR10", "_10yr", names(df))
  names(df) <- gsub("_ALLB4", "_all_before", names(df))

  df = df |>
    dplyr::mutate(dplyr::across(tidyselect::where(is.numeric), ~ round(., 3)))

  df_time = df

  save(df_clim, file = file.path(eds_path, "eds_clim.RData"))
  save(df_time, file = file.path(eds_path, "eds_time.RData"))
  readr::write_csv(df_time, file.path(eds_path, "eds_time.csv"))
  if (length(match_audits) > 0) {
    readr::write_csv(do.call(rbind, match_audits), file.path(eds_path, "eds_match_audit.csv"))
  }

  eds_write_manifest(manifest, manifest_path)

  cat("\nEDS run has been successfully completed.\n")
  cat("climatology output saved to:", file.path(eds_path, "eds_clim.RData"), "\n")
  cat("temporally summarized output saved to:", file.path(eds_path, "eds_time.RData"), "\n")

}
