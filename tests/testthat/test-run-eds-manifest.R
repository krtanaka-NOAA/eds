testthat::test_that("run_eds reuses a matching manifest artifact", {
  output_dir <- tempfile("eds-manifest-integration-")
  dir.create(output_dir, recursive = TRUE)
  on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)

  parameter_file <- file.path(output_dir, "parameters.csv")
  utils::write.csv(
    data.frame(
      Dataset = "Test_Climatology",
      Download = "YES",
      Frequency = "Climatology",
      URL = "https://example.com/erddap/",
      Dataset_ID = "test_climatology",
      Fields = "z",
      Summaries = "",
      Mask = FALSE
    ),
    parameter_file,
    row.names = FALSE
  )

  dataset_dir <- file.path(output_dir, "Test_Climatology", "Block_Level_Data")
  dir.create(dataset_dir, recursive = TRUE)
  artifact_path <- file.path(dataset_dir, "A_Test_Climatology.nc")

  longitude <- ncdf4::ncdim_def("longitude", "degrees_east", c(0, 1))
  latitude <- ncdf4::ncdim_def("latitude", "degrees_north", c(0, 1))
  variable <- ncdf4::ncvar_def("z", "m", list(longitude, latitude), -9999)
  nc_file <- ncdf4::nc_create(artifact_path, variable)
  ncdf4::ncvar_put(nc_file, variable, matrix(c(1, 2, 3, 4), nrow = 2))
  ncdf4::nc_close(nc_file)

  metadata <- list(
    type = "climatology_unit",
    dataset = "Test_Climatology",
    dataset_id = "test_climatology",
    url = "https://example.com/erddap/",
    fields = "z",
    unit = "A",
    longitude = c(0, 0.5),
    latitude = c(0, 0.5),
    buffer = 0.25
  )
  manifest <- eds:::eds_update_manifest(
    list(version = 1, artifacts = list()),
    eds:::eds_manifest_key(artifact_path, output_dir),
    metadata
  )

  merged_path <- file.path(
    output_dir,
    "Test_Climatology",
    "Test_Climatology_all_units.nc"
  )
  file.copy(artifact_path, merged_path)
  manifest <- eds:::eds_update_manifest(
    manifest,
    eds:::eds_manifest_key(merged_path, output_dir),
    list(
      type = "climatology_merged",
      dataset = "Test_Climatology",
      units = "A",
      buffer = 0.25
    )
  )
  eds:::eds_write_manifest(manifest, file.path(output_dir, "eds_manifest.json"))

  testthat::local_mocked_bindings(
    detectCores = function(...) 1L,
    .package = "parallel"
  )

  testthat::local_mocked_bindings(
    info = function(datasetid, url, callopts = list(), ...) {
      list(alldata = list(
        longitude = data.frame(
          attribute_name = "actual_range",
          value = "0,1"
        )
      ))
    },
    .package = "rerddap"
  )

  eds::run_eds(
    lon = 0.25,
    lat = 0.25,
    unit = "A",
    time = "2020-01-01",
    parameter_file = parameter_file,
    output_dir = output_dir
  )

  testthat::expect_true(file.exists(file.path(output_dir, "eds_clim.RData")))
  testthat::expect_true(file.exists(file.path(output_dir, "eds_manifest.json")))
  testthat::expect_true(
    eds:::eds_manifest_matches(
      eds:::eds_read_manifest(file.path(output_dir, "eds_manifest.json")),
      eds:::eds_manifest_key(artifact_path, output_dir),
      metadata
    )
  )
})
