
# Environmental Data Summary (EDS)

<!-- badges: start -->
<!-- badges: end -->

The EDS package provides an automated framework for the spatiotemporal co-location and temporal summarization of gridded satellite and oceanographic model datasets with time-stamped and georeferenced field observations. It is designed to bridge the gap between biological surveys (e.g., in situ fish or coral counts) and the environmental conditions that drive ecosystem dynamics.

Rather than relying on broad regional averages, EDS automates the extraction of localized environmental data for specific survey coordinates and timestamps.

## Core capabilities

**Data integration.** Seamlessly merges field survey data with hundreds of external environmental datasets. Supported variables include Sea Surface Temperature (SST), Chlorophyll-a (Chl-a), Photosynthetically Active Radiation (PAR), Turbidity (Kd490), Wave Height, Precipitation, Population Density, and Effluent.

**Temporal summarization.** Ecosystems are shaped by past conditions, not just a single-day snapshot. EDS calculates conditions leading up to each survey date across standard windows from one day through ten years.

**Automated metrics.** Computes historical summaries to format the extracted environmental data into an analysis-ready structure for ecological and statistical modeling.

## Installation

You can install the development version of eds from [GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github("krtanaka/eds")
```

## Usage

`run_eds()` requires equally sized `lon`, `lat`, `unit`, and `time` vectors. Supply a parameter CSV with `parameter_file` and choose where generated files are written with `output_dir`.

The parameter CSV must contain these columns:

`Dataset`, `Download`, `Frequency`, `URL`, `Dataset_ID`, `Fields`, `Summaries`, and `Mask`.

Only rows with `Download` set to `YES` are processed. Supported frequencies are `Climatology`, `Monthly`, `14day`, `8day`, `5day`, `Weekly`, `Daily`, and `1hour`. Non-climatology rows require one or more semicolon-separated summaries: `mean`, `q05`, `q95`, `sd`, `min`, `max`, `median`, or `sum`.

## Example

``` r
library(eds)

# Configure the target environmental datasets and desired summary metrics
eds_parameter <- data.frame(
  Dataset = c("Bathymetry_ETOPO_2022_v1_15s", "Sea_Surface_Temperature_OISST_Monthly"),
  Download = c("YES", "YES"),
  Frequency = c("Climatology", "Monthly"),
  URL = c("https://coastwatch.pfeg.noaa.gov/erddap/", "https://upwell.pfeg.noaa.gov/erddap/"),
  Dataset_ID = c("ETOPO_2022_v1_15s", "noaa_psl_4af9_4ab0_ab10"),
  Fields = c("z", "sst"),
  Summaries = c(NA, "mean;q05;q95;sd"),
  Mask = c(FALSE, FALSE)
)

# Export the parameter configuration to a local CSV file
parameter_file <- file.path(tempdir(), "eds_parameters.csv")
write.csv(eds_parameter, file = parameter_file, row.names = FALSE)

# Example field observations
df <- subset(df, region == "MHI")

# Execute the spatiotemporal matching and extraction framework
run_eds(lon = df$lon,
        lat = df$lat,
        unit = df$island,
  time = df$date,
  parameter_file = parameter_file,
  output_dir = "eds_output")
```

## Outputs

`run_eds()` writes its outputs to `output_dir` (default: `eds_output` folder on the Desktop if not specified):

- `eds_parameters.csv`: a copy of the parameter configuration used for the run.
- `eds_clim.RData`: extracted climatology data.
- `eds_time.RData`: temporally summarized data.
- `eds_time.csv`: the temporally summarized data in CSV form.
- `eds_match_audit.csv`: requested and matched coordinates/dates, spatial distance, and temporal offset for time-series extractions.

Time-series column suffixes identify the look-back window: `01dy`, `01wk`, `01mo`, `03mo`, `06mo`, `01yr`, `03yr`, `05yr`, `10yr`, `10yr_01yr`, and `all_before`.

