
# Environmental Data Summary (EDS)

**EDS_2.0 BRANCH IS IN ACTIVE DEVELOPEMENT AND SHOULD NOT BE USED. USE THE PACKAGE ON THE MAIN BRANCH TO EXTRACT EDS SUMMARIES.**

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

`run_eds()` requires equally sized `lon`, `lat`, `unit`, and `time` vectors. It uses the parameter CSV bundled with the package by default. Supply a custom parameter CSV with `parameter_file` when needed, choose datasets with `datasets`, and always choose where generated files are written with `output_dir`.

The parameter CSV must contain these columns:

`Dataset`, `Download`, `Frequency`, `URL`, `Dataset_ID`, `Fields`, `Summaries`, and `Mask`.

If `datasets` is omitted, rows with `Download` set to `YES` are processed for backward compatibility. If `datasets` is supplied, those named rows are processed regardless of their `Download` value. Supported frequencies are `Climatology`, `Monthly`, `14day`, `8day`, `5day`, `Weekly`, `Daily`, and `1hour`. Non-climatology rows require one or more semicolon-separated summaries: `mean`, `q05`, `q95`, `sd`, `min`, `max`, `median`, or `sum`.

## Example

``` r
library(eds)

# Example field observations
ncrmp_sites <- subset(ncrmp_sites, region == "MHI")

# Execute the spatiotemporal matching and extraction framework
run_eds(lon = ncrmp_sites$lon,
        lat = ncrmp_sites$lat,
        unit = ncrmp_sites$island,
        time = ncrmp_sites$date,
        datasets = c("Wave_Height_WW3_Global_Hourly"),
  output_dir = "eds_output")
```

## Outputs

`run_eds()` writes its outputs to the explicitly supplied `output_dir`:

- `eds_parameters.csv`: a copy of the parameter configuration used for the run.
- `eds_manifest.json`: metadata used to validate reusable downloaded artifacts.
- `eds_clim.RData`: extracted climatology data.
- `eds_time.RData`: temporally summarized data.
- `eds_time.csv`: the temporally summarized data in CSV form.
- `eds_match_audit.csv`: requested and matched coordinates/dates, spatial distance, and temporal offset for time-series extractions.

Existing downloaded artifacts are reused only when their request metadata matches
the current run. Use `force = TRUE` to redownload matching artifacts explicitly.
By default, `run_eds()` displays a dataset progress bar; use `progress = FALSE`
for non-interactive scripts or CI.

Time-series column suffixes identify the look-back window: `01dy`, `01wk`, `01mo`, `03mo`, `06mo`, `01yr`, `03yr`, `05yr`, `10yr`, `10yr_01yr`, and `all_before`.

# Disclaimer
The repositories in this GitHub org are scientific products and are not official communication of the National Oceanic and Atmospheric Administration, or the United States Department of Commerce. All NOAA GitHub project code is provided on an ‘as is’ basis and the user assumes responsibility for its use. Any claims against the Department of Commerce or Department of Commerce bureaus stemming from the use of this GitHub project will be governed by all applicable Federal law. Any reference to specific commercial products, processes, or services by service mark, trademark, manufacturer, or otherwise, does not constitute or imply their endorsement, recommendation or favoring by the Department of Commerce. The Department of Commerce seal and logo, or the seal and logo of a DOC bureau, shall not be used in any manner to imply endorsement of any commercial product or activity by DOC or the United States Government