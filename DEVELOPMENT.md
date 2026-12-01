# Development notes

## Current status

The package installs and passes `R CMD check` with no errors or warnings. The
current check reports one environment-specific note about verifying future file
timestamps. The package uses a bundled parameter file and requires callers to
provide an explicit output directory.

## Completed audit work

- [x] Documented the bundled `df` dataset and generated `man/df.Rd`.
- [x] Corrected `.Rbuildignore` and added ignore rules for generated artifacts.
- [x] Removed generated build artifacts from Git tracking without deleting local copies.
- [x] Added the standard testthat runner and namespace-qualified tests.
- [x] Added offline helper tests and a manifest integration test.
- [x] Made `output_dir` required and removed Desktop output defaults.
- [x] Bundled `inst/extdata/eds_parameters.csv` and removed `getwd()` discovery.
- [x] Removed global warning-option changes from `run_eds()`.
- [x] Added contextual ERDDAP errors and retained the last block-download error.
- [x] Added incremental per-artifact manifest validation and `force = TRUE` support.
- [x] Corrected the hourly timestep to exactly `1 / 24` day.
- [x] Replaced unsafe `1:length()` loops with `seq_along()`.
- [x] Replaced `%>%` with the base pipe, removed `magrittr`, and raised the minimum R version to 4.1.
- [x] Confirmed that `Mask` is validated but deferred until supported ocean-color datasets are added.

## Decisions

- 2026-11-30: Use the bundled parameter CSV by default while allowing an optional custom file.
- 2026-11-30: Require an explicit output directory to avoid hidden Desktop writes.
- 2026-11-30: Validate reusable artifacts with an incremental manifest so partial island runs remain safe.
- 2026-11-30: Keep ERDDAP downloads in production, but keep tests offline and improve diagnostics.
- 2026-11-30: Use the base pipe and require R 4.1 or newer.
- 2026-11-30: Defer masking until supported ocean-color datasets are added.

## Open questions

- Should the package migrate from `raster`/`sp` to `terra`/`sf` before adding more spatial functionality?
- What comparison tolerances and fixtures should define equivalent results during migration?
- Should the manifest include package versions and source-file checksums?

## Next steps

1. Decide whether to begin the `raster`/`sp` to `terra`/`sf` migration.
2. If approved, add comparison fixtures before changing spatial implementation.
3. Add tests for manifest mismatch and `force = TRUE` behavior.
4. Implement masking when supported ocean-color datasets are added.
5. Restore adaptive time-series parallelism after diagnosing the worker connection error; it is temporarily set to one worker in `R/run_eds.R`.

## Things I learned

- Bundled configuration files should be accessed with `system.file()` rather than discovered through the working directory.
- Metadata manifests are small and can safely support incremental reuse of large downloaded artifacts.