---
name: testthat-testing
description: Use when writing, fixing, or organizing tests for an R package with testthat, especially for functions that download data or work with spatial data.
---
# testthat 3e conventions
- Create tests with `usethis::use_test("fn_name")` -> `tests/testthat/test-fn_name.R`.
- Tests must not depend on the network. Mock download functions with
  `testthat::local_mocked_bindings()`, or use small saved fixtures in
  `tests/testthat/fixtures/`. If a real download test is unavoidable, add
  `skip_if_offline()` and `skip_on_cran()`.
- Write outputs only to `withr::local_tempdir()`.
- For extraction/summary functions, build a tiny synthetic raster and a few
  points inside the test so expected values can be computed by hand.
- Test the unhappy paths too: bad inputs, points outside the grid, missing dates.
- Use `expect_snapshot()` for messages/errors and `expect_equal()` with a
  tolerance for numeric results.