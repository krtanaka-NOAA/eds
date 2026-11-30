---
name: roxygen2-docs
description: Use when writing or fixing roxygen2 documentation for R functions or datasets, or when NAMESPACE/man pages are out of date.
---
# roxygen2 conventions
- Every exported function needs: title, description, `@param` for every
  argument, `@return` (state the type/structure), `@examples`, `@export`.
- Use `@inheritParams other_fn` instead of repeating shared parameters.
- Import with `@importFrom pkg fun` or call `pkg::fun()`. Don't import whole packages.
- Examples must run fast and offline. Wrap network or slow calls in
  `\donttest{}`, and use tiny built-in or synthetic data otherwise.
- Document datasets in `R/data.R` with `@format` and `@source`.
- Link related functions with `@family` / `@seealso`.
- After editing, run `devtools::document()`. Never edit `man/` or `NAMESPACE` directly.