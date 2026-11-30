---
name: repo-og-to-package-conversion
description: Use when converting an existing R repo that is in "og-repo" folder of scripts into an R package, deciding where files belong, or setting up package infrastructure (DESCRIPTION, license, folders, .Rbuildignore). The main branch version is where we are starting, and then other branches with specific functions we want to include will be added to the og_repo folder as we progress.
---
# Converting a repo to a package

1. **Inventory first.** List scripts, data, outputs, notebooks. Classify each:
   - reusable function code -> `R/`
   - small reusable data -> `data/` via `usethis::use_data()` or `inst/extdata/`
   - code that builds that data -> `data-raw/`
   - one-off analyses/reports -> keep out of the package (`usethis::use_build_ignore()`) or turn into a vignette
2. **Package name:** letters, numbers, and dots only, must start with a letter,
   no underscores or hyphens. Check the repo name against this.
3. **Set up:** `usethis::create_package(".")` (explain what it will change
   first), then `use_roxygen_md()`, `use_testthat(3)`, a license
   (ask the user which one their organization requires), `use_readme_rmd()`.
4. **Convert incrementally, one function at a time:** `usethis::use_r("name")`.
   Replace hard-coded paths and globals with arguments, return values instead
   of printing or saving, and no top-level side effects.
5. **Dependencies:** add each with `usethis::use_package()` as it's used.
   Use `type = "Suggests"` for packages only needed in tests/vignettes.
6. After each function: `devtools::load_all()`, `document()`, test, then `check()`.