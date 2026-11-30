# Project context
This repo contains an existing, bare-bones R package (gridded environmental
data: download, extract values for points/polygons/tracks, summarize).
It was started by someone unfamiliar with R package conventions, so do not
assume the current structure, DESCRIPTION, NAMESPACE, or docs are correct.
The maintainer has never built an R package before.

The original repo is much larger with more branches. The files for that are located in the folder "og_repo/main" for the main branch and then other branches will be in og_repo and named accordingly.

- `og_repo/` holds the original repo for reference only. It is not part of the
  package. Never edit it, and don't load or source anything from it. When
  moving code into the package, copy and fix it in `R/`.

# How to work with me
- Go one step at a time. Briefly explain why each step matters in package terms.
- Prefer usethis/devtools functions over creating files by hand.
- Before big refactors (moving many files, changing function signatures),
  propose a plan and wait for approval.
- After structural changes, run devtools::document() and devtools::check()
  and summarize the results in plain language.

# Package rules
- Never edit NAMESPACE or man/*.Rd by hand. roxygen2 generates them.
- No library(), require(), source(), setwd(), or hard-coded/absolute paths
  in package code. Use pkg::fun() and declare dependencies with
  usethis::use_package().
- Package code must not write to the user's working directory or home folder
  by default. Outputs and caches go to a user-supplied path or
  tools::R_user_dir().
- Every exported function gets roxygen documentation and tests.
- Audit before changing. Never restructure, rename, or delete existing files
  or functions without showing me the plan first.
- Preserve existing behavior. Before refactoring a function, write tests that
  capture what it currently does, then refactor.

# Tracking
- At the start of a session, read DEVELOPMENT.md to see where we left off.
- At the end of a task, propose short updates to DEVELOPMENT.md (status,
  decisions with reasons, next steps). Show me the edit before saving.
- Don't log routine edits; git history covers those.

# Other info

## Packages to not use and what to use instead

rgdal -> sf (for vectors) or terra (for rasters).
raster -> terra
rgeos -> sf
maptools -> sf or terra
sp -> sf