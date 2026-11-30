---
name: r-cmd-check-fixer
description: Use when running or interpreting devtools::check() / R CMD check output and fixing ERRORs, WARNINGs, or NOTEs in an R package.
---
# Fixing check output
Work in order: ERRORs, then WARNINGs, then NOTEs. Explain the cause in plain
language before changing anything.

Common first-package issues:
- "no visible binding for global variable" -> use `.data$col` via rlang, or
  `utils::globalVariables()` as a last resort.
- "no visible global function definition" -> missing `@importFrom` or `pkg::`.
- "Undocumented arguments" -> add `@param`, re-run `document()`.
- "Namespace in Imports field not imported from" -> use it or move to Suggests.
- Non-ASCII characters in code -> use `\u` escapes.
- Non-standard files at top level -> add to `.Rbuildignore`.
- Slow examples -> `\donttest{}` or smaller data.
Never suppress a NOTE or WARNING without explaining why it's safe and asking first.