#' List datasets in an EDS parameter file
#'
#' Reads an EDS parameter CSV and returns the unique values in its `Dataset`
#' column, preserving their order in the file.
#'
#' @param parameter_file Path to an EDS parameter CSV. Defaults to the
#'   parameter file bundled with the package.
#'
#' @return A character vector of unique dataset names.
#' @export
eds_list_datasets <- function(parameter_file = NULL) {
  if (is.null(parameter_file)) {
    parameter_file <- system.file(
      "extdata",
      "eds_parameters.csv",
      package = "eds"
    )
  }

  if (!is.character(parameter_file) || length(parameter_file) != 1 ||
      is.na(parameter_file) || !nzchar(parameter_file) ||
      !file.exists(parameter_file)) {
    stop("parameter_file must be a path to an existing CSV file.", call. = FALSE)
  }

  parameters <- readr::read_csv(parameter_file, show_col_types = FALSE)
  if (!"Dataset" %in% names(parameters)) {
    stop("The parameter file must contain a 'Dataset' column.", call. = FALSE)
  }

  unique(as.character(parameters$Dataset))
}
