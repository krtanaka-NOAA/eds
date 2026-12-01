#' Read EDS dataset parameters
#'
#' Returns the complete EDS parameter table or the rows for selected datasets.
#'
#' @param parameter_file Path to an EDS parameter CSV. Defaults to the
#'   parameter file bundled with the package.
#' @param datasets Optional character vector of dataset names to return. If
#'   omitted, all datasets are returned.
#'
#' @return A data frame containing the selected parameter rows.
#' @export
eds_parameter_table <- function(parameter_file = NULL, datasets = NULL) {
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

  if (is.null(datasets)) {
    return(parameters)
  }

  if (!is.character(datasets) || length(datasets) == 0 || any(is.na(datasets)) ||
      any(!nzchar(trimws(datasets)))) {
    stop("datasets must be a non-empty character vector.", call. = FALSE)
  }

  datasets <- unique(trimws(datasets))
  missing_datasets <- setdiff(datasets, parameters$Dataset)
  if (length(missing_datasets) > 0) {
    stop(
      "The requested dataset(s) are not in the parameter file: ",
      paste(missing_datasets, collapse = ", "),
      call. = FALSE
    )
  }

  parameters[parameters$Dataset %in% datasets, , drop = FALSE]
}
