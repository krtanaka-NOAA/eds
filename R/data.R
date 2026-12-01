#' Example survey observations used by the package
#'
#' A small data frame of Hawaiian site visits with longitude, latitude, island,
#' and date information. This bundled dataset is suitable for demonstrating the
#' package workflow and testing input validation.
#'
#' @name ncrmp_sites
#' @docType data
#'
#' @format A data frame with 11774 rows and 10 variables:
#' \describe{
#'   \item{site_visit_id}{Numeric site visit identifier.}
#'   \item{region}{Survey region name.}
#'   \item{island}{Island name.}
#'   \item{site}{Site identifier.}
#'   \item{lon}{Longitude in decimal degrees.}
#'   \item{lat}{Latitude in decimal degrees.}
#'   \item{date}{Survey date as a character string.}
#'   \item{day}{Day component of the survey date.}
#'   \item{month}{Month component of the survey date.}
#'   \item{year}{Year component of the survey date.}
#' }
#'
"ncrmp_sites"

#' Small example subset of NCRMP site observations
#'
#' A reproducible 100-row random subset of `ncrmp_sites`, restricted to the
#' MHI region and observations from 2017 through 2019.
#'
#' @name sites_df
#' @docType data
#'
#' @format A data frame with 100 rows and 10 variables. See [ncrmp_sites]
#'   for variable descriptions.
#'
"sites_df"
