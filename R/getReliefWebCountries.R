#' Get ReliefWeb Countries
#'
#' Retrieves the list of available countries from the ReliefWeb API.
#'
#' @param appname Character. ReliefWeb API appname credential.
#' @param ctry.url Character. Optional. Base URL for the countries endpoint.
#'   Defaults to "https://api.reliefweb.int/v2/countries".
#'
#' @return A data frame containing country information with ReliefWeb metadata.
#' @export
#'
#' @importFrom httr2 request req_url_query req_perform resp_body_json
#' @importFrom purrr pluck map_dfr
#' @importFrom tibble as_tibble
#' @importFrom tidyr unnest
#' @importFrom dplyr rename arrange
#' @importFrom rlang .data
#'
#' @examples
#' \dontrun{
#' countries.df <- getReliefWebCountries(appname = "myapp")
#' }
getReliefWebCountries <- function(
    appname,
    ctry.url = "https://api.reliefweb.int/v2/countries"
) {

  # Validate inputs
  if (!is.character(appname) || nchar(appname) == 0) {
    stop("Argument 'appname' must be a non-empty character string")
  }
  if (!is.character(ctry.url) || nchar(ctry.url) == 0) {
    stop("Argument 'ctry.url' must be a non-empty character string")
  }

  message("Fetching country list from ReliefWeb...")

  # Build and execute request
  country.ls <- httr2::request(ctry.url) |>
    httr2::req_url_query(
      appname = appname,
      limit = 500
    ) |>
    httr2::req_perform() |>
    httr2::resp_body_json() |>
    purrr::pluck("data")

  # Convert list to data frame
  country.df <- purrr::map_dfr(country.ls, tibble::as_tibble) |>
    tidyr::unnest(cols = .data$fields) |>
    dplyr::rename(country = .data$fields) |>
    dplyr::arrange(.data$country)

  message("Retrieved ", nrow(country.df), " countries")

  return(country.df)
}
