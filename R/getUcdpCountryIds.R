#' Get UCDP Country IDs
#'
#' Retrieves Gleditsch-Ward country codes for non-microstates that existed
#' after 1989-01-01, which corresponds to UCDP GED's temporal coverage.
#'
#' @return Integer vector of Gleditsch-Ward country codes.
#' @import states
#' @importFrom rlang .data
#' @export
#'
#' @examples
#' \dontrun{
#' country.ids <- getUcdpCountryIds()
#' }
getUcdpCountryIds <- function() {

  country.ids <- states::gwstates |>
    dplyr::filter(.data$microstate == FALSE,
                  .data$end >= "1989-01-01") |>
    dplyr::pull(.data$gwcode)

  return(country.ids)
}
