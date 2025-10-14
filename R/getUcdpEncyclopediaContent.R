#' Get UCDP Encyclopedia Content
#'
#' Retrieves encyclopedia entry content from the Uppsala Conflict Data Program
#' (UCDP) API for a specified entity (country, actor, conflict, or dyad).
#'
#' @param id Integer or character. ID of the entity to retrieve.
#' @param endpoint Character. Type of UCDP entity. Must be one of:
#'   "country", "actor", "conflict", "statebased", "nonstate", or "onesided".
#' @param timeout Numeric. Timeout for the API request in seconds. Default is 10.
#'
#' @return A list containing the entity ID, entity type, and all fields from
#'   the UCDP API response.
#' @export
#'
#' @importFrom httr2 request req_timeout req_perform resp_body_json
#' @importFrom purrr map map_dfr
#'
#' @examples
#' \dontrun{
#' # Retrieve an actor entry
#' actor.ls <- getUcdpEncyclopediaContent(id = 10, endpoint = "actor")
#'
#' # Retrieve a state-based conflict entry
#' conflict.ls <- getUcdpEncyclopediaContent(id = 851, endpoint = "statebased")
#' }
getUcdpEncyclopediaContent <- function(id, endpoint, timeout = 10) {

  # Validate inputs
  if (missing(id)) {
    stop("Argument 'id' is required")
  }
  if (missing(endpoint)) {
    stop("Argument 'endpoint' is required")
  }

  valid.endpoints <- c(
    "country",
    "actor",
    "conflict",
    "statebased",
    "nonstate",
    "onesided"
  )

  if (!endpoint %in% valid.endpoints) {
    stop(
      "Argument 'endpoint' must be one of: ",
      paste(valid.endpoints, collapse = ", "),
      ". Got '", endpoint, "'"
    )
  }

  if (!is.numeric(timeout) || timeout <= 0) {
    stop("Argument 'timeout' must be a positive numeric value")
  }

  # Build API URL
  base.url <- "https://ucdp.uu.se/api/"
  api.url <- sprintf("%s%s/%s", base.url, endpoint, id)

  message("Fetching UCDP ", endpoint, " entry with ID: ", id)

  # Fetch content from API
  content.ls <- tryCatch(
    {
      httr2::request(api.url) |>
        httr2::req_timeout(seconds = timeout) |>
        httr2::req_perform() |>
        httr2::resp_body_json()
    },
    error = function(e) {
      stop(
        "Failed to retrieve UCDP content for ",
        endpoint, " ID ", id, ". Error: ", e$message
      )
    }
  )

  # Flatten list contents for easier processing (convert sub-elements to data.frames)
  content.flat.ls <- purrr::map(
    .x = content.ls,
    .f = \(x){
      if(is.list(x)){
        purrr::map_dfr(.x = x,
                       .f = \(y){
                         tibble::as_tibble(y)
                       })
      } else {
        x
      }
    }
  )

  # Add entity metadata
  meta.ls <- list(
    entity_id = as.character(id),
    entity_type = endpoint,
    date_retrieved = Sys.time()
  )

  result.ls <- c(meta.ls, content.flat.ls)

  return(result.ls)
}
