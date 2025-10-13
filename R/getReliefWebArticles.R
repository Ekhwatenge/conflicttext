#' Get ReliefWeb Articles
#'
#' Retrieves articles and metadata from the ReliefWeb API for a specified theme
#' and optionally filtered by country. Handles pagination automatically for large
#' result sets.
#'
#' @param appname Character. ReliefWeb API appname credential.
#' @param theme Character. Theme/topic as listed by ReliefWeb (e.g., "Mine Action").
#' @param country Character. Optional. Country name for filtering (e.g., "Syria").
#'   If NULL, retrieves all articles for the theme regardless of country.
#' @param date.from Date or character. Optional. Start date for filtering articles.
#'   Can be a Date object (e.g., as.Date("2024-06-01")), POSIXct/POSIXlt object,
#'   or character string in ISO format. Will be converted to UTC timezone.
#'
#' @return A list containing two data frames:
#'   \itemize{
#'     \item articles.df: Data frame with columns id, uuid, url, origin, title,
#'       date_original, date_created, date_changed, country, primary_country,
#'       source, format, language, headline_title, headline_summary, text
#'     \item no_text.df: Data frame with URLs that had no text content
#'   }
#' @export
#'
#' @importFrom httr2 request req_url_query req_perform resp_body_json
#' @importFrom purrr map flatten_chr compact map_lgl map_dfr map_chr
#' @importFrom tibble tibble as_tibble
#'
#' @examples
#' \dontrun{
#' # Get all Mine Action articles
#' all.ls <- getReliefWebArticles(
#'   appname = "myapp",
#'   theme = "Mine Action"
#' )
#'
#' # Get Mine Action articles for Syria from a specific date
#' syria.ls <- getReliefWebArticles(
#'   appname = "myapp",
#'   theme = "Mine Action",
#'   country = "Syria",
#'   date.from = as.Date("2024-06-01")
#' )
#' }
getReliefWebArticles <- function(appname, theme, country = NULL, date.from = NULL) {

  # Validate inputs
  if (!is.character(appname) || nchar(appname) == 0) {
    stop("Argument 'appname' must be a non-empty character string")
  }
  if (!is.character(theme) || nchar(theme) == 0) {
    stop("Argument 'theme' must be a non-empty character string")
  }
  if (!is.null(country) && (!is.character(country) || nchar(country) == 0)) {
    stop("Argument 'country' must be NULL or a non-empty character string")
  }

  # Convert date.from to ISO 8601 format if provided
  if (!is.null(date.from)) {
    if (inherits(date.from, "Date")) {
      date.from <- as.POSIXct(date.from, tz = "UTC")
    } else if (inherits(date.from, c("POSIXct", "POSIXlt"))) {
      date.from <- as.POSIXct(date.from, tz = "UTC")
    } else if (is.character(date.from)) {
      tryCatch(
        {
          date.from <- as.POSIXct(date.from, tz = "UTC")
        },
        error = function(e) {
          stop("Argument 'date.from' as character must be in a format parseable by as.POSIXct")
        }
      )
    } else {
      stop("Argument 'date.from' must be a Date, POSIXct, POSIXlt, or character object")
    }

    date.from.formatted <- format(date.from, format = "%Y-%m-%dT%H:%M:%S+00:00")
  } else {
    date.from.formatted <- NULL
  }

  # Build initial request with theme filter
  base.url <- "https://api.reliefweb.int/v2/reports"

  # Start with theme filter
  condition.index <- 0
  req <- httr2::request(base.url) |>
    httr2::req_url_query(
      appname = appname,
      `filter[conditions][0][field]` = "theme",
      `filter[conditions][0][value]` = theme,
      limit = 1000
    )

  # Add country filter if provided
  if (!is.null(country)) {
    condition.index <- 1
    req <- req |>
      httr2::req_url_query(
        `filter[conditions][1][field]` = "country",
        `filter[conditions][1][value]` = country,
        `filter[operator]` = "AND"
      )
  }

  # Add date filter if provided
  if (!is.null(date.from.formatted)) {
    condition.index <- condition.index + 1
    filter.field.name <- paste0("filter[conditions][", condition.index, "][field]")
    filter.value.name <- paste0("filter[conditions][", condition.index, "][value][from]")

    query.params <- list()
    query.params[[filter.field.name]] <- "date.created"
    query.params[[filter.value.name]] <- date.from.formatted

    if (!is.null(country)) {
      query.params[["filter[operator]"]] <- "AND"
    }

    req <- req |>
      httr2::req_url_query(!!!query.params)
  }

  # Get initial response to determine total count
  filter.msg <- paste0("theme: ", theme)
  if (!is.null(country)) {
    filter.msg <- paste0(filter.msg, ", country: ", country)
  }
  if (!is.null(date.from.formatted)) {
    filter.msg <- paste0(filter.msg, ", from: ", date.from.formatted)
  }
  message("Fetching initial batch of reports (", filter.msg, ")...")

  initial.resp <- httr2::req_perform(req)
  initial.content <- initial.resp |>
    httr2::resp_body_json()

  total.count <- initial.content$totalCount
  message("Total reports available: ", total.count)

  # Collect all report URLs with pagination
  all.hrefs <- purrr::map(initial.content$data, "href") |>
    purrr::flatten_chr()

  # Handle pagination if needed
  if (total.count > 1000) {
    n.pages <- ceiling((total.count - 1000) / 1000)
    message("Fetching ", n.pages, " additional page(s)...")

    offsets <- seq(from = 1000, by = 1000, length.out = n.pages)

    additional.hrefs <- purrr::map(
      .x = offsets,
      .f = function(offset) {
        req.page <- req |>
          httr2::req_url_query(offset = offset)

        resp.page <- httr2::req_perform(req.page)
        content.page <- resp.page |> httr2::resp_body_json()

        purrr::map(content.page$data, "href") |>
          purrr::flatten_chr()
      }
    ) |>
      purrr::flatten_chr()

    all.hrefs <- c(all.hrefs, additional.hrefs)
  }

  message("Retrieving full text for ", length(all.hrefs), " reports...")

  # Fetch full content for each article
  articles.ls <- purrr::map(
    .x = all.hrefs,
    .f = function(href) {
      tryCatch(
        {
          resp <- httr2::request(href) |>
            httr2::req_perform()

          content <- resp |>
            httr2::resp_body_json()

          # Validate response structure
          if (is.null(content$data) || is.null(content$data[[1]]$fields)) {
            warning("Invalid response structure for URL: ", href)
            return(NULL)
          }

          fields <- content$data[[1]]$fields

          # Extract id (numeric ReliefWeb ID)
          id.str <- if (!is.null(fields$id)) {
            as.character(fields$id)
          } else {
            NA_character_
          }

          # Extract uuid
          uuid.str <- if (!is.null(fields$uuid)) {
            as.character(fields$uuid)
          } else {
            NA_character_
          }

          # Extract origin URL (original article URL)
          url.str <- if (!is.null(fields$url_alias) && length(fields$url_alias) > 0) {
            as.character(fields$url_alias[[1]])
          } else {
            NA_character_
          }

          # Extract origin URL (original article URL)
          origin.str <- if (!is.null(fields$origin) && length(fields$origin) > 0) {
            as.character(fields$origin[[1]])
          } else {
            NA_character_
          }

          # Extract title
          title.str <- if (!is.null(fields$title)) {
            as.character(fields$title)
          } else {
            NA_character_
          }

          # Extract dates
          date.original <- if (!is.null(fields$date$original)) {
            as.character(fields$date$original)
          } else {
            NA_character_
          }

          date.created <- if (!is.null(fields$date$created)) {
            as.character(fields$date$created)
          } else {
            NA_character_
          }

          date.changed <- if (!is.null(fields$date$changed)) {
            as.character(fields$date$changed)
          } else {
            NA_character_
          }

          # Extract country (all countries mentioned)
          country.str <- if (!is.null(fields$country) && length(fields$country) > 0) {
            purrr::map_chr(fields$country, "name") |>
              paste(collapse = " - ")
          } else {
            NA_character_
          }

          # Extract country (all countries mentioned)
          country.iso.str <- if (!is.null(fields$country) && length(fields$country) > 0) {
            purrr::map_chr(fields$country, "iso3") |>
              toupper() |>
              paste(collapse = " - ")
          } else {
            NA_character_
          }

          # Extract primary country
          primary.country.str <- if (!is.null(fields$primary_country) &&
                                     length(fields$primary_country) > 0) {
            if (!is.null(fields$primary_country$name)) {
              as.character(fields$primary_country$name)
            } else {
              NA_character_
            }
          } else {
            NA_character_
          }

          # Extract source
          source.str <- if (!is.null(fields$source) && length(fields$source) > 0) {
            purrr::map_chr(fields$source, "name") |>
              paste(collapse = " - ")
          } else {
            NA_character_
          }

          # Extract format
          format.str <- if (!is.null(fields$format) && length(fields$format) > 0) {
            if (!is.null(fields$format[[1]]$name)) {
              as.character(fields$format[[1]]$name)
            } else {
              NA_character_
            }
          } else {
            NA_character_
          }

          # Extract language
          language.str <- if (!is.null(fields$language) && length(fields$language) > 0) {
            if (!is.null(fields$language[[1]]$name)) {
              as.character(fields$language[[1]]$name)
            } else {
              NA_character_
            }
          } else {
            NA_character_
          }

          # Extract body text
          text.str <- if (!is.null(fields$body)) {
            as.character(fields$body)
          } else {
            NA_character_
          }

          result.ls <- list(
            id = id.str,
            uuid = uuid.str,
            url = url.str,
            origin = origin.str,
            title = title.str,
            date_original = date.original,
            date_created = date.created,
            date_changed = date.changed,
            country = country.str,
            country_iso3c = country.iso.str,
            primary_country = primary.country.str,
            source = source.str,
            format = format.str,
            language = language.str,
            text = text.str
          )

          return(result.ls)
        },
        error = function(e) {
          warning("Failed to fetch article from URL: ", href, " - Error: ", e$message)
          return(NULL)
        }
      )
    }
  )

  # Remove NULL entries (failed requests)
  articles.ls <- purrr::compact(articles.ls)

  # Separate successful and failed retrievals based on text availability
  has.text <- purrr::map_lgl(
    .x = articles.ls,
    .f = function(x) !is.na(x$text) && nchar(x$text) > 0
  )

  articles.df <- articles.ls[has.text] |>
    purrr::map_dfr(tibble::as_tibble)

  no.text.df <- tibble::tibble(
    url = purrr::map_chr(articles.ls[!has.text], "url")
  )

  message("Successfully retrieved ", nrow(articles.df), " unique articles")
  if (nrow(no.text.df) > 0) {
    warning(nrow(no.text.df), " reports had no text content")
  }

  result.ls <- list(
    articles.df = articles.df,
    no_text.df = no.text.df
  )

  return(result.ls)
}
