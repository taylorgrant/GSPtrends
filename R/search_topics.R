#' Search Google Trends Topics
#'
#' Searches the Google Trends autocomplete endpoint for topics
#' associated with a supplied search term.
#'
#' @param keyword A non-empty character string to search for.
#' @param hl Character string specifying the request language.
#'   Defaults to `"en-US"`.
#' @param cookie_url Character string specifying the URL used
#'   to initialize the HTTP session.
#'
#' @details
#' Google Trends topics represent entities or concepts rather than
#' individual search terms. A topic may aggregate related searches,
#' alternative spellings and searches across multiple languages.
#'
#' Topic identifiers can be supplied to [fetch_trends()] or
#' [get_trends()] in place of literal search terms.
#'
#' Topic-based search interest may differ from search-term-based
#' interest in both magnitude and temporal variation. Topic
#' selection should therefore be consistent with the intended
#' measurement objective.
#'
#' The order of returned topics follows the autocomplete response
#' provided by Google. It does not represent a ranking by search
#' volume.
#'
#' This function accesses an undocumented Google Trends endpoint.
#' Endpoint behavior and availability may change without notice.
#'
#' @return A tibble containing three character columns:
#'   \describe{
#'     \item{mid}{Google Trends topic identifier.}
#'     \item{title}{Topic display name.}
#'     \item{type}{Topic description or entity type.}
#'   }
#'
#'   If no matching topics are returned, the function returns
#'   a zero-row tibble with the same column structure.
#'
#' @seealso [fetch_trends()], [get_trends()]
#'
#' @examples
#' \dontrun{
#' search_topics("BMW")
#' search_topics("Apple")
#' }
#'
#' @export
search_topics <- function(
  keyword,
  hl = "en-US",
  cookie_url = "http://trends.google.com/Cookies/NID"
) {
  # VALIDATE INPUTS ------------------------------------------------------

  if (
    !is.character(keyword) ||
      length(keyword) != 1L ||
      is.na(keyword) ||
      !nzchar(trimws(keyword))
  ) {
    stop(
      "keyword must be a non-empty character string.",
      call. = FALSE
    )
  }

  if (
    !is.character(hl) ||
      length(hl) != 1L ||
      is.na(hl) ||
      !nzchar(trimws(hl))
  ) {
    stop(
      "hl must be a non-empty character string.",
      call. = FALSE
    )
  }

  if (
    !is.character(cookie_url) ||
      length(cookie_url) != 1L ||
      is.na(cookie_url) ||
      !nzchar(trimws(cookie_url))
  ) {
    stop(
      "cookie_url must be a non-empty character string.",
      call. = FALSE
    )
  }

  # CONSTRUCT REQUEST ----------------------------------------------------

  keyword <- stringr::str_squish(keyword)

  handle <- get_trends_handle(cookie_url)

  url <- paste0(
    "https://trends.google.com/trends/api/autocomplete/",
    utils::URLencode(keyword, reserved = TRUE),
    "?hl=",
    hl
  )

  # RETRIEVE RESPONSE ----------------------------------------------------

  resp <- curl::curl_fetch_memory(
    url,
    handle = handle
  )

  if (resp$status_code == 429L) {
    stop(
      "Autocomplete endpoint: HTTP 429 (Too Many Requests).",
      call. = FALSE
    )
  }

  if (resp$status_code != 200L) {
    stop(
      "Autocomplete endpoint: HTTP ",
      resp$status_code,
      call. = FALSE
    )
  }

  # PARSE RESPONSE -------------------------------------------------------

  result <- tryCatch(
    resp$content |>
      rawToChar() |>
      stringr::str_remove("(?s)^.*?(?=\\{)") |>
      jsonlite::fromJSON(),

    error = function(e) {
      stop(
        "Autocomplete endpoint returned an invalid JSON response: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  if (
    !is.list(result) ||
      !"default" %in% names(result) ||
      !is.list(result$default)
  ) {
    stop(
      "Unexpected Google Trends autocomplete response structure.",
      call. = FALSE
    )
  }

  topics <- result$default$topics

  # CONSTRUCT OUTPUT -----------------------------------------------------

  if (is.null(topics) || length(topics) == 0L) {
    return(
      tibble::tibble(
        mid = character(),
        title = character(),
        type = character()
      )
    )
  }

  required_columns <- c("mid", "title", "type")

  if (
    !is.data.frame(topics) ||
      !all(required_columns %in% names(topics))
  ) {
    stop(
      "Google Trends returned an unexpected topic structure.",
      call. = FALSE
    )
  }

  topics |>
    tibble::as_tibble() |>
    dplyr::select(dplyr::all_of(required_columns)) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::everything(),
        as.character
      )
    )
}
