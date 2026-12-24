.trends_env <- new.env(parent = emptyenv())


# HTTP SESSION -----------------------------------------------------------

get_trends_handle <- function(
  cookie_url = "http://trends.google.com/Cookies/NID"
) {
  cached_handle <- .trends_env[["cookie_handler"]]
  cached_url <- .trends_env[["cookie_url"]]

  if (
    is.null(cached_handle) ||
      !identical(cached_url, cookie_url)
  ) {
    handle <- curl::new_handle()

    curl::curl_fetch_memory(
      cookie_url,
      handle = handle
    )

    .trends_env[["cookie_handler"]] <- handle
    .trends_env[["cookie_url"]] <- cookie_url
  }

  .trends_env[["cookie_handler"]]
}


# PAYLOAD ENCODING -------------------------------------------------------

encode_trends_payload <- function(
  URL,
  reserved = FALSE,
  repeated = FALSE
) {
  if (
    !repeated &&
      grepl("%[[:xdigit:]]{2}", URL, useBytes = TRUE)
  ) {
    return(URL)
  }

  OK <- paste0(
    "[^",
    if (!reserved) "][!'()*;=/?@#",
    "ABCDEFGHIJKLMNOPQRSTUVWXYZ",
    "abcdefghijklmnopqrstuvwxyz0123456789._~,:%+-",
    "]"
  )

  x <- strsplit(URL, "")[[1L]]
  z <- grep(OK, x)

  if (length(z)) {
    x[z] <- vapply(
      x[z],
      \(x) {
        paste0(
          "%",
          toupper(as.character(charToRaw(x))),
          collapse = ""
        )
      },
      character(1)
    )
  }

  paste(x, collapse = "")
}


# FETCH GOOGLE TRENDS ----------------------------------------------------

#' Retrieve Google Trends Search Interest
#'
#' Retrieves search interest over time for up to five keywords or
#' Google Trends topic identifiers in a single query.
#'
#' @param keywords Character vector of one to five unique search terms
#'   or Google Trends topic identifiers.
#' @param geo Character string specifying the geographic region.
#'   Defaults to `"US"`. Use `""` for worldwide search interest.
#' @param time Character string specifying the requested time range.
#'   Accepts Google Trends relative time ranges, such as
#'   `"today+5-y"`, `"now 7-d"` and `"now 4-H"`, or an explicit
#'   date range in `"YYYY-MM-DD YYYY-MM-DD"` format.
#' @param category Non-negative integer specifying the Google Trends
#'   category. Defaults to `0`, representing all categories.
#' @param gprop Character string specifying the Google search property.
#'   One of `"web"`, `"images"`, `"news"`, `"youtube"` or
#'   `"froogle"`.
#' @param hl Character string specifying the request language.
#'   Defaults to `"en-US"`.
#' @param tz Numeric time zone offset, in minutes, supplied to Google
#'   Trends. Defaults to `0`. Returned timestamps are represented
#'   in UTC.
#' @param cookie_url Character string specifying the URL used to
#'   initialize the HTTP session.
#'
#' @details
#' Search interest is normalized by Google Trends within the requested
#' query, geography, time range, category and search property.
#' Returned values are relative indices ranging from 0 to 100,
#' rather than absolute search volumes.
#'
#' Keywords retrieved within the same query share a common
#' normalization scale. Values from separate queries should not
#' be compared directly without appropriate calibration.
#'
#' Temporal resolution is determined by Google Trends based on the
#' requested time range. Timestamps are preserved as POSIXct values,
#' including intraday observations.
#'
#' A persistent HTTP handle is reused within the R session to
#' maintain cookies across requests.
#'
#' This function accesses undocumented Google Trends endpoints.
#' Endpoint behavior, response structures, rate limits and
#' availability may change without notice.
#'
#' Google Trends may return different values for repeated requests
#' with identical parameters. A reported zero does not necessarily
#' indicate an absence of searches.
#'
#' For retrieval involving more than five keywords or adaptive
#' cross-query calibration, use [get_trends()].
#'
#' @return A tibble containing one row per keyword and observation
#'   timestamp, with the following columns:
#'   \describe{
#'     \item{date}{Observation timestamp as POSIXct in UTC.}
#'     \item{hits}{Integer search interest index reported by
#'       Google Trends.}
#'     \item{keyword}{Original search term or topic identifier.}
#'     \item{geo}{Requested geographic region.}
#'     \item{time}{Requested time range.}
#'     \item{gprop}{Requested search property.}
#'     \item{category}{Requested category identifier.}
#'     \item{is_partial}{Logical indicator of whether Google Trends
#'       identifies the observation as partial.}
#'   }
#'
#' @seealso [get_trends()], [parse_trends()], [search_topics()]
#'
#' @examples
#' \dontrun{
#' fetch_trends(
#'   keywords = c("BMW", "Audi", "Lexus"),
#'   geo = "US",
#'   time = "today+5-y"
#' )
#'
#' fetch_trends(
#'   keywords = "BMW",
#'   geo = "US",
#'   time = "now 7-d"
#' )
#' }
#'
#' @export
fetch_trends <- function(
  keywords,
  geo = "US",
  time = "today+5-y",
  category = 0,
  gprop = "web",
  hl = "en-US",
  tz = 0,
  cookie_url = "http://trends.google.com/Cookies/NID"
) {
  # VALIDATE INPUTS ------------------------------------------------------

  if (
    !is.character(keywords) ||
      !length(keywords) %in% 1:5 ||
      anyNA(keywords) ||
      any(!nzchar(trimws(keywords))) ||
      anyDuplicated(keywords) > 0L
  ) {
    stop(
      "keywords must contain one to five unique, ",
      "non-empty character strings.",
      call. = FALSE
    )
  }

  if (
    !is.character(geo) ||
      length(geo) != 1L ||
      is.na(geo)
  ) {
    stop(
      "geo must be a single character string.",
      call. = FALSE
    )
  }

  if (
    !is.character(time) ||
      length(time) != 1L ||
      is.na(time) ||
      !nzchar(trimws(time))
  ) {
    stop(
      "time must be a non-empty character string.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(category) ||
      length(category) != 1L ||
      !is.finite(category) ||
      category < 0 ||
      category != floor(category)
  ) {
    stop(
      "category must be a non-negative integer.",
      call. = FALSE
    )
  }

  valid_properties <- c(
    "web",
    "images",
    "news",
    "youtube",
    "froogle"
  )

  if (
    !is.character(gprop) ||
      length(gprop) != 1L ||
      is.na(gprop) ||
      !gprop %in% valid_properties
  ) {
    stop(
      "gprop must be one of: ",
      paste(valid_properties, collapse = ", "),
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
    !is.numeric(tz) ||
      length(tz) != 1L ||
      !is.finite(tz)
  ) {
    stop(
      "tz must be a finite numeric offset in minutes.",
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

  # HTTP RESPONSE VALIDATION ---------------------------------------------

  check_response <- function(response, endpoint) {
    if (response$status_code == 429L) {
      stop(
        endpoint,
        " endpoint: HTTP 429 (Too Many Requests).",
        call. = FALSE
      )
    }

    if (response$status_code != 200L) {
      stop(
        endpoint,
        " endpoint: HTTP ",
        response$status_code,
        call. = FALSE
      )
    }

    invisible(response)
  }

  # JSON RESPONSE PARSING ------------------------------------------------

  parse_response <- function(response, endpoint) {
    tryCatch(
      response$content |>
        rawToChar() |>
        stringr::str_remove("(?s)^.*?(?=\\{)") |>
        jsonlite::fromJSON(simplifyVector = FALSE),

      error = function(e) {
        stop(
          endpoint,
          " endpoint returned an invalid JSON response: ",
          conditionMessage(e),
          call. = FALSE
        )
      }
    )
  }

  # ENCODE KEYWORDS ------------------------------------------------------

  keyword_encoded <- keywords |>
    gsub("[+]", "%2B", x = _) |>
    gsub(" ", "+", x = _)

  property <- if (gprop == "web") "" else gprop

  comparison_item <- data.frame(
    keyword = keyword_encoded,
    geo = geo,
    time = time,
    stringsAsFactors = FALSE
  )

  # INITIALIZE HTTP SESSION ----------------------------------------------

  handle <- get_trends_handle(cookie_url)

  # CONSTRUCT EXPLORE PAYLOAD --------------------------------------------

  token_payload <- list(
    comparisonItem = comparison_item,
    category = category,
    property = property
  )

  explore_url <- paste0(
    utils::URLencode(
      paste0(
        "https://trends.google.com/trends/api/explore",
        "?hl=",
        hl,
        "&tz=",
        tz,
        "&req="
      )
    ),
    encode_trends_payload(
      as.character(
        jsonlite::toJSON(
          token_payload,
          auto_unbox = TRUE
        )
      ),
      reserved = TRUE,
      repeated = TRUE
    ),
    utils::URLencode(paste0("&tz=", tz))
  )

  # RETRIEVE EXPLORE RESPONSE ---------------------------------------------

  explore_resp <- curl::curl_fetch_memory(
    explore_url,
    handle = handle
  )

  check_response(explore_resp, "Explore")

  explore <- parse_response(
    explore_resp,
    "Explore"
  )

  # IDENTIFY TIMESERIES WIDGET -------------------------------------------

  widgets <- purrr::keep(
    explore$widgets,
    \(x) identical(x$id, "TIMESERIES")
  )

  if (length(widgets) != 1L) {
    stop(
      "Expected exactly one TIMESERIES widget.",
      call. = FALSE
    )
  }

  widget <- widgets[[1L]]

  if (
    is.null(widget$request) ||
      !is.character(widget$token) ||
      length(widget$token) != 1L ||
      is.na(widget$token) ||
      !nzchar(widget$token)
  ) {
    stop(
      "TIMESERIES widget is missing a valid request or token.",
      call. = FALSE
    )
  }

  # CONSTRUCT MULTILINE REQUEST ------------------------------------------

  payload_json <- jsonlite::toJSON(
    widget$request,
    auto_unbox = TRUE,
    null = "null"
  )

  multiline_url <- paste0(
    "https://trends.google.com/trends/api/widgetdata/multiline",
    "?req=",
    utils::URLencode(
      payload_json,
      reserved = TRUE
    ),
    "&token=",
    widget$token,
    "&tz=",
    tz
  )

  # RETRIEVE TIME SERIES -------------------------------------------------

  multiline_resp <- curl::curl_fetch_memory(
    multiline_url,
    handle = handle
  )

  check_response(multiline_resp, "Multiline")

  result <- parse_response(
    multiline_resp,
    "Multiline"
  )

  timeline <- result$default$timelineData

  if (length(timeline) == 0L) {
    stop(
      "Google Trends returned no timeline data.",
      call. = FALSE
    )
  }

  # CONSTRUCT OUTPUT -----------------------------------------------------

  output <- purrr::map_dfr(
    timeline,
    \(x) {
      timestamp <- suppressWarnings(
        as.numeric(x$time)
      )

      if (
        length(timestamp) != 1L ||
          !is.finite(timestamp)
      ) {
        stop(
          "Google Trends returned an invalid timestamp.",
          call. = FALSE
        )
      }

      values <- unlist(x$value)

      if (length(values) != length(keywords)) {
        stop(
          "Google Trends returned ",
          length(values),
          " values for ",
          length(keywords),
          " requested keywords at timestamp ",
          x$time,
          ".",
          call. = FALSE
        )
      }

      tibble::tibble(
        date = as.POSIXct(
          timestamp,
          origin = "1970-01-01",
          tz = "UTC"
        ),
        hits = as.integer(values),
        keyword = keywords,
        geo = geo,
        time = time,
        gprop = gprop,
        category = category,
        is_partial = isTRUE(x$isPartial)
      )
    }
  )

  output |>
    dplyr::arrange(
      match(keyword, keywords),
      date
    )
}
