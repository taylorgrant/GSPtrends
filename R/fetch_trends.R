.trends_env <- new.env(parent = emptyenv())

get_trends_handle <- function(
  cookie_url = "http://trends.google.com/Cookies/NID"
) {
  if (!exists("cookie_handler", envir = .trends_env, inherits = FALSE)) {
    handle <- curl::new_handle()

    curl::curl_fetch_memory(
      cookie_url,
      handle = handle
    )

    .trends_env[["cookie_handler"]] <- handle
  }

  .trends_env[["cookie_handler"]]
}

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
  stopifnot(
    length(keywords) %in% 1:5,
    !anyNA(keywords),
    !anyDuplicated(keywords),
    length(geo) == 1,
    length(time) == 1
  )

  # Replicate gtrendsR keyword encoding
  keyword_encoded <- keywords |>
    gsub("[+]", "%2B", x = _) |>
    gsub(" ", "+", x = _)

  property <- ifelse(gprop == "web", "", gprop)

  comparison_item <- data.frame(
    keyword = keyword_encoded,
    geo = geo,
    time = time,
    stringsAsFactors = FALSE
  )

  # Initialize persistent cookie handler
  handle <- get_trends_handle(cookie_url)

  # Construct explore payload
  token_payload <- list(
    comparisonItem = comparison_item,
    category = category,
    property = property
  )

  # Replicate gtrendsR explore URL construction
  explore_url <- paste0(
    URLencode(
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
        jsonlite::toJSON(token_payload, auto_unbox = TRUE)
      ),
      reserved = TRUE,
      repeated = TRUE
    ),
    URLencode(paste0("&tz=", tz))
  )

  # Retrieve explore response
  explore_resp <- curl::curl_fetch_memory(
    explore_url,
    handle = handle
  )

  if (explore_resp$status_code != 200) {
    stop("Explore endpoint: HTTP ", explore_resp$status_code)
  }

  # Parse JSON without simplifying nested structures
  explore <- explore_resp$content |>
    rawToChar() |>
    stringr::str_remove("(?s)^.*?(?=\\{)") |>
    jsonlite::fromJSON(simplifyVector = FALSE)

  # Select TIMESERIES widget by ID
  widgets <- purrr::keep(
    explore$widgets,
    \(x) identical(x$id, "TIMESERIES")
  )

  if (length(widgets) != 1) {
    stop("Expected exactly one TIMESERIES widget.")
  }

  widget <- widgets[[1]]

  # Construct direct multiline JSON request
  payload_json <- jsonlite::toJSON(
    widget$request,
    auto_unbox = TRUE,
    null = "null"
  )

  multiline_url <- paste0(
    "https://trends.google.com/trends/api/widgetdata/multiline",
    "?req=",
    URLencode(payload_json, reserved = TRUE),
    "&token=",
    widget$token,
    "&tz=",
    tz
  )

  # Retrieve time series
  multiline_resp <- curl::curl_fetch_memory(
    multiline_url,
    handle = handle
  )

  if (multiline_resp$status_code != 200) {
    stop("Multiline endpoint: HTTP ", multiline_resp$status_code)
  }

  result <- multiline_resp$content |>
    rawToChar() |>
    stringr::str_remove("(?s)^.*?(?=\\{)") |>
    jsonlite::fromJSON(simplifyVector = FALSE)

  timeline <- result$default$timelineData

  if (length(timeline) == 0) {
    stop("Google Trends returned no timeline data.")
  }

  # Construct output
  purrr::map_dfr(timeline, \(x) {
    tibble::tibble(
      date = as.POSIXct(
        as.numeric(x$time),
        origin = "1970-01-01",
        tz = "UTC"
      ),
      hits = as.integer(unlist(x$value)),
      keyword = keywords,
      geo = geo,
      time = time,
      gprop = gprop,
      category = category,
      is_partial = isTRUE(x$isPartial)
    )
  }) |>
    dplyr::arrange(match(keyword, keywords), date)
}
