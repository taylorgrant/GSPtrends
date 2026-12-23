search_topics <- function(
  keyword,
  hl = "en-US",
  cookie_url = "http://trends.google.com/Cookies/NID"
) {
  stopifnot(
    is.character(keyword),
    length(keyword) == 1,
    !is.na(keyword),
    nzchar(trimws(keyword))
  )

  keyword <- keyword |>
    stringr::str_squish()

  handle <- get_trends_handle(cookie_url)

  url <- paste0(
    "https://trends.google.com/trends/api/autocomplete/",
    URLencode(keyword, reserved = TRUE),
    "?hl=",
    hl
  )

  resp <- curl::curl_fetch_memory(
    url,
    handle = handle
  )

  if (resp$status_code != 200) {
    stop("Autocomplete endpoint: HTTP ", resp$status_code)
  }

  result <- resp$content |>
    rawToChar() |>
    stringr::str_remove("(?s)^.*?(?=\\{)") |>
    jsonlite::fromJSON()

  topics <- result$default$topics

  if (is.null(topics) || length(topics) == 0) {
    return(tibble::tibble(
      mid = character(),
      title = character(),
      type = character()
    ))
  }

  topics |>
    tibble::as_tibble() |>
    dplyr::select(mid, title, type)
}
