extract_trends_queries <- function(url) {
  queries <- urltools::param_get(url, "q") |>
    unlist(use.names = FALSE) |>
    URLdecode()

  if (length(queries) != 1 || is.na(queries)) {
    stop("No query parameter found.")
  }

  queries <- strsplit(queries, ",", fixed = TRUE)[[1]]

  tibble::tibble(
    query = queries,
    query_type = ifelse(
      grepl("^/(m|g)/", queries),
      "topic",
      "term"
    )
  )
}
