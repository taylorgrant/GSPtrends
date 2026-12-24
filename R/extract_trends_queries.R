#' Extract Queries from a Google Trends URL
#'
#' Extracts search terms and topic identifiers from the query
#' parameter of a Google Trends URL.
#'
#' @param url Character string containing a Google Trends URL
#'   with a `q` parameter.
#'
#' @details
#' Query values are separated by commas and URL-decoded.
#' Identifiers beginning with `/m/` or `/g/` are classified
#' as topics. All other values are classified as search terms.
#'
#' Query ordering and duplicate values are preserved.
#' Topic identifiers are classified by their prefix and are
#' not validated against Google Trends.
#'
#' @return A tibble with columns `query` and `query_type`,
#'   where query_type is either `"term"` or `"topic"`.
#'
#' @keywords internal
#' @noRd
extract_trends_queries <- function(url) {
  if (
    !is.character(url) ||
      length(url) != 1L ||
      is.na(url) ||
      !nzchar(trimws(url))
  ) {
    stop(
      "url must be a non-empty character string.",
      call. = FALSE
    )
  }

  queries <- urltools::param_get(url, "q") |>
    unlist(use.names = FALSE)

  if (
    length(queries) != 1L ||
      is.na(queries) ||
      !nzchar(queries)
  ) {
    stop(
      "No query parameter found.",
      call. = FALSE
    )
  }

  if (
    startsWith(queries, ",") ||
      endsWith(queries, ",") ||
      grepl(",,", queries, fixed = TRUE)
  ) {
    stop(
      "Query parameter contains empty values.",
      call. = FALSE
    )
  }

  queries <- strsplit(
    queries,
    ",",
    fixed = TRUE
  )[[1L]]

  queries <- queries |>
    gsub(
      "+",
      " ",
      x = _,
      fixed = TRUE
    ) |>
    utils::URLdecode() |>
    trimws()

  if (any(!nzchar(queries))) {
    stop(
      "Query parameter contains empty values.",
      call. = FALSE
    )
  }

  tibble::tibble(
    query = queries,
    query_type = ifelse(
      grepl("^/(m|g)/", queries),
      "topic",
      "term"
    )
  )
}
