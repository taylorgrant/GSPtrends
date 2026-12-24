#' Plan Google Trends Queries
#'
#' Partitions a set of keywords into Google Trends queries using
#' a common anchor to support cross-query calibration.
#'
#' @param keywords Character vector of search terms or topic
#'   identifiers. Leading and trailing whitespace is removed,
#'   and duplicate keywords are discarded.
#' @param anchor Character string identifying the keyword shared
#'   across queries. If `NULL`, the first keyword is used.
#' @param max_keywords Maximum number of keywords per query.
#'   Must be an integer between 2 and 5.
#'
#' @details
#' If the number of unique keywords does not exceed `max_keywords`,
#' all keywords are assigned to a single query.
#'
#' Otherwise, one position in each query is reserved for the
#' anchor. The remaining keywords are partitioned into groups
#' of up to `max_keywords - 1` keywords.
#'
#' This produces the minimum number of queries required under
#' a common-anchor design.
#'
#' The function does not assess anchor suitability or measurement
#' precision. These are addressed downstream through quality
#' assessment and adaptive query refinement.
#'
#' @return A named list of character vectors, with each element
#'   representing a query. Query names follow the sequence
#'   `"q1"`, `"q2"`, and so on.
#'
#' @keywords internal
#' @noRd
plan_queries <- function(
  keywords,
  anchor = NULL,
  max_keywords = 5L
) {
  # VALIDATE KEYWORDS ----------------------------------------------------

  if (!is.character(keywords) || anyNA(keywords)) {
    stop(
      "Keywords must be a character vector without missing values.",
      call. = FALSE
    )
  }

  keywords <- unique(trimws(keywords))

  if (length(keywords) == 0L || any(!nzchar(keywords))) {
    stop(
      "Supply at least one non-empty keyword.",
      call. = FALSE
    )
  }

  # VALIDATE QUERY SIZE --------------------------------------------------

  if (
    length(max_keywords) != 1L ||
      !is.numeric(max_keywords) ||
      is.na(max_keywords) ||
      !max_keywords %in% 2:5
  ) {
    stop(
      "max_keywords must be an integer between 2 and 5.",
      call. = FALSE
    )
  }

  # VALIDATE ANCHOR ------------------------------------------------------

  if (is.null(anchor)) {
    anchor <- keywords[1L]
  } else {
    if (
      !is.character(anchor) ||
        length(anchor) != 1L ||
        is.na(anchor)
    ) {
      stop(
        "The anchor must be one of the supplied keywords.",
        call. = FALSE
      )
    }

    anchor <- trimws(anchor)

    if (!anchor %in% keywords) {
      stop(
        "The anchor must be one of the supplied keywords.",
        call. = FALSE
      )
    }
  }

  # SINGLE QUERY ---------------------------------------------------------

  if (length(keywords) <= max_keywords) {
    return(list(q1 = keywords))
  }

  # MULTIPLE QUERIES -----------------------------------------------------

  remaining <- setdiff(keywords, anchor)
  capacity <- max_keywords - 1L

  groups <- split(
    remaining,
    ceiling(seq_along(remaining) / capacity)
  )

  queries <- lapply(
    groups,
    \(x) c(anchor, x)
  )

  names(queries) <- paste0("q", seq_along(queries))

  queries
}
