plan_queries <- function(
  keywords,
  anchor = NULL,
  max_keywords = 5L
) {
  if (!is.character(keywords) || anyNA(keywords)) {
    stop(
      "Keywords must be a character vector without missing values.",
      call. = FALSE
    )
  }

  keywords <- unique(trimws(keywords))

  if (length(keywords) == 0L || any(!nzchar(keywords))) {
    stop("Supply at least one non-empty keyword.", call. = FALSE)
  }

  if (
    length(max_keywords) != 1L ||
      !is.numeric(max_keywords) ||
      is.na(max_keywords) ||
      !max_keywords %in% 2:5
  ) {
    stop("max_keywords must be an integer between 2 and 5.", call. = FALSE)
  }

  if (!is.null(anchor)) {
    if (
      !is.character(anchor) ||
        length(anchor) != 1L ||
        is.na(anchor) ||
        !anchor %in% keywords
    ) {
      stop("The anchor must be one of the supplied keywords.", call. = FALSE)
    }
  } else {
    anchor <- keywords[1]
  }

  # A single query requires no calibration
  if (length(keywords) <= max_keywords) {
    return(list(q1 = keywords))
  }

  # Reserve one slot in each query for the anchor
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
