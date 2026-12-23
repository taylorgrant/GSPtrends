#' Parse Google Trends Search Interest Values
#'
#' Converts reported Google Trends search interest values to numeric
#' values while preserving their original representation and
#' measurement status.
#'
#' @param data A data frame containing a `hits` column of reported
#'   Google Trends search interest values.
#' @param below_one Numeric scalar strictly between 0 and 1 used
#'   to represent values reported as `"<1"`. Defaults to `0.5`.
#'
#' @details
#' Reported search interest values are classified into four
#' measurement statuses:
#'
#' - `"observed"`: Positive numeric search interest.
#' - `"reported_zero"`: Search interest reported as zero.
#' - `"censored"`: Search interest reported as `"<1"`.
#' - `"missing"`: Missing search interest.
#'
#' Values reported as `"<1"` are replaced with `below_one`.
#' The default value of 0.5 represents the midpoint of the
#' censoring interval, rather than an estimate of the underlying
#' search interest.
#'
#' A reported zero does not necessarily indicate an absence of
#' searches. The ability to distinguish censored values from
#' reported zeros depends on the representation provided by the
#' original data source.
#'
#' All other columns, including timestamps and partial observation
#' indicators, are preserved.
#'
#' @return A data frame with the original columns and the following
#'   modifications:
#'   \describe{
#'     \item{hits}{Numeric search interest value.}
#'     \item{hits_raw}{Original search interest value as a
#'       character string.}
#'     \item{hits_status}{Character string identifying the
#'       measurement status.}
#'   }
#'
#' @seealso [fetch_trends()], [get_trends()], [assess_quality()]
#'
#' @examples
#' data <- data.frame(
#'   hits = c("100", "25", "<1", "0", NA)
#' )
#'
#' parse_trends(data)
#' parse_trends(data, below_one = 0.25)
#'
#' @export
parse_trends <- function(data, below_one = 0.5) {
  # VALIDATE INPUTS ------------------------------------------------------

  if (!is.data.frame(data) || !"hits" %in% names(data)) {
    stop(
      "data must be a data frame containing a hits column.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(below_one) ||
      length(below_one) != 1L ||
      !is.finite(below_one) ||
      below_one <= 0 ||
      below_one >= 1
  ) {
    stop(
      "below_one must be a numeric value between 0 and 1, exclusive.",
      call. = FALSE
    )
  }

  if (any(c("hits_raw", "hits_status") %in% names(data))) {
    stop(
      "data already contains hits_raw or hits_status. ",
      "Supply unparsed search interest data.",
      call. = FALSE
    )
  }

  # PARSE REPORTED VALUES ------------------------------------------------

  raw <- as.character(data$hits)

  numeric_hits <- suppressWarnings(
    as.numeric(
      dplyr::if_else(
        raw == "<1",
        as.character(below_one),
        raw
      )
    )
  )

  invalid <- !is.na(raw) &
    (!is.finite(numeric_hits) |
      numeric_hits < 0 |
      numeric_hits > 100)

  if (any(invalid)) {
    stop(
      "Invalid search interest values: ",
      paste(
        utils::head(unique(raw[invalid]), 5L),
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  # CLASSIFY MEASUREMENT STATUS ------------------------------------------

  data |>
    dplyr::mutate(
      hits_raw = .env$raw,

      hits_status = dplyr::case_when(
        is.na(hits_raw) ~ "missing",
        hits_raw == "<1" ~ "censored",
        .env$numeric_hits == 0 ~ "reported_zero",
        TRUE ~ "observed"
      ),

      hits = .env$numeric_hits
    ) |>
    dplyr::relocate(
      hits_raw,
      hits_status,
      .after = hits
    )
}
