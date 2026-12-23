#' Calculate Share of Search
#'
#' Calculates each keyword's proportion of total calibrated
#' search interest at each timestamp.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   and `hits_calibrated` columns, with one observation
#'   per keyword per timestamp.
#'
#' @details
#' Share is calculated by dividing each keyword's calibrated
#' search interest by the total calibrated search interest
#' across all keywords at the same timestamp.
#'
#' The competitive universe is defined by all unique keywords
#' in the supplied dataset.
#'
#' Share is undefined when any keyword is absent or has missing
#' calibrated interest at a timestamp, or when total calibrated
#' interest is zero.
#'
#' Shares are expressed as proportions between zero and one.
#' They represent relative search interest within the supplied
#' competitive universe, not absolute market share or share
#' of all Google searches.
#'
#' Calibrated interest values must be non-negative but are
#' not restricted to the original Google Trends 0-100 scale.
#'
#' @return The input data with two additional columns:
#' \describe{
#'   \item{total_hits}{Total calibrated search interest across
#'     all keywords at each timestamp.}
#'   \item{share}{Keyword-level share of total calibrated
#'     search interest.}
#' }
#'
#' @examples
#' data <- data.frame(
#'   date = rep(as.Date("2024-01-01"), 3),
#'   keyword = c("BMW", "Audi", "Lexus"),
#'   hits_calibrated = c(60, 30, 30)
#' )
#'
#' calculate_share(data)
#'
#' @export
calculate_share <- function(data) {
  required_cols <- c("date", "keyword", "hits_calibrated")

  if (
    !is.data.frame(data) ||
      !all(required_cols %in% names(data))
  ) {
    stop(
      "Data must contain date, keyword, and hits_calibrated.",
      call. = FALSE
    )
  }

  if (!inherits(data$date, c("Date", "POSIXct"))) {
    stop("date must be Date or POSIXct.", call. = FALSE)
  }

  if (
    anyNA(data$date) ||
      any(!is.finite(as.numeric(data$date))) ||
      anyNA(data$keyword)
  ) {
    stop(
      "Dates and keywords must be valid and non-missing.",
      call. = FALSE
    )
  }

  if (!is.numeric(data$hits_calibrated)) {
    stop(
      "hits_calibrated must be numeric.",
      call. = FALSE
    )
  }

  if (
    any(
      !is.na(data$hits_calibrated) &
        (!is.finite(data$hits_calibrated) |
          data$hits_calibrated < 0)
    )
  ) {
    stop(
      "hits_calibrated must be finite and non-negative or missing.",
      call. = FALSE
    )
  }

  data <- dplyr::ungroup(data)

  if (anyDuplicated(data[c("date", "keyword")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per date.",
      call. = FALSE
    )
  }

  n_keywords <- dplyr::n_distinct(data$keyword)

  data |>
    dplyr::group_by(date) |>
    dplyr::mutate(
      total_hits = if (
        dplyr::n() == .env$n_keywords &&
          all(!is.na(hits_calibrated))
      ) {
        sum(hits_calibrated)
      } else {
        NA_real_
      },
      share = dplyr::if_else(
        is.finite(total_hits) & total_hits > 0,
        hits_calibrated / total_hits,
        NA_real_
      )
    ) |>
    dplyr::ungroup()
}
