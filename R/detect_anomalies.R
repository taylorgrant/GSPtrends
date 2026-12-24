#' Detect Anomalies in Decomposed Search Interest
#'
#' Identifies unusually large positive and negative
#' deviations from estimated trend and seasonal components
#' using robust median absolute deviation scores.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   `observed`, `trend`, `seasonal`, and `remainder`,
#'   typically returned by [decompose_trends()].
#' @param threshold Positive numeric scalar specifying
#'   the absolute robust anomaly score required for
#'   classification. Defaults to 3.5.
#'
#' @details
#' Anomaly scores are calculated independently for
#' each keyword using the median and median absolute
#' deviation (MAD) of finite remainder observations.
#'
#' The robust anomaly score is calculated as:
#'
#' \deqn{z_t = (R_t - median(R)) / MAD(R)}
#'
#' where R represents the remainder component.
#'
#' MAD is calculated using [stats::mad()] with its
#' default consistency constant of 1.4826.
#'
#' Observations are classified as positive anomalies
#' when their score is greater than or equal to
#' `threshold`, and negative anomalies when their
#' score is less than or equal to `-threshold`.
#'
#' When the remainder MAD is zero, missing, or
#' non-finite, anomaly scores and classifications
#' are undefined and returned as NA.
#'
#' Non-finite remainder observations are excluded
#' from the estimation of the remainder median and MAD.
#' Their individual anomaly scores are also undefined.
#'
#' Expected interest is calculated as the sum of
#' estimated trend and seasonal components:
#'
#' \deqn{E_t = T_t + S_t}
#'
#' Relative deviation is calculated as:
#'
#' \deqn{D_t = Y_t / E_t - 1}
#'
#' where Y represents observed interest.
#'
#' Relative deviation requires finite observed and
#' expected interest and strictly positive expected
#' interest. Undefined deviations are returned as NA.
#'
#' Anomaly scores measure deviations relative to
#' remainder dispersion, whereas relative deviations
#' measure deviations relative to expected interest.
#' A large anomaly score does not necessarily imply
#' a large proportional deviation.
#'
#' The supplied remainder component is used directly
#' rather than recalculated from observed and expected
#' interest.
#'
#' Anomaly detection is retrospective. When components
#' are estimated using STL, anomaly scores may change
#' as additional observations become available.
#'
#' The classification threshold is descriptive and
#' does not represent a formal statistical significance
#' level or control a false discovery rate.
#'
#' Missing timestamps are permitted. No interpolation
#' or imputation is performed.
#'
#' @return A tibble containing the original input
#'   columns and the following additional columns:
#' \describe{
#'   \item{expected}{Sum of trend and seasonal components.}
#'   \item{remainder_median}{Median finite remainder
#'     for the keyword.}
#'   \item{remainder_mad}{Median absolute deviation
#'     of finite remainder observations.}
#'   \item{anomaly_score}{Robust standardized remainder.}
#'   \item{anomaly}{Logical anomaly classification,
#'     or NA when undefined.}
#'   \item{anomaly_direction}{Positive, negative,
#'     none, or NA.}
#'   \item{relative_deviation}{Relative deviation from
#'     expected interest.}
#' }
#'
#' Results are ordered by keyword and timestamp.
#' Existing anomaly output columns are overwritten
#' when the function is reapplied.
#'
#' @seealso [decompose_trends()], [summarise_anomalies()]
#'
#' @examples
#' t <- seq_len(156)
#'
#' data <- data.frame(
#'   date = seq(
#'     as.Date("2022-01-02"),
#'     by = "week",
#'     length.out = length(t)
#'   ),
#'   keyword = "BMW",
#'   trend = 50 + 0.1 * t,
#'   seasonal = 5 * sin(2 * pi * t / 52),
#'   remainder = cos(2 * pi * t / 4)
#' )
#'
#' data$remainder[100] <- 20
#'
#' data$observed <- with(
#'   data,
#'   trend + seasonal + remainder
#' )
#'
#' anomalies <- detect_anomalies(data)
#'
#' anomalies[which(anomalies$anomaly), ]
#'
#' @export
detect_anomalies <- function(
  data,
  threshold = 3.5
) {
  # VALIDATE INPUTS ----------------------------------------------------

  if (!is.data.frame(data)) {
    stop(
      "data must be a data frame.",
      call. = FALSE
    )
  }

  required_cols <- c(
    "date",
    "keyword",
    "observed",
    "trend",
    "seasonal",
    "remainder"
  )

  if (!all(required_cols %in% names(data))) {
    stop(
      "Missing required decomposition columns: ",
      paste(
        setdiff(required_cols, names(data)),
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  if (!inherits(data$date, c("Date", "POSIXct"))) {
    stop(
      "date must be Date or POSIXct.",
      call. = FALSE
    )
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

  component_cols <- c(
    "observed",
    "trend",
    "seasonal",
    "remainder"
  )

  numeric_components <- vapply(
    data[component_cols],
    is.numeric,
    logical(1)
  )

  if (!all(numeric_components)) {
    stop(
      "Decomposition components must be numeric: ",
      paste(
        component_cols[!numeric_components],
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  if (
    !is.numeric(threshold) ||
      length(threshold) != 1L ||
      !is.finite(threshold) ||
      threshold <= 0
  ) {
    stop(
      "Threshold must be a positive number.",
      call. = FALSE
    )
  }

  data <- data |>
    tibble::as_tibble() |>
    dplyr::ungroup()

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per timestamp.",
      call. = FALSE
    )
  }

  # HELPER FUNCTIONS ---------------------------------------------------

  safe_median <- function(x) {
    x <- x[is.finite(x)]

    if (length(x) == 0L) {
      NA_real_
    } else {
      stats::median(x)
    }
  }

  safe_mad <- function(x) {
    x <- x[is.finite(x)]

    if (length(x) == 0L) {
      NA_real_
    } else {
      stats::mad(x)
    }
  }

  safe_score <- function(x, center, dispersion) {
    score <- (x - center) / dispersion

    dplyr::if_else(
      is.finite(x) &
        is.finite(center) &
        is.finite(dispersion) &
        dispersion > 0 &
        is.finite(score),
      score,
      NA_real_
    )
  }

  safe_deviation <- function(observed, expected) {
    deviation <- observed / expected - 1

    dplyr::if_else(
      is.finite(observed) &
        is.finite(expected) &
        expected > 0 &
        is.finite(deviation),
      deviation,
      NA_real_
    )
  }

  # DETECT ANOMALIES ---------------------------------------------------

  data |>
    dplyr::arrange(keyword, date) |>
    dplyr::group_by(keyword) |>
    dplyr::mutate(
      expected = trend + seasonal,

      remainder_median = safe_median(remainder),

      remainder_mad = safe_mad(remainder),

      anomaly_score = safe_score(
        remainder,
        remainder_median,
        remainder_mad
      ),

      anomaly = abs(anomaly_score) >= .env$threshold,

      anomaly_direction = dplyr::case_when(
        anomaly_score >= .env$threshold ~ "positive",
        anomaly_score <= -.env$threshold ~ "negative",
        is.na(anomaly_score) ~ NA_character_,
        TRUE ~ "none"
      ),

      relative_deviation = safe_deviation(
        observed,
        expected
      )
    ) |>
    dplyr::ungroup()
}
