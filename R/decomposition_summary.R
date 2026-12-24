#' Summarize Time Series Decomposition
#'
#' Summarizes the strength of trend and seasonal components,
#' full-period trend growth, and trend momentum over
#' specified observation horizons.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   `trend`, `seasonal`, and `remainder`, typically returned
#'   by [decompose_trends()].
#' @param horizons Numeric vector of positive integers
#'   specifying momentum horizons in observation intervals.
#'   If NULL, frequency-specific default horizons are used.
#'
#' @details
#' Summaries are calculated independently for each keyword.
#' All keywords must have complete, finite decomposition
#' components over a common, regular observation grid.
#'
#' Trend strength is calculated as:
#'
#' \deqn{F_T = \max(0, 1 - Var(R) / Var(T + R))}
#'
#' Seasonal strength is calculated as:
#'
#' \deqn{F_S = \max(0, 1 - Var(R) / Var(S + R))}
#'
#' where T, S, and R represent the trend, seasonal,
#' and remainder components, respectively.
#'
#' Both strength measures range from zero to one when
#' defined. Higher values indicate stronger components
#' relative to the remainder.
#'
#' Strength measures are undefined when the corresponding
#' denominator variance is zero or non-finite. In these
#' cases, NA is returned.
#'
#' Component strength measures are descriptive diagnostics,
#' not statistical significance tests or proportions of
#' total observed variance explained. Trend and seasonal
#' strength do not necessarily sum to one.
#'
#' Full-period trend change is calculated as:
#'
#' \deqn{T_n / T_1 - 1}
#'
#' Trend momentum for horizon h is calculated as:
#'
#' \deqn{M_h = T_n / T_{n-h} - 1}
#'
#' Horizons represent elapsed observation intervals rather
#' than the number of observations included in a window.
#' For example, a horizon of 13 in weekly data compares
#' the latest trend estimate with the estimate 13 weeks
#' earlier.
#'
#' Unlike the adjacent-window growth metrics returned by
#' [query_summary()], trend momentum compares individual
#' trend estimates rather than averages over observation
#' windows.
#'
#' Growth metrics require a finite, positive reference
#' trend value. Momentum is unavailable when the series
#' does not contain sufficient history for the requested
#' horizon.
#'
#' Default horizons depend on the inferred sampling
#' frequency:
#' \describe{
#'   \item{Monthly}{1, 3, 6, and 12 months.}
#'   \item{Weekly}{4, 13, 26, and 52 weeks.}
#'   \item{Daily}{7, 14, 28, and 90 days.}
#'   \item{Hourly}{6, 12, 24, and 48 hours, when supported
#'     by the sampling interval.}
#'   \item{Minute}{5, 15, 30, and 60 minutes, when supported
#'     by the sampling interval.}
#'   \item{Subminute}{1, 5, 15, and 30 minutes, when supported
#'     by the sampling interval.}
#' }
#'
#' Intraday horizons are converted into observation
#' intervals. Durations that cannot be represented by
#' an integer number of observation intervals are omitted.
#'
#' Trend change and momentum are expressed as relative
#' changes. Multiply by 100 to express them as percentages.
#' These changes are not annualized.
#'
#' When decomposition components are estimated using STL,
#' the resulting strength and momentum measures are
#' retrospective and may change as additional observations
#' become available.
#'
#' @return A tibble containing one row per keyword:
#' \describe{
#'   \item{keyword}{Search keyword.}
#'   \item{trend_strength}{Variance-based trend strength.}
#'   \item{seasonal_strength}{Variance-based seasonal strength.}
#'   \item{trend_change}{Relative change between the first
#'     and final trend estimates.}
#'   \item{momentum_h}{Relative trend change over horizon h,
#'     with one column per requested horizon.}
#' }
#'
#' @seealso [decompose_trends()], [query_summary()],
#'   [infer_frequency()]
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
#'   hits_calibrated = 50 + 0.1 * t +
#'     5 * sin(2 * pi * t / 52)
#' )
#'
#' decomposition <- decompose_trends(
#'   data,
#'   exclude_last = FALSE
#' )
#'
#' decomposition_summary(decomposition)
#'
#' @export
decomposition_summary <- function(
  data,
  horizons = NULL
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
    "trend",
    "seasonal",
    "remainder"
  )

  if (!all(required_cols %in% names(data))) {
    stop(
      "Missing required columns: ",
      paste(
        setdiff(required_cols, names(data)),
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  if (nrow(data) == 0L) {
    stop(
      "No decomposition observations available.",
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

  data <- dplyr::ungroup(data)

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per timestamp.",
      call. = FALSE
    )
  }

  # IDENTIFY TEMPORAL RESOLUTION ---------------------------------------

  frequency_info <- infer_frequency(data)

  if (!frequency_info$regular) {
    stop(
      "Decomposition summaries require regular timestamps.",
      call. = FALSE
    )
  }

  if (is.null(horizons)) {
    horizons <- default_windows(frequency_info)
  }

  if (
    !is.numeric(horizons) ||
      length(horizons) == 0L ||
      any(!is.finite(horizons)) ||
      any(horizons < 1) ||
      any(horizons > .Machine$integer.max) ||
      any(horizons != floor(horizons))
  ) {
    stop(
      "horizons must contain positive integers.",
      call. = FALSE
    )
  }

  horizons <- sort(unique(as.integer(horizons)))

  # HELPER FUNCTIONS ---------------------------------------------------

  safe_growth <- function(current, previous) {
    if (
      !is.finite(current) ||
        !is.finite(previous) ||
        previous <= 0
    ) {
      return(NA_real_)
    }

    growth <- current / previous - 1

    if (!is.finite(growth)) {
      return(NA_real_)
    }

    growth
  }

  component_strength <- function(remainder, component) {
    if (
      length(remainder) < 2L ||
        any(!is.finite(remainder)) ||
        any(!is.finite(component))
    ) {
      return(NA_real_)
    }

    denominator <- stats::var(component + remainder)

    if (
      !is.finite(denominator) ||
        denominator <= 0
    ) {
      return(NA_real_)
    }

    numerator <- stats::var(remainder)

    if (!is.finite(numerator)) {
      return(NA_real_)
    }

    max(
      0,
      1 - numerator / denominator
    )
  }

  trend_momentum <- function(x, horizon) {
    n <- length(x)

    if (n <= horizon) {
      return(NA_real_)
    }

    safe_growth(
      current = x[n],
      previous = x[n - horizon]
    )
  }

  # SUMMARISE DECOMPOSITION --------------------------------------------

  result <- data |>
    dplyr::arrange(keyword, date) |>
    dplyr::group_by(keyword) |>
    dplyr::group_modify(function(.x, .y) {
      if (
        nrow(.x) != frequency_info$n_observations ||
          any(!is.finite(.x$trend)) ||
          any(!is.finite(.x$seasonal)) ||
          any(!is.finite(.x$remainder))
      ) {
        stop(
          "Incomplete decomposition for keyword: ",
          as.character(.y$keyword),
          call. = FALSE
        )
      }

      summary <- tibble::tibble(
        trend_strength = component_strength(
          .x$remainder,
          .x$trend
        ),

        seasonal_strength = component_strength(
          .x$remainder,
          .x$seasonal
        ),

        trend_change = safe_growth(
          dplyr::last(.x$trend),
          dplyr::first(.x$trend)
        )
      )

      for (h in horizons) {
        summary[[paste0("momentum_", h)]] <-
          trend_momentum(.x$trend, h)
      }

      summary
    }) |>
    dplyr::ungroup()

  result
}
