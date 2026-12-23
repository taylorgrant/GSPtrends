#' Summarize Observed, Adjusted, and Trend Momentum
#'
#' Compares search interest momentum across observed,
#' seasonally adjusted, and underlying trend series
#' over multiple observation windows.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   `observed`, `seasonally_adjusted`, and `trend`,
#'   typically returned by [decompose_trends()].
#' @param windows Numeric vector of positive integers
#'   specifying comparison window lengths in observations.
#'   If NULL, frequency-specific default windows are used.
#' @param annual_period Positive integer specifying the
#'   number of observation intervals used for annual
#'   comparisons. If NULL, a frequency-specific annual
#'   period is used.
#' @param exclude_last Logical. If TRUE, excludes the
#'   final timestamp across the entire dataset.
#'   Defaults to FALSE because decomposition typically
#'   already excludes the final observation.
#'
#' @details
#' Momentum calculations are delegated to [query_summary()]
#' independently for observed, seasonally adjusted, and
#' trend interest.
#'
#' For a window of length w, momentum compares the mean
#' of the most recent w observations with the mean of
#' the immediately preceding w observations:
#'
#' \deqn{M_w = \bar{Y}_{recent} / \bar{Y}_{previous} - 1}
#'
#' Annual growth compares the recent window mean with
#' the corresponding window shifted backward by
#' `annual_period` observation intervals:
#'
#' \deqn{G_w = \bar{Y}_{recent} / \bar{Y}_{yearago} - 1}
#'
#' These measures represent relative changes rather than
#' absolute differences or annualized growth rates.
#'
#' Unlike [decomposition_summary()], which compares
#' individual trend estimates at specified lags,
#' momentum is calculated using observation-window means.
#'
#' Observed momentum reflects actual search interest
#' movement. Adjusted momentum removes the estimated
#' recurring seasonal component. Trend momentum reflects
#' movement in the smoothed underlying trajectory.
#'
#' Differences between these growth rates do not provide
#' an exact additive attribution of growth to seasonal
#' and remainder components.
#'
#' Comparison windows require complete, finite observations
#' and a positive reference window mean. Insufficient
#' history or invalid comparison denominators produce
#' missing growth estimates.
#'
#' Negative observations are permitted, including
#' negative seasonally adjusted or trend values.
#' Relative growth measures should be interpreted
#' cautiously for centered or standardized series.
#'
#' Competitive share is calculated from observed interest
#' only, using the full supplied keyword universe.
#' Each timestamp requires finite, non-negative observed
#' interest for every keyword and positive total interest.
#' Recent share is the arithmetic mean of valid shares
#' over the recent window, requiring complete coverage.
#'
#' Default comparison windows depend on input frequency:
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
#' Intraday durations are converted into observation
#' counts. Durations that cannot be represented by an
#' integer number of observations are omitted.
#'
#' Default annual comparison periods are 12 observations
#' for monthly data, 52 for weekly data, and 365 for daily
#' data. Intraday annual periods approximate 365 days.
#'
#' Annual comparisons use fixed observation offsets
#' rather than exact calendar-year matching. Recent
#' and annual comparison windows may overlap when the
#' window length exceeds the annual period.
#'
#' When the input is derived from STL decomposition,
#' adjusted and trend momentum are retrospective and
#' may change as subsequent observations become available.
#'
#' @return A tibble containing one row per keyword,
#'   with `keyword`, `start_date`, and `end_date`,
#'   followed by seven metrics for each requested window w:
#' \describe{
#'   \item{observed_momentum_w}{Observed adjacent-window
#'     relative growth.}
#'   \item{adjusted_momentum_w}{Seasonally adjusted
#'     adjacent-window relative growth.}
#'   \item{trend_momentum_w}{Underlying trend
#'     adjacent-window relative growth.}
#'   \item{observed_yoy_w}{Observed annual relative growth.}
#'   \item{adjusted_yoy_w}{Seasonally adjusted annual
#'     relative growth.}
#'   \item{trend_yoy_w}{Underlying trend annual
#'     relative growth.}
#'   \item{recent_share_w}{Mean observed competitive share
#'     over the recent window.}
#' }
#'
#' Windows are sorted in ascending order and duplicate
#' window lengths are removed.
#'
#' @seealso [decompose_trends()], [decomposition_summary()],
#'   [query_summary()], [infer_frequency()]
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
#' decomposition <- decompose_trends(data)
#'
#' momentum_summary(decomposition)
#'
#' @export
momentum_summary <- function(
  data,
  windows = NULL,
  annual_period = NULL,
  exclude_last = FALSE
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
    "seasonally_adjusted",
    "trend"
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
    "observed",
    "seasonally_adjusted",
    "trend"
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
    !is.logical(exclude_last) ||
      length(exclude_last) != 1L ||
      is.na(exclude_last)
  ) {
    stop(
      "exclude_last must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  # Retain only the columns needed for momentum analysis
  data <- data |>
    dplyr::ungroup() |>
    dplyr::select(
      dplyr::all_of(required_cols)
    )

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per timestamp.",
      call. = FALSE
    )
  }

  # IDENTIFY TEMPORAL RESOLUTION ---------------------------------------

  frequency_info <- infer_frequency(data)

  if (!frequency_info$aligned) {
    stop(
      "Timestamps do not align to a regular observation grid.",
      call. = FALSE
    )
  }

  if (is.null(windows)) {
    windows <- default_windows(frequency_info)
  }

  if (is.null(annual_period)) {
    annual_period <- default_annual_period(frequency_info)
  }

  if (
    !is.numeric(windows) ||
      length(windows) == 0L ||
      any(!is.finite(windows)) ||
      any(windows < 1) ||
      any(windows > .Machine$integer.max) ||
      any(windows != floor(windows))
  ) {
    stop(
      "windows must contain positive integers.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(annual_period) ||
      length(annual_period) != 1L ||
      !is.finite(annual_period) ||
      annual_period < 1 ||
      annual_period > .Machine$integer.max ||
      annual_period != floor(annual_period)
  ) {
    stop(
      "annual_period must be a positive integer.",
      call. = FALSE
    )
  }

  windows <- sort(unique(as.integer(windows)))

  annual_period <- as.integer(annual_period)

  # COMPONENT SUMMARY HELPER -------------------------------------------

  summarize_component <- function(
    component,
    prefix,
    include_observed = FALSE
  ) {
    result <- query_summary(
      data,
      value = component,
      windows = windows,
      annual_period = annual_period,
      exclude_last = exclude_last
    )

    if (include_observed) {
      result <- result |>
        dplyr::select(
          keyword,
          start_date,
          end_date,
          dplyr::starts_with("period_change_"),
          dplyr::starts_with("yoy_change_"),
          dplyr::starts_with("recent_share_")
        )
    } else {
      result <- result |>
        dplyr::select(
          keyword,
          dplyr::starts_with("period_change_"),
          dplyr::starts_with("yoy_change_")
        )
    }

    result |>
      dplyr::rename_with(
        ~ sub(
          "^period_change_",
          paste0(prefix, "_momentum_"),
          .x
        ),
        dplyr::starts_with("period_change_")
      ) |>
      dplyr::rename_with(
        ~ sub(
          "^yoy_change_",
          paste0(prefix, "_yoy_"),
          .x
        ),
        dplyr::starts_with("yoy_change_")
      )
  }

  # OBSERVED MOMENTUM --------------------------------------------------

  observed_summary <- summarize_component(
    component = "observed",
    prefix = "observed",
    include_observed = TRUE
  )

  # SEASONALLY ADJUSTED MOMENTUM ---------------------------------------

  adjusted_summary <- summarize_component(
    component = "seasonally_adjusted",
    prefix = "adjusted"
  )

  # UNDERLYING TREND MOMENTUM ------------------------------------------

  trend_summary <- summarize_component(
    component = "trend",
    prefix = "trend"
  )

  # COMBINE SUMMARIES --------------------------------------------------

  result <- observed_summary |>
    dplyr::left_join(
      adjusted_summary,
      by = "keyword",
      relationship = "one-to-one"
    ) |>
    dplyr::left_join(
      trend_summary,
      by = "keyword",
      relationship = "one-to-one"
    )

  # ORGANISE OUTPUT BY WINDOW ------------------------------------------

  metric_prefixes <- c(
    "observed_momentum_",
    "adjusted_momentum_",
    "trend_momentum_",
    "observed_yoy_",
    "adjusted_yoy_",
    "trend_yoy_",
    "recent_share_"
  )

  metric_cols <- unlist(
    lapply(
      windows,
      function(w) paste0(metric_prefixes, w)
    ),
    use.names = FALSE
  )

  result |>
    dplyr::select(
      keyword,
      start_date,
      end_date,
      dplyr::all_of(metric_cols)
    )
}
