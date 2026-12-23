#' Decompose Search Interest Using STL
#'
#' Decomposes search interest into trend, seasonal, and
#' remainder components using seasonal-trend decomposition
#' based on LOESS (STL).
#'
#' @param data A data frame containing `date`, `keyword`,
#'   and the numeric column specified by `value`.
#' @param value Name of the numeric column to decompose.
#' @param seasonal_period Integer greater than one specifying
#'   the number of observations per seasonal cycle.
#'   If NULL, the seasonal period is determined from the
#'   inferred sampling frequency.
#' @param s.window Seasonal smoothing window. Either
#'   `"periodic"` for a fixed seasonal pattern or an odd
#'   integer of at least seven for time-varying seasonality.
#' @param t.window Trend smoothing window. Either NULL
#'   to use the default selected by [stats::stl()] or an
#'   odd integer of at least three.
#' @param robust Logical. If TRUE, uses robust STL fitting
#'   to reduce the influence of unusual observations on
#'   the estimated trend and seasonal components.
#' @param exclude_last Logical. If TRUE, excludes the final
#'   timestamp across the entire dataset.
#'
#' @details
#' Decomposition is performed independently for each keyword
#' over a common, regularly spaced observation grid.
#'
#' All keyword series must contain finite observations at
#' every expected timestamp. Missing observations are not
#' interpolated or imputed.
#'
#' Each series must contain more than two complete seasonal
#' cycles after endpoint exclusion. This is a minimum
#' computational requirement rather than a guarantee of
#' reliable seasonal estimation.
#'
#' Default seasonal periods are determined by
#' [infer_frequency()]:
#' \describe{
#'   \item{Monthly}{12 observations, representing an annual cycle.}
#'   \item{Weekly}{52 observations, approximating an annual cycle.}
#'   \item{Daily}{7 observations, representing a weekly cycle.}
#'   \item{Intraday}{The number of observations in a 24-hour
#'     cycle, when supported by the sampling interval.}
#' }
#'
#' A custom seasonal period may be supplied when the default
#' is inappropriate or insufficient history is available.
#' The seasonal period should represent a substantively
#' meaningful recurring cycle.
#'
#' STL uses an additive decomposition:
#'
#' \deqn{Y_t = T_t + S_t + R_t}
#'
#' where the observed series is represented by its trend,
#' seasonal, and remainder components.
#'
#' Seasonally adjusted interest is calculated by subtracting
#' the seasonal component from observed interest.
#'
#' With `s.window = "periodic"`, the seasonal pattern is
#' assumed to be constant across seasonal cycles. A numeric
#' seasonal window permits the pattern to evolve over time.
#'
#' Robust fitting reduces the influence of unusual observations
#' on the estimated components but does not remove those
#' observations from the original series.
#'
#' STL is retrospective. Trend and seasonal estimates may
#' incorporate subsequent observations, and estimates near
#' the series boundaries may change as additional data become
#' available.
#'
#' Weekly annual seasonality is approximated using a fixed
#' 52-observation cycle. Intraday seasonality follows the
#' UTC sampling grid rather than local civil time.
#'
#' Negative values are permitted. Decomposition is additive
#' and does not impose non-negativity constraints on the
#' estimated components.
#'
#' @return A tibble containing one row per keyword and
#'   retained timestamp, with the following columns:
#' \describe{
#'   \item{date}{Observation timestamp.}
#'   \item{keyword}{Search keyword.}
#'   \item{observed}{Original interest value.}
#'   \item{trend}{Estimated trend component.}
#'   \item{seasonal}{Estimated seasonal component.}
#'   \item{remainder}{Unexplained remainder component.}
#'   \item{seasonally_adjusted}{Observed interest minus
#'     the seasonal component.}
#'   \item{frequency}{Inferred input sampling frequency.}
#'   \item{seasonal_period}{Number of observations per
#'     seasonal cycle.}
#' }
#'
#' @seealso [infer_frequency()], [decomposition_summary()],
#'   [seasonal_profile()], [momentum_summary()]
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
#' decompose_trends(data, exclude_last = FALSE)
#'
#' @export
decompose_trends <- function(
  data,
  value = "hits_calibrated",
  seasonal_period = NULL,
  s.window = "periodic",
  t.window = NULL,
  robust = TRUE,
  exclude_last = TRUE
) {
  # VALIDATE INPUTS ----------------------------------------------------

  if (
    !is.character(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !nzchar(value)
  ) {
    stop(
      "value must be a non-empty column name.",
      call. = FALSE
    )
  }

  if (!is.data.frame(data)) {
    stop(
      "data must be a data frame.",
      call. = FALSE
    )
  }

  required_cols <- c("date", "keyword", value)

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
      "No observations available to decompose.",
      call. = FALSE
    )
  }

  if (!is.numeric(data[[value]])) {
    stop(
      "The value column must be numeric.",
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

  if (
    !is.logical(robust) ||
      length(robust) != 1L ||
      is.na(robust)
  ) {
    stop(
      "robust must be TRUE or FALSE.",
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

  data <- dplyr::ungroup(data)

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per timestamp.",
      call. = FALSE
    )
  }

  # VALIDATE STL SMOOTHING PARAMETERS ----------------------------------

  valid_odd_window <- function(x, minimum) {
    is.numeric(x) &&
      length(x) == 1L &&
      is.finite(x) &&
      x >= minimum &&
      x <= .Machine$integer.max &&
      x == floor(x) &&
      x %% 2 == 1
  }

  if (is.character(s.window)) {
    if (!identical(s.window, "periodic")) {
      stop(
        "s.window must be 'periodic' or an odd integer of at least 7.",
        call. = FALSE
      )
    }
  } else {
    if (!valid_odd_window(s.window, minimum = 7L)) {
      stop(
        "s.window must be 'periodic' or an odd integer of at least 7.",
        call. = FALSE
      )
    }

    s.window <- as.integer(s.window)
  }

  if (!is.null(t.window)) {
    if (!valid_odd_window(t.window, minimum = 3L)) {
      stop(
        "t.window must be NULL or an odd integer of at least 3.",
        call. = FALSE
      )
    }

    t.window <- as.integer(t.window)
  }

  # IDENTIFY TEMPORAL RESOLUTION ---------------------------------------

  frequency_info <- infer_frequency(data)

  if (!frequency_info$aligned) {
    stop(
      "Timestamps do not align to a regular observation grid.",
      call. = FALSE
    )
  }

  if (is.null(seasonal_period)) {
    seasonal_period <- frequency_info$seasonal_period

    if (
      length(seasonal_period) != 1L ||
        !is.finite(seasonal_period)
    ) {
      stop(
        paste(
          "No default seasonal period is available",
          "for the inferred sampling frequency.",
          "Specify seasonal_period explicitly."
        ),
        call. = FALSE
      )
    }
  }

  if (
    !is.numeric(seasonal_period) ||
      length(seasonal_period) != 1L ||
      !is.finite(seasonal_period) ||
      seasonal_period < 2 ||
      seasonal_period != floor(seasonal_period) ||
      seasonal_period > .Machine$integer.max
  ) {
    stop(
      "seasonal_period must be an integer greater than one.",
      call. = FALSE
    )
  }

  seasonal_period <- as.integer(seasonal_period)

  # PREPARE DATA -------------------------------------------------------

  data <- data |>
    dplyr::arrange(keyword, date)

  # Preserve the original keyword universe
  all_keywords <- unique(data$keyword)

  # Preserve the original sampling grid
  all_dates <- expected_timestamps(
    data,
    info = frequency_info
  )

  if (exclude_last) {
    last_date <- max(all_dates)

    all_dates <- all_dates[
      all_dates < last_date
    ]

    data <- data |>
      dplyr::filter(date < .env$last_date)
  }

  if (length(all_dates) == 0L || nrow(data) == 0L) {
    stop(
      "No observations remain after excluding the last timestamp.",
      call. = FALSE
    )
  }

  # COMPLETE TIMESTAMP GRID --------------------------------------------

  data <- tidyr::expand_grid(
    keyword = all_keywords,
    date = all_dates
  ) |>
    dplyr::left_join(
      data |>
        dplyr::transmute(
          keyword,
          date,
          observed = .data[[value]]
        ),
      by = c("keyword", "date"),
      relationship = "one-to-one"
    ) |>
    dplyr::arrange(keyword, date)

  # VALIDATE INDIVIDUAL SERIES -----------------------------------------

  validation <- data |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      n_observations = dplyr::n(),

      n_missing = sum(!is.finite(observed)),

      seasonal_cycles = n_observations / .env$seasonal_period,

      sufficient_history = n_observations > 2 * .env$seasonal_period,

      .groups = "drop"
    )

  invalid <- validation |>
    dplyr::filter(
      n_missing > 0L | !sufficient_history
    )

  if (nrow(invalid) > 0L) {
    details <- paste0(
      invalid$keyword,
      ": ",
      invalid$n_observations,
      " observations, ",
      invalid$n_missing,
      " missing or non-finite, ",
      round(invalid$seasonal_cycles, 2),
      " seasonal cycles"
    )

    stop(
      paste0(
        "STL requires complete observations and more than ",
        2 * seasonal_period,
        " observations for seasonal_period = ",
        seasonal_period,
        ".\n",
        paste(details, collapse = "\n")
      ),
      call. = FALSE
    )
  }

  # DECOMPOSE INDIVIDUAL SERIES ----------------------------------------

  result <- data |>
    dplyr::group_by(keyword) |>
    dplyr::group_modify(function(.x, .y) {
      .x <- dplyr::arrange(.x, date)

      series <- stats::ts(
        .x$observed,
        frequency = seasonal_period
      )

      fit <- tryCatch(
        stats::stl(
          series,
          s.window = s.window,
          t.window = t.window,
          robust = robust
        ),
        error = function(e) {
          stop(
            "STL decomposition failed for ",
            as.character(.y$keyword),
            ": ",
            conditionMessage(e),
            call. = FALSE
          )
        }
      )

      components <- fit$time.series

      if (any(!is.finite(components))) {
        stop(
          "STL returned non-finite components for ",
          as.character(.y$keyword),
          ".",
          call. = FALSE
        )
      }

      tibble::tibble(
        date = .x$date,

        observed = .x$observed,

        trend = as.numeric(
          components[, "trend"]
        ),

        seasonal = as.numeric(
          components[, "seasonal"]
        ),

        remainder = as.numeric(
          components[, "remainder"]
        ),

        seasonally_adjusted = observed - seasonal
      )
    }) |>
    dplyr::ungroup()

  # FINAL OUTPUT -------------------------------------------------------

  result |>
    dplyr::mutate(
      frequency = .env$frequency_info$frequency,
      seasonal_period = .env$seasonal_period
    ) |>
    dplyr::select(
      date,
      keyword,
      observed,
      trend,
      seasonal,
      remainder,
      seasonally_adjusted,
      frequency,
      seasonal_period
    ) |>
    dplyr::arrange(keyword, date)
}
