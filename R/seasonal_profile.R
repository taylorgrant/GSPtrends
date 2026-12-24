#' Estimate Calendar-Based Seasonal Profiles
#'
#' Estimates recurring calendar patterns in search interest
#' using detrended observations or previously estimated
#' STL seasonal components.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   `observed`, `trend`, and `seasonal`, typically returned
#'   by [decompose_trends()].
#' @param frequency Seasonal profile resolution. One of
#'   `"monthly"`, `"weekly"`, `"daily"`, `"day_of_week"`,
#'   `"hour_of_day"`, `"hour_of_week"`, or `"time_of_day"`.
#'   If NULL, the profile resolution is selected from
#'   the inferred input sampling frequency.
#' @param method Seasonal estimation method. Either
#'   `"median"` to calculate median detrended interest
#'   or `"stl"` to calculate mean estimated seasonal
#'   components within calendar periods.
#' @param tz Character string specifying a valid timezone
#'   for intraday calendar assignments. Defaults to UTC.
#'   Non-intraday observations are evaluated in UTC.
#'
#' @details
#' Seasonal profiles are calculated independently for
#' each keyword and calendar period.
#'
#' With `method = "median"`, seasonal effects are
#' estimated as the median of observed interest minus
#' the estimated trend within each calendar period.
#'
#' With `method = "stl"`, seasonal effects are estimated
#' as the mean of the supplied seasonal component
#' within each calendar period.
#'
#' The median method includes remainder variation and
#' may reveal recurring calendar patterns beyond those
#' represented by the original STL seasonal component.
#' Such patterns remain conditional on the estimated
#' trend.
#'
#' The STL method summarizes an existing seasonal
#' component rather than estimating a new seasonal cycle.
#' Changing the profile resolution does not change the
#' seasonal period used in the original decomposition.
#'
#' Relative seasonal effects are calculated as:
#'
#' \deqn{r_p = S_p / \bar{T}}
#'
#' where S_p is the estimated seasonal effect for
#' calendar period p and the denominator is the mean
#' finite trend value across the keyword's supplied history.
#'
#' Seasonal indices are calculated as:
#'
#' \deqn{I_p = 100(1 + r_p)}
#'
#' An index of 110 indicates a seasonal effect equal
#' to 10 percent of mean underlying trend. An index
#' of 90 indicates a seasonal effect equal to minus
#' 10 percent of mean underlying trend.
#'
#' Relative effects and seasonal indices are undefined
#' when mean trend is missing, non-finite, or non-positive.
#' In these cases, NA is returned.
#'
#' Profiles are not explicitly centered around zero
#' or indexed to an average of 100. Seasonal indices
#' are not constrained to be non-negative.
#'
#' Supported calendar period definitions are:
#' \describe{
#'   \item{Monthly}{Calendar month, numbered 1 to 12.}
#'   \item{Weekly}{ISO week of year, numbered 1 to 53.}
#'   \item{Daily}{Calendar day of year mapped to the
#'     leap-year calendar of 2000, numbered 1 to 366.
#'     February 29 is retained as a distinct period.}
#'   \item{Day of week}{Monday through Sunday, numbered
#'     1 to 7.}
#'   \item{Hour of day}{Hour of the day, numbered 0 to 23.}
#'   \item{Hour of week}{Hours since Monday at midnight,
#'     numbered 0 to 167.}
#'   \item{Time of day}{Zero-based bins of elapsed local
#'     clock time since midnight, using the inferred
#'     sampling interval.}
#' }
#'
#' Default profile resolutions are monthly for monthly
#' observations, weekly for weekly observations,
#' day of week for daily observations, hour of day
#' for hourly observations, and time of day for
#' minute and subminute observations.
#'
#' Profiles cannot be estimated at resolutions finer
#' than the supported input sampling frequency.
#'
#' Intraday observations are assigned to calendar
#' periods using the supplied timezone. Daylight saving
#' time transitions may produce unequal observation
#' counts across local clock-time periods. Repeated
#' local clock times are assigned to the same period.
#'
#' For non-intraday observations, calendar assignments
#' are evaluated in UTC regardless of the supplied
#' timezone.
#'
#' Observations are assigned to periods according to
#' their timestamps. Observations spanning calendar
#' boundaries are not prorated.
#'
#' Missing or non-finite component values are excluded
#' from the relevant aggregations. No interpolation
#' or imputation is performed.
#'
#' Only calendar periods represented in the supplied
#' observations are returned. A represented period
#' with no finite seasonal values has an observation
#' count of zero and a missing seasonal effect.
#'
#' Observation counts represent the number of finite
#' contributing observations, not the number of
#' independent seasonal cycles.
#'
#' No minimum number of recurring cycles is imposed.
#' Profiles estimated from limited history should
#' therefore be interpreted cautiously.
#'
#' Seasonal effects are descriptive estimates rather
#' than statistical significance tests or causal effects.
#'
#' @return A tibble containing one row per keyword and
#'   represented calendar period:
#' \describe{
#'   \item{keyword}{Search keyword.}
#'   \item{period}{Numeric calendar period identifier.}
#'   \item{n}{Number of finite seasonal observations
#'     contributing to the estimate.}
#'   \item{seasonal_effect}{Estimated seasonal effect
#'     in the original interest units.}
#'   \item{mean_trend}{Mean finite trend across the
#'     keyword's supplied history.}
#'   \item{relative_effect}{Seasonal effect divided by
#'     mean trend.}
#'   \item{seasonal_index}{Relative seasonal effect
#'     expressed as an index around 100.}
#'   \item{frequency}{Seasonal profile resolution.}
#'   \item{method}{Seasonal estimation method.}
#'   \item{period_label}{Formatted calendar period label.}
#'   \item{input_frequency}{Inferred input sampling
#'     frequency.}
#'   \item{interval_seconds}{Inferred sampling interval
#'     in seconds, or NA for monthly observations.}
#'   \item{timezone}{Timezone used for calendar
#'     period assignments.}
#' }
#'
#' @seealso [decompose_trends()], [decomposition_summary()],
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
#' decomposition <- decompose_trends(data)
#'
#' seasonal_profile(decomposition)
#'
#' seasonal_profile(
#'   decomposition,
#'   frequency = "monthly",
#'   method = "median"
#' )
#'
#' @export
seasonal_profile <- function(
  data,
  frequency = NULL,
  method = c("median", "stl"),
  tz = "UTC"
) {
  method <- match.arg(method)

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
    "seasonal"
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
    "trend",
    "seasonal"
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
    !is.character(tz) ||
      length(tz) != 1L ||
      is.na(tz) ||
      !tz %in% c("UTC", OlsonNames())
  ) {
    stop(
      "Invalid timezone.",
      call. = FALSE
    )
  }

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

  input_frequency <- frequency_info$frequency

  supported_frequencies <- c(
    "monthly",
    "weekly",
    "daily",
    "hourly",
    "minute",
    "subminute"
  )

  if (!input_frequency %in% supported_frequencies) {
    stop(
      "Unsupported input frequency.",
      call. = FALSE
    )
  }

  if (is.null(frequency)) {
    frequency <- switch(
      input_frequency,
      monthly = "monthly",
      weekly = "weekly",
      daily = "day_of_week",
      hourly = "hour_of_day",
      minute = "time_of_day",
      subminute = "time_of_day"
    )
  }

  frequency <- match.arg(
    frequency,
    c(
      "monthly",
      "weekly",
      "daily",
      "hour_of_day",
      "day_of_week",
      "hour_of_week",
      "time_of_day"
    )
  )

  # VALIDATE PROFILE RESOLUTION ---------------------------------------

  intraday <- input_frequency %in%
    c("hourly", "minute", "subminute")

  interval <- frequency_info$interval_seconds

  if (
    frequency %in%
      c("hour_of_day", "hour_of_week", "time_of_day") &&
      !intraday
  ) {
    stop(
      "Intraday profiles require intraday observations.",
      call. = FALSE
    )
  }

  if (
    frequency %in%
      c("daily", "day_of_week") &&
      input_frequency %in% c("weekly", "monthly")
  ) {
    stop(
      "Daily profiles require daily or finer observations.",
      call. = FALSE
    )
  }

  if (
    frequency == "weekly" &&
      input_frequency == "monthly"
  ) {
    stop(
      "Weekly profiles cannot be estimated from monthly data.",
      call. = FALSE
    )
  }

  if (frequency %in% c("hour_of_day", "hour_of_week") && interval > 3600) {
    stop(
      "Hourly profiles require observations at least hourly.",
      call. = FALSE
    )
  }

  profile_tz <- if (intraday) tz else "UTC"

  # HELPER FUNCTIONS ---------------------------------------------------

  safe_mean <- function(x) {
    x <- x[is.finite(x)]

    if (length(x) == 0L) {
      NA_real_
    } else {
      mean(x)
    }
  }

  safe_median <- function(x) {
    x <- x[is.finite(x)]

    if (length(x) == 0L) {
      NA_real_
    } else {
      stats::median(x)
    }
  }

  safe_relative_effect <- function(effect, reference) {
    ratio <- effect / reference

    dplyr::if_else(
      is.finite(effect) &
        is.finite(reference) &
        reference > 0 &
        is.finite(ratio),
      ratio,
      NA_real_
    )
  }

  # PREPARE DATA -------------------------------------------------------

  data <- data |>
    dplyr::arrange(keyword, date) |>
    dplyr::mutate(
      local_date = lubridate::with_tz(
        as.POSIXct(date, tz = "UTC"),
        tzone = .env$profile_tz
      ),

      seasonal_value = if (.env$method == "median") {
        observed - trend
      } else {
        seasonal
      }
    )

  # ASSIGN SEASONAL PERIOD ---------------------------------------------

  data <- data |>
    dplyr::mutate(
      period = switch(
        .env$frequency,

        monthly = lubridate::month(local_date),

        weekly = lubridate::isoweek(local_date),

        daily = lubridate::yday(
          lubridate::make_date(
            year = 2000,
            month = lubridate::month(local_date),
            day = lubridate::day(local_date)
          )
        ),

        day_of_week = lubridate::wday(
          local_date,
          week_start = 1
        ),

        hour_of_day = lubridate::hour(local_date),

        hour_of_week = (lubridate::wday(
          local_date,
          week_start = 1
        ) -
          1L) *
          24L +
          lubridate::hour(local_date),

        time_of_day = floor(
          (lubridate::hour(local_date) *
            3600 +
            lubridate::minute(local_date) * 60 +
            lubridate::second(local_date)) /
            .env$interval
        )
      )
    )

  # MEAN UNDERLYING TREND ----------------------------------------------

  trend_reference <- data |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      mean_trend = safe_mean(trend),
      .groups = "drop"
    )

  # ESTIMATE SEASONAL PROFILE ------------------------------------------

  result <- data |>
    dplyr::group_by(keyword, period) |>
    dplyr::summarise(
      n = sum(is.finite(seasonal_value)),

      seasonal_effect = if (.env$method == "median") {
        safe_median(seasonal_value)
      } else {
        safe_mean(seasonal_value)
      },

      .groups = "drop"
    ) |>
    dplyr::left_join(
      trend_reference,
      by = "keyword",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      relative_effect = safe_relative_effect(
        seasonal_effect,
        mean_trend
      ),

      seasonal_index = 100 * (1 + relative_effect),

      frequency = .env$frequency,

      method = .env$method,

      input_frequency = .env$input_frequency,

      interval_seconds = .env$interval,

      timezone = .env$profile_tz
    )

  # PERIOD LABELS ------------------------------------------------------

  day_labels <- c(
    "Mon",
    "Tue",
    "Wed",
    "Thu",
    "Fri",
    "Sat",
    "Sun"
  )

  format_time <- function(seconds) {
    seconds <- as.integer(round(seconds))

    sprintf(
      "%02d:%02d:%02d",
      seconds %/% 3600,
      (seconds %% 3600) %/% 60,
      seconds %% 60
    )
  }

  result <- result |>
    dplyr::mutate(
      period_label = switch(
        .env$frequency,

        monthly = month.abb[period],

        weekly = sprintf("W%02d", period),

        daily = format(
          as.Date("2000-01-01") + period - 1,
          "%b %d"
        ),

        day_of_week = .env$day_labels[period],

        hour_of_day = sprintf("%02d:00", period),

        hour_of_week = paste(
          .env$day_labels[period %/% 24 + 1L],
          sprintf("%02d:00", period %% 24)
        ),

        time_of_day = format_time(
          period * .env$interval
        )
      )
    )

  # FINAL OUTPUT -------------------------------------------------------

  result |>
    dplyr::select(
      keyword,
      period,
      n,
      seasonal_effect,
      mean_trend,
      relative_effect,
      seasonal_index,
      frequency,
      method,
      period_label,
      input_frequency,
      interval_seconds,
      timezone
    ) |>
    dplyr::arrange(keyword, period)
}
