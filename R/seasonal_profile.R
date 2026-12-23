seasonal_profile <- function(
  data,
  frequency = NULL,
  method = c("median", "stl"),
  tz = "UTC"
) {
  method <- match.arg(method)

  # VALIDATE INPUTS ----------------------------------------------------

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
      paste(setdiff(required_cols, names(data)), collapse = ", "),
      call. = FALSE
    )
  }

  if (anyNA(data$date) || anyNA(data$keyword)) {
    stop(
      "Dates and keywords cannot be missing.",
      call. = FALSE
    )
  }

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per timestamp.",
      call. = FALSE
    )
  }

  if (
    length(tz) != 1L ||
      is.na(tz) ||
      !tz %in% c("UTC", OlsonNames())
  ) {
    stop("Invalid timezone.", call. = FALSE)
  }

  # IDENTIFY TEMPORAL RESOLUTION ---------------------------------------

  frequency_info <- infer_frequency(data)

  input_frequency <- frequency_info$frequency

  if (is.null(frequency)) {
    frequency <- switch(
      input_frequency,
      monthly = "monthly",
      weekly = "weekly",
      daily = "day_of_week",
      hourly = "hour_of_day",
      minute = "time_of_day",
      subminute = "time_of_day",
      stop("Unsupported input frequency.", call. = FALSE)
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

  if (
    frequency %in%
      c("hour_of_day", "hour_of_week") &&
      frequency_info$interval_seconds > 3600
  ) {
    stop(
      "Hourly profiles require observations at least hourly.",
      call. = FALSE
    )
  }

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

  # PREPARE DATA -------------------------------------------------------

  data <- data |>
    dplyr::ungroup() |>
    dplyr::arrange(keyword, date) |>
    dplyr::mutate(
      local_date = if (intraday) {
        lubridate::with_tz(
          as.POSIXct(date, tz = "UTC"),
          tzone = tz
        )
      } else {
        lubridate::with_tz(
          as.POSIXct(date, tz = "UTC"),
          tzone = "UTC"
        )
      },

      seasonal_value = if (method == "median") {
        observed - trend
      } else {
        seasonal
      }
    )

  # ASSIGN SEASONAL PERIOD ---------------------------------------------

  interval <- frequency_info$interval_seconds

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
            interval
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

      seasonal_effect = if (method == "median") {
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
      relative_effect = dplyr::if_else(
        is.finite(mean_trend) & mean_trend > 0,
        seasonal_effect / mean_trend,
        NA_real_
      ),

      seasonal_index = 100 * (1 + relative_effect),

      frequency = .env$frequency,

      method = .env$method,

      input_frequency = .env$input_frequency,

      interval_seconds = .env$interval,

      timezone = if (intraday) tz else "UTC"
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

        day_of_week = day_labels[period],

        hour_of_day = sprintf("%02d:00", period),

        hour_of_week = paste(
          day_labels[period %/% 24 + 1L],
          sprintf("%02d:00", period %% 24)
        ),

        time_of_day = format_time(
          period * interval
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
