parse_baseline <- function(baseline, tz = "UTC") {
  if (is.null(baseline)) {
    return(NULL)
  }

  if (length(baseline) != 2L || anyNA(baseline)) {
    stop(
      "baseline must contain a valid start and end.",
      call. = FALSE
    )
  }

  date_only <- inherits(baseline, "Date") |
    grepl("^\\d{4}-\\d{2}-\\d{2}$", as.character(baseline))

  bounds <- as.POSIXct(baseline, tz = tz)

  if (anyNA(bounds) || bounds[1] > bounds[2]) {
    stop("Invalid baseline boundaries.", call. = FALSE)
  }

  # Date-only end boundaries include the entire day
  if (date_only[2]) {
    bounds[2] <- bounds[2] + lubridate::days(1)
  }

  list(
    start = bounds[1],
    end = bounds[2],
    end_inclusive = !date_only[2]
  )
}

filter_baseline <- function(data, baseline, tz = "UTC") {
  bounds <- parse_baseline(baseline, tz = tz)

  if (is.null(bounds)) {
    return(data)
  }

  timestamps <- as.POSIXct(data$date, tz = tz)

  keep <- timestamps >= bounds$start &
    if (bounds$end_inclusive) {
      timestamps <= bounds$end
    } else {
      timestamps < bounds$end
    }

  data[which(keep), , drop = FALSE]
}

default_windows <- function(info) {
  frequency <- info$frequency

  if (frequency == "monthly") {
    return(c(1L, 3L, 6L, 12L))
  }

  if (frequency == "weekly") {
    return(c(4L, 13L, 26L, 52L))
  }

  if (frequency == "daily") {
    return(c(7L, 14L, 28L, 90L))
  }

  # Intraday windows expressed in seconds
  durations <- switch(
    frequency,
    hourly = c(6, 12, 24, 48) * 3600,
    minute = c(5, 15, 30, 60) * 60,
    subminute = c(1, 5, 15, 30) * 60,
    stop("Unsupported frequency.", call. = FALSE)
  )

  windows <- durations / info$interval_seconds

  sort(unique(
    as.integer(windows[
      windows >= 1 & windows == floor(windows)
    ])
  ))
}

default_annual_period <- function(info) {
  switch(
    info$frequency,

    monthly = 12L,

    weekly = 52L,

    daily = 365L,

    as.integer(round(
      365 * 86400 / info$interval_seconds
    ))
  )
}

expected_timestamps <- function(data, info = NULL) {
  if (is.null(info)) {
    info <- infer_frequency(data)
  }

  if (!info$aligned) {
    stop(
      "Timestamps do not align to a regular observation grid.",
      call. = FALSE
    )
  }

  dates <- if (info$frequency == "monthly") {
    seq(
      from = info$start,
      to = info$end,
      by = "month"
    )
  } else {
    seq(
      from = info$start,
      to = info$end,
      by = info$interval_seconds
    )
  }

  # Preserve the original timestamp class
  if (inherits(data$date, "Date")) {
    dates <- as.Date(dates, tz = "UTC")
  }

  dates
}

format_window <- function(window, info) {
  frequency <- info$frequency

  if (frequency %in% c("monthly", "weekly", "daily")) {
    amount <- window

    unit <- switch(
      frequency,
      monthly = "month",
      weekly = "week",
      daily = "day"
    )
  } else if (frequency %in% c("hourly", "minute", "subminute")) {
    seconds <- window * info$interval_seconds

    if (seconds %% 86400 == 0) {
      amount <- seconds / 86400
      unit <- "day"
    } else if (seconds %% 3600 == 0) {
      amount <- seconds / 3600
      unit <- "hour"
    } else if (seconds %% 60 == 0) {
      amount <- seconds / 60
      unit <- "minute"
    } else {
      amount <- seconds
      unit <- "second"
    }
  } else {
    amount <- window
    unit <- "observation"
  }

  paste0(amount, "-", unit)
}

smoothing_label <- function(data, window, alignment = NULL) {
  info <- tryCatch(
    infer_frequency(data),
    error = function(e) NULL
  )

  window_label <- if (is.null(info) || !isTRUE(info$regular)) {
    paste0(window, "-observation")
  } else {
    format_window(window, info)
  }

  paste(
    c(window_label, alignment, "moving average"),
    collapse = " "
  )
}

infer_frequency <- function(data) {
  if (!"date" %in% names(data)) {
    stop("Data must contain a date column.", call. = FALSE)
  }

  if (!inherits(data$date, c("Date", "POSIXct"))) {
    stop("date must be Date or POSIXct.", call. = FALSE)
  }

  if (anyNA(data$date)) {
    stop("Timestamps cannot be missing.", call. = FALSE)
  }

  dates <- sort(unique(
    as.POSIXct(data$date, tz = "UTC")
  ))

  if (length(dates) < 2L) {
    stop("At least two timestamps are required.", call. = FALSE)
  }

  gaps <- as.numeric(diff(dates), units = "secs")

  # IDENTIFY MONTHLY DATA ----------------------------------------------

  month_id <- lubridate::year(dates) * 12L + lubridate::month(dates)

  monthly <- all(lubridate::day(dates) == 1L) &&
    all(as.numeric(dates) %% 86400 == 0) &&
    all(diff(month_id) >= 1L) &&
    any(diff(month_id) == 1L)

  # IDENTIFY SAMPLING INTERVAL -----------------------------------------

  if (monthly) {
    frequency <- "monthly"
    interval_seconds <- NA_real_

    expected_dates <- seq(
      from = min(dates),
      to = max(dates),
      by = "month"
    )

    regular <- all(diff(month_id) == 1L)
    aligned <- TRUE
  } else {
    gap_counts <- table(gaps)

    interval_seconds <- as.numeric(
      names(gap_counts)[which.max(gap_counts)]
    )

    frequency <- dplyr::case_when(
      interval_seconds < 60 ~ "subminute",
      interval_seconds < 3600 ~ "minute",
      interval_seconds < 86400 ~ "hourly",
      interval_seconds == 86400 ~ "daily",
      interval_seconds == 604800 ~ "weekly",
      TRUE ~ "other"
    )

    aligned <- all(gaps %% interval_seconds == 0)
    regular <- all(gaps == interval_seconds)

    expected_dates <- if (aligned) {
      seq(
        from = min(dates),
        to = max(dates),
        by = interval_seconds
      )
    } else {
      NULL
    }
  }

  # SEASONAL PERIODS ---------------------------------------------------

  observations_per_cycle <- function(seconds) {
    if (is.na(interval_seconds)) {
      return(NA_integer_)
    }

    n <- seconds / interval_seconds

    if (n < 1 || n != floor(n)) {
      return(NA_integer_)
    }

    as.integer(n)
  }

  periods <- c(
    hour = observations_per_cycle(3600),
    day = observations_per_cycle(86400),
    week = observations_per_cycle(604800),
    year = switch(
      frequency,
      monthly = 12L,
      weekly = 52L,
      daily = 365L,
      NA_integer_
    )
  )

  # DEFAULT SEASONAL PERIOD -------------------------------------------

  seasonal_period <- switch(
    frequency,
    subminute = periods[["day"]],
    minute = periods[["day"]],
    hourly = periods[["day"]],
    daily = periods[["week"]],
    weekly = periods[["year"]],
    monthly = periods[["year"]],
    NA_integer_
  )

  n_expected <- if (aligned) {
    length(expected_dates)
  } else {
    NA_integer_
  }

  # RETURN METADATA ----------------------------------------------------

  list(
    frequency = frequency,
    interval_seconds = interval_seconds,
    start = min(dates),
    end = max(dates),
    n_observations = length(dates),
    n_expected = n_expected,
    n_missing = n_expected - length(dates),
    coverage = length(dates) / n_expected,
    regular = regular,
    aligned = aligned,
    periods = periods,
    seasonal_period = seasonal_period,
    seasonal_cycles = length(dates) / seasonal_period,
    stl_eligible = regular &&
      !is.na(seasonal_period) &&
      seasonal_period > 1L &&
      length(dates) > 2 * seasonal_period
  )
}
