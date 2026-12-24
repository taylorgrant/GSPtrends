#' Infer the Temporal Resolution of Search Interest Data
#'
#' Identifies the sampling frequency, temporal regularity,
#' observation coverage, and potential seasonal periods
#' of a search interest dataset.
#'
#' @param data A data frame containing a `date` column
#'   of class Date or POSIXct.
#'
#' @details
#' Frequency is inferred from the union of unique timestamps
#' across all keywords, rather than separately for each keyword.
#' Timestamps are evaluated in UTC.
#'
#' Monthly observations are identified by calendar-month
#' boundaries. Other frequencies are inferred from the most
#' frequently occurring interval between consecutive timestamps.
#' Ties are resolved in favor of the shorter interval.
#'
#' A series is regular when every consecutive observation
#' is separated by the inferred sampling interval. An aligned
#' series may contain missing observations but must conform
#' to the inferred observation grid.
#'
#' Annual seasonal periods are approximated as 52 observations
#' for weekly data and 365 observations for daily data.
#'
#' STL eligibility indicates whether the timestamp grid is
#' regular and contains more than two default seasonal cycles.
#' It does not establish that individual keyword series are
#' complete or contain valid observations.
#'
#' @return A list containing:
#' \describe{
#'   \item{frequency}{Inferred sampling frequency.}
#'   \item{interval_seconds}{Sampling interval in seconds,
#'     or NA for monthly data.}
#'   \item{start, end}{First and last timestamps in UTC.}
#'   \item{n_observations}{Number of unique timestamps.}
#'   \item{n_expected}{Expected number of timestamps.}
#'   \item{n_missing}{Number of missing timestamps.}
#'   \item{coverage}{Proportion of expected timestamps present.}
#'   \item{regular}{Whether observations are equally spaced.}
#'   \item{aligned}{Whether timestamps conform to the
#'     inferred observation grid.}
#'   \item{periods}{Observations per hour, day, week, and year,
#'     where applicable.}
#'   \item{seasonal_period}{Default seasonal period.}
#'   \item{seasonal_cycles}{Number of default seasonal cycles.}
#'   \item{stl_eligible}{Whether temporal requirements for
#'     STL decomposition are satisfied.}
#' }
#'
#' @examples
#' data <- data.frame(
#'   date = seq(
#'     as.Date("2024-01-07"),
#'     by = "week",
#'     length.out = 156
#'   )
#' )
#'
#' infer_frequency(data)
#'
#' @export
infer_frequency <- function(data) {
  if (!is.data.frame(data) || !"date" %in% names(data)) {
    stop("Data must contain a date column.", call. = FALSE)
  }

  if (!inherits(data$date, c("Date", "POSIXct"))) {
    stop("date must be Date or POSIXct.", call. = FALSE)
  }

  if (anyNA(data$date)) {
    stop("Timestamps cannot be missing.", call. = FALSE)
  }

  if (any(!is.finite(as.numeric(data$date)))) {
    stop("Timestamps must be finite.", call. = FALSE)
  }

  dates <- sort(unique(
    lubridate::with_tz(
      as.POSIXct(data$date, tz = "UTC"),
      tzone = "UTC"
    )
  ))

  n_observations <- length(dates)

  if (n_observations < 2L) {
    stop("At least two timestamps are required.", call. = FALSE)
  }

  start <- min(dates)
  end <- max(dates)

  gaps <- as.numeric(diff(dates), units = "secs")

  # IDENTIFY MONTHLY DATA ----------------------------------------------

  month_id <- lubridate::year(dates) * 12L + lubridate::month(dates)

  month_gaps <- diff(month_id)

  monthly <- all(lubridate::day(dates) == 1L) &&
    all(as.numeric(dates) %% 86400 == 0) &&
    all(month_gaps >= 1L) &&
    any(month_gaps == 1L)

  # IDENTIFY SAMPLING INTERVAL -----------------------------------------

  if (monthly) {
    frequency <- "monthly"
    interval_seconds <- NA_real_

    regular <- all(month_gaps == 1L)
    aligned <- TRUE

    n_expected <- max(month_id) - min(month_id) + 1L
  } else {
    unique_gaps <- sort(unique(gaps))

    gap_counts <- tabulate(
      match(gaps, unique_gaps),
      nbins = length(unique_gaps)
    )

    interval_seconds <- unique_gaps[which.max(gap_counts)]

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

    n_expected <- if (aligned) {
      as.numeric(difftime(end, start, units = "secs")) /
        interval_seconds +
        1
    } else {
      NA_real_
    }
  }

  # SEASONAL PERIODS ---------------------------------------------------

  observations_per_cycle <- function(seconds) {
    if (is.na(interval_seconds)) {
      return(NA_integer_)
    }

    n <- seconds / interval_seconds

    if (n < 1 || n != floor(n) || n > .Machine$integer.max) {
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

  # RETURN METADATA ----------------------------------------------------

  list(
    frequency = frequency,
    interval_seconds = interval_seconds,
    start = start,
    end = end,
    n_observations = n_observations,
    n_expected = n_expected,
    n_missing = n_expected - n_observations,
    coverage = n_observations / n_expected,
    regular = regular,
    aligned = aligned,
    periods = periods,
    seasonal_period = seasonal_period,
    seasonal_cycles = n_observations / seasonal_period,
    stl_eligible = regular &&
      !is.na(seasonal_period) &&
      seasonal_period > 1L &&
      n_observations > 2 * seasonal_period
  )
}

#' Parse Baseline Boundaries
#'
#' @param baseline NULL or a vector containing start and
#'   end boundaries as dates or timestamps.
#' @param tz Timezone used to interpret date-only and
#'   character datetime boundaries.
#'
#' @details
#' Date-only end boundaries include the entire calendar day.
#' Explicit datetime end boundaries are inclusive.
#'
#' @return NULL or a list containing start, end, and
#'   end_inclusive.
#'
#' @keywords internal
#' @noRd
parse_baseline <- function(baseline, tz = "UTC") {
  if (is.null(baseline)) {
    return(NULL)
  }

  if (
    length(baseline) != 2L ||
      anyNA(baseline) ||
      !inherits(baseline, c("character", "Date", "POSIXct"))
  ) {
    stop(
      "baseline must contain a valid start and end.",
      call. = FALSE
    )
  }

  if (
    !is.character(tz) ||
      length(tz) != 1L ||
      is.na(tz) ||
      !tz %in% c("UTC", OlsonNames())
  ) {
    stop("Invalid timezone.", call. = FALSE)
  }

  date_only <- inherits(baseline, "Date") |
    (is.character(baseline) &
      grepl("^\\d{4}-\\d{2}-\\d{2}$", as.character(baseline)))

  parse_boundary <- function(x) {
    if (inherits(x, "Date")) {
      x <- as.character(x)
    }

    tryCatch(
      lubridate::with_tz(
        as.POSIXct(x, tz = tz),
        tzone = tz
      ),
      error = function(e) {
        stop("Invalid baseline boundaries.", call. = FALSE)
      }
    )
  }

  start <- parse_boundary(baseline[1L])
  end <- parse_boundary(baseline[2L])

  if (
    anyNA(c(start, end)) ||
      any(!is.finite(as.numeric(c(start, end)))) ||
      start > end
  ) {
    stop("Invalid baseline boundaries.", call. = FALSE)
  }

  # Date-only end boundaries include the entire day
  if (date_only[2L]) {
    end <- end + lubridate::days(1)
  }

  list(
    start = start,
    end = end,
    end_inclusive = !date_only[2L]
  )
}

#' Filter Data to a Baseline Period
#'
#' @param data A data frame containing a date column.
#' @param baseline Baseline boundaries or NULL.
#' @param tz Timezone used to interpret baseline boundaries.
#'
#' @return The input data restricted to the baseline period.
#'   If baseline is NULL, the input is returned unchanged.
#'
#' @keywords internal
#' @noRd
filter_baseline <- function(data, baseline, tz = "UTC") {
  bounds <- parse_baseline(baseline, tz = tz)

  if (is.null(bounds)) {
    return(data)
  }

  if (
    !is.data.frame(data) ||
      !"date" %in% names(data) ||
      !inherits(data$date, c("Date", "POSIXct"))
  ) {
    stop(
      "Data must contain a Date or POSIXct date column.",
      call. = FALSE
    )
  }

  timestamps <- if (inherits(data$date, "Date")) {
    as.POSIXct(as.character(data$date), tz = tz)
  } else {
    data$date
  }

  keep <- timestamps >= bounds$start &
    if (bounds$end_inclusive) {
      timestamps <= bounds$end
    } else {
      timestamps < bounds$end
    }

  data[which(keep), , drop = FALSE]
}

#' Determine Default Analytical Windows
#'
#' @param info Frequency metadata from infer_frequency().
#'
#' @return An integer vector of window lengths expressed
#'   in observations.
#'
#' @details
#' Intraday windows are retained only when their durations
#' correspond to whole numbers of observations.
#'
#' @keywords internal
#' @noRd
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

#' Determine the Default Annual Comparison Period
#'
#' @param info Frequency metadata from infer_frequency().
#'
#' @return An integer representing the approximate number
#'   of observations in one year.
#'
#' @details
#' Uses 12 months, 52 weeks, or 365 days for the respective
#' frequencies. Other frequencies use the number of sampling
#' intervals in 365 days, rounded to the nearest integer.
#'
#' This is an observation-based approximation rather than
#' an exact calendar-year offset.
#'
#' @keywords internal
#' @noRd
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

#' Construct an Expected Observation Grid
#'
#' @param data A data frame containing a date column.
#' @param info Optional frequency metadata from
#'   infer_frequency().
#'
#' @return A vector of expected timestamps spanning the
#'   inferred observation period, preserving the original
#'   Date or POSIXct class.
#'
#' @details
#' Missing observations are represented by their expected
#' timestamps. Monthly grids use calendar months; other
#' grids use fixed sampling intervals in seconds.
#'
#' @keywords internal
#' @noRd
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

#' Format an Analytical Window Label
#'
#' @param window Window length expressed in observations.
#' @param info Frequency metadata from infer_frequency().
#'
#' @return A character label describing the window duration.
#'
#' @keywords internal
#' @noRd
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

#' Construct a Moving Average Label
#'
#' @param data A data frame containing a date column.
#' @param window Window length expressed in observations.
#' @param alignment Optional smoothing alignment label.
#'
#' @return A character label describing the moving average.
#'
#' @details
#' Temporal units are used when a regular sampling frequency
#' can be inferred. Otherwise, the label describes the
#' number of observations.
#'
#' @keywords internal
#' @noRd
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
