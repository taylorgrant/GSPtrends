event_analysis <- function(
  data,
  event_start,
  event_end = event_start,
  pre_periods = NULL,
  post_periods = NULL,
  value = "hits_calibrated",
  event_name = NULL,
  frequency = c(
    "auto",
    "daily",
    "weekly",
    "monthly",
    "hourly",
    "minute",
    "subminute"
  ),
  exclude_last = TRUE
) {
  frequency <- match.arg(frequency)

  # VALIDATE INPUTS ----------------------------------------------------

  required_cols <- c("date", "keyword", value)

  if (!all(required_cols %in% names(data))) {
    stop(
      "Missing required columns: ",
      paste(setdiff(required_cols, names(data)), collapse = ", "),
      call. = FALSE
    )
  }

  if (!is.numeric(data[[value]])) {
    stop("The value column must be numeric.", call. = FALSE)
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

  # IDENTIFY TEMPORAL RESOLUTION ---------------------------------------

  frequency_info <- infer_frequency(data)

  if (!frequency_info$aligned) {
    stop(
      "Timestamps do not align to a regular observation grid.",
      call. = FALSE
    )
  }

  if (frequency == "auto") {
    frequency <- frequency_info$frequency
  }

  if (frequency != frequency_info$frequency) {
    stop(
      "Specified frequency does not match the observed frequency.",
      call. = FALSE
    )
  }

  interval <- frequency_info$interval_seconds

  # DEFAULT EVENT WINDOWS ----------------------------------------------

  default_periods <- switch(
    frequency,
    monthly = 3L,
    weekly = 13L,
    daily = 28L,
    hourly = as.integer(86400 / interval),
    minute = as.integer(3600 / interval),
    subminute = as.integer(3600 / interval),
    stop("Unsupported frequency.", call. = FALSE)
  )

  if (is.null(pre_periods)) {
    pre_periods <- default_periods
  }

  if (is.null(post_periods)) {
    post_periods <- default_periods
  }

  valid_periods <- function(x) {
    is.numeric(x) &&
      length(x) == 1L &&
      is.finite(x) &&
      x >= 1 &&
      x == floor(x)
  }

  if (
    !valid_periods(pre_periods) ||
      !valid_periods(post_periods)
  ) {
    stop(
      "pre_periods and post_periods must be positive integers.",
      call. = FALSE
    )
  }

  pre_periods <- as.integer(pre_periods)
  post_periods <- as.integer(post_periods)

  # PARSE EVENT BOUNDARIES ---------------------------------------------

  parse_event_boundary <- function(x) {
    if (length(x) != 1L || is.na(x)) {
      stop("Invalid event boundary.", call. = FALSE)
    }

    date_only <- inherits(x, "Date") ||
      (is.character(x) &&
        grepl("^\\d{4}-\\d{2}-\\d{2}$", x))

    timestamp <- as.POSIXct(x, tz = "UTC")

    if (is.na(timestamp)) {
      stop("Invalid event timestamp.", call. = FALSE)
    }

    list(
      timestamp = timestamp,
      date_only = date_only
    )
  }

  start_boundary <- parse_event_boundary(event_start)
  end_boundary <- parse_event_boundary(event_end)

  event_start <- start_boundary$timestamp
  event_end <- end_boundary$timestamp

  if (end_boundary$date_only) {
    # Exclusive upper boundary for date-only inputs
    end_exclusive <- event_end + lubridate::days(1)

    if (event_start >= end_exclusive) {
      stop(
        "event_end must not precede event_start.",
        call. = FALSE
      )
    }
  } else {
    if (event_end < event_start) {
      stop(
        "event_end must not precede event_start.",
        call. = FALSE
      )
    }
  }

  # ALIGN EVENT TO OBSERVATION GRID ------------------------------------

  origin <- frequency_info$start

  if (frequency == "monthly") {
    event_period_start <- lubridate::floor_date(
      event_start,
      unit = "month"
    )

    event_period_end <- lubridate::floor_date(
      event_end,
      unit = "month"
    )

    event_dates <- seq(
      from = event_period_start,
      to = event_period_end,
      by = "month"
    )

    pre_dates <- seq(
      from = event_period_start,
      by = "-1 month",
      length.out = pre_periods + 1L
    )[-1L] |>
      sort()

    post_dates <- seq(
      from = event_period_end,
      by = "month",
      length.out = post_periods + 1L
    )[-1L]
  } else {
    # Align to the actual sampling grid rather than
    # assuming timestamps always begin on calendar boundaries.

    start_id <- floor(
      as.numeric(
        difftime(event_start, origin, units = "secs")
      ) /
        interval
    )

    end_id <- if (end_boundary$date_only) {
      ceiling(
        as.numeric(
          difftime(end_exclusive, origin, units = "secs")
        ) /
          interval
      ) -
        1
    } else {
      floor(
        as.numeric(
          difftime(event_end, origin, units = "secs")
        ) /
          interval
      )
    }

    event_period_start <- origin + start_id * interval

    event_period_end <- origin + end_id * interval

    event_dates <- seq(
      from = event_period_start,
      to = event_period_end,
      by = interval
    )

    pre_dates <- event_period_start -
      rev(seq_len(pre_periods)) * interval

    post_dates <- event_period_end +
      seq_len(post_periods) * interval
  }

  # CONSTRUCT EVENT GRID -----------------------------------------------

  event_periods <- length(event_dates)

  period_dates <- tibble::tibble(
    date = c(pre_dates, event_dates, post_dates),

    period = factor(
      rep(
        c("pre", "event", "post"),
        times = c(
          pre_periods,
          event_periods,
          post_periods
        )
      ),
      levels = c("pre", "event", "post")
    ),

    relative_period = seq.int(
      from = -pre_periods,
      length.out = pre_periods +
        event_periods +
        post_periods
    )
  )

  analysis_start <- min(period_dates$date)
  analysis_end <- max(period_dates$date)

  keywords <- unique(data$keyword)

  # PREPARE OBSERVED DATA ----------------------------------------------

  data <- data |>
    dplyr::ungroup() |>
    dplyr::mutate(
      date = as.POSIXct(date, tz = "UTC")
    ) |>
    dplyr::arrange(keyword, date)

  if (exclude_last) {
    last_date <- max(data$date)

    data <- data |>
      dplyr::filter(date < last_date)
  }

  observed_data <- data |>
    dplyr::select(
      keyword,
      date,
      observed = dplyr::all_of(value)
    )

  # HELPER FUNCTIONS ---------------------------------------------------

  safe_mean <- function(x) {
    if (length(x) == 0L || any(!is.finite(x))) {
      return(NA_real_)
    }

    mean(x)
  }

  safe_sum <- function(x) {
    if (length(x) == 0L || any(!is.finite(x))) {
      return(NA_real_)
    }

    sum(x)
  }

  safe_ratio <- function(numerator, denominator) {
    dplyr::if_else(
      is.finite(numerator) &
        is.finite(denominator) &
        denominator > 0,
      numerator / denominator,
      NA_real_
    )
  }

  # COMPLETE EVENT PANEL -----------------------------------------------

  event_data <- tidyr::expand_grid(
    keyword = keywords,
    date = period_dates$date
  ) |>
    dplyr::left_join(
      period_dates,
      by = "date",
      relationship = "many-to-one"
    ) |>
    dplyr::left_join(
      observed_data,
      by = c("keyword", "date"),
      relationship = "one-to-one"
    ) |>
    dplyr::arrange(keyword, date)

  # CALCULATE SHARE ----------------------------------------------------

  event_data <- event_data |>
    dplyr::group_by(date) |>
    dplyr::mutate(
      total_interest = if (
        all(is.finite(observed)) &&
          all(observed >= 0)
      ) {
        sum(observed)
      } else {
        NA_real_
      },

      share = safe_ratio(
        observed,
        total_interest
      )
    ) |>
    dplyr::ungroup()

  # ESTIMATE FIXED PRE-EVENT BASELINE -----------------------------------

  baseline <- event_data |>
    dplyr::filter(period == "pre") |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      baseline_mean = safe_mean(observed),

      baseline_share = safe_mean(share),

      .groups = "drop"
    )

  # CALCULATE EVENT-LEVEL METRICS ---------------------------------------

  event_data <- event_data |>
    dplyr::left_join(
      baseline,
      by = "keyword",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      expected = baseline_mean,

      excess = observed - expected,

      relative_deviation = safe_ratio(
        observed,
        expected
      ) -
        1,

      share_deviation = share - baseline_share,

      relative_seconds = as.numeric(
        difftime(
          date,
          .env$event_start,
          units = "secs"
        )
      ),

      relative_hour = relative_seconds / 3600,

      relative_day = relative_seconds / 86400,

      event_name = .env$event_name %||% "Event"
    )

  # SUMMARISE PRE / EVENT / POST PERIODS --------------------------------

  period_stats <- event_data |>
    dplyr::group_by(keyword, period) |>
    dplyr::summarise(
      mean_interest = safe_mean(observed),

      mean_share = safe_mean(share),

      n_periods = dplyr::n(),

      n_observed = sum(is.finite(observed)),

      n_share_observed = sum(is.finite(share)),

      coverage = n_observed / n_periods,

      share_coverage = n_share_observed / n_periods,

      complete = n_observed == n_periods,

      share_complete = n_share_observed == n_periods,

      .groups = "drop"
    ) |>
    tidyr::pivot_wider(
      names_from = period,
      values_from = c(
        mean_interest,
        mean_share,
        n_periods,
        n_observed,
        n_share_observed,
        coverage,
        share_coverage,
        complete,
        share_complete
      ),
      names_glue = "{period}_{.value}"
    )

  # SUMMARISE EVENT PEAK AND CUMULATIVE EXCESS ---------------------------

  event_stats <- event_data |>
    dplyr::filter(period == "event") |>
    dplyr::group_by(keyword) |>
    dplyr::group_modify(function(.x, .y) {
      valid <- all(is.finite(.x$observed))

      peak <- if (valid) {
        which.max(.x$observed)
      } else {
        NA_integer_
      }

      peak_date <- .x$date[peak]

      peak_interest <- .x$observed[peak]

      time_to_peak_seconds <- as.numeric(
        difftime(
          peak_date,
          event_period_start,
          units = "secs"
        )
      )

      tibble::tibble(
        peak_interest = peak_interest,

        peak_date = peak_date,

        time_to_peak = time_to_peak_seconds / 86400,

        time_to_peak_hours = time_to_peak_seconds / 3600,

        time_to_peak_periods = .x$relative_period[peak],

        cumulative_observed = safe_sum(.x$observed),

        cumulative_expected = safe_sum(.x$expected),

        cumulative_excess = safe_sum(.x$excess)
      )
    }) |>
    dplyr::ungroup()

  # COMBINE EVENT SUMMARY ----------------------------------------------

  summary <- baseline |>
    dplyr::left_join(
      period_stats,
      by = "keyword",
      relationship = "one-to-one"
    ) |>
    dplyr::left_join(
      event_stats,
      by = "keyword",
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      event_name = .env$event_name %||% "Event",

      event_start = .env$event_start,

      event_end = .env$event_end,

      frequency = .env$frequency,

      event_mean = event_mean_interest,

      post_mean = post_mean_interest,

      event_share = event_mean_share,

      post_share = post_mean_share,

      event_lift = safe_ratio(
        event_mean,
        baseline_mean
      ) -
        1,

      peak_lift = safe_ratio(
        peak_interest,
        baseline_mean
      ) -
        1,

      post_lift = safe_ratio(
        post_mean,
        baseline_mean
      ) -
        1,

      relative_excess = safe_ratio(
        cumulative_excess,
        cumulative_expected
      ),

      retained_lift = safe_ratio(
        post_lift,
        event_lift
      ),

      event_share_change = event_share - baseline_share,

      post_share_change = post_share - baseline_share
    )

  # ORGANISE SUMMARY OUTPUT --------------------------------------------

  coverage_metrics <- c(
    "n_periods",
    "n_observed",
    "n_share_observed",
    "coverage",
    "share_coverage",
    "complete",
    "share_complete"
  )

  coverage_cols <- unlist(
    lapply(
      c("pre", "event", "post"),
      function(p) {
        paste0(p, "_", coverage_metrics)
      }
    ),
    use.names = FALSE
  )

  summary <- summary |>
    dplyr::select(
      keyword,
      event_name,
      event_start,
      event_end,
      frequency,
      baseline_mean,
      event_mean,
      event_lift,
      peak_interest,
      peak_lift,
      peak_date,
      time_to_peak,
      time_to_peak_hours,
      time_to_peak_periods,
      cumulative_observed,
      cumulative_expected,
      cumulative_excess,
      relative_excess,
      post_mean,
      post_lift,
      retained_lift,
      baseline_share,
      event_share,
      post_share,
      event_share_change,
      post_share_change,
      dplyr::all_of(coverage_cols)
    ) |>
    dplyr::arrange(
      dplyr::desc(event_lift)
    )

  # COVERAGE WARNINGS --------------------------------------------------

  if (
    any(!summary$pre_complete) ||
      any(!summary$event_complete) ||
      any(!summary$post_complete)
  ) {
    warning(
      paste(
        "One or more event windows have incomplete observations.",
        "Affected summary metrics have been set to NA."
      ),
      call. = FALSE
    )
  }

  # EVENT CONFIGURATION ------------------------------------------------

  config <- list(
    event_name = event_name %||% "Event",

    event_start = event_start,

    event_end = event_end,

    event_end_date_only = end_boundary$date_only,

    event_period_start = event_period_start,

    event_period_end = event_period_end,

    pre_periods = pre_periods,

    event_periods = event_periods,

    post_periods = post_periods,

    analysis_start = analysis_start,

    analysis_end = analysis_end,

    frequency = frequency,

    interval_seconds = interval,

    value = value,

    baseline_method = "pre_event_mean",

    exclude_last = exclude_last,

    timezone = "UTC"
  )

  # FINAL OUTPUT -------------------------------------------------------

  list(
    summary = summary,
    data = event_data,
    config = config
  )
}
