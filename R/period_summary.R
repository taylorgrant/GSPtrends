period_summary <- function(
  data,
  value = "hits_calibrated",
  period = c(
    "quarterly",
    "monthly",
    "annual",
    "weekly",
    "daily",
    "hourly"
  ),
  frequency = c(
    "auto",
    "daily",
    "weekly",
    "monthly",
    "hourly",
    "minute",
    "subminute"
  ),
  baseline = NULL,
  exclude_last = TRUE,
  complete_only = TRUE,
  week_start = 7L
) {
  period <- match.arg(period)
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

  if (nrow(data) == 0L) {
    stop("No observations available.", call. = FALSE)
  }

  if (!is.numeric(data[[value]])) {
    stop("The value column must be numeric.", call. = FALSE)
  }

  if (!inherits(data$date, c("Date", "POSIXct"))) {
    stop("date must be Date or POSIXct.", call. = FALSE)
  }

  if (anyNA(data$date) || anyNA(data$keyword)) {
    stop(
      "Dates and keywords cannot be missing.",
      call. = FALSE
    )
  }

  if (any(data[[value]] < 0, na.rm = TRUE)) {
    stop(
      "Interest values cannot be negative.",
      call. = FALSE
    )
  }

  if (
    length(week_start) != 1L ||
      !week_start %in% 1:7
  ) {
    stop(
      "week_start must be between 1 and 7.",
      call. = FALSE
    )
  }

  # PREPARE DATA -------------------------------------------------------

  data <- data |>
    dplyr::ungroup() |>
    dplyr::mutate(
      date = lubridate::with_tz(
        as.POSIXct(date, tz = "UTC"),
        tzone = "UTC"
      ),
      keyword = as.character(keyword)
    ) |>
    dplyr::arrange(keyword, date)

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per timestamp.",
      call. = FALSE
    )
  }

  # IDENTIFY INPUT FREQUENCY -------------------------------------------

  frequency_info <- infer_frequency(data)

  if (!frequency_info$aligned) {
    stop(
      "Timestamps do not align to a regular observation grid.",
      call. = FALSE
    )
  }

  if (frequency == "auto") {
    frequency <- frequency_info$frequency
  } else if (frequency != frequency_info$frequency) {
    stop(
      "Specified frequency does not match inferred frequency.",
      call. = FALSE
    )
  }

  frequency_rank <- c(
    subminute = 1L,
    minute = 2L,
    hourly = 3L,
    daily = 4L,
    weekly = 5L,
    monthly = 6L
  )

  period_rank <- c(
    hourly = 3L,
    daily = 4L,
    weekly = 5L,
    monthly = 6L,
    quarterly = 7L,
    annual = 8L
  )

  if (!frequency %in% names(frequency_rank)) {
    stop(
      "Unsupported input frequency.",
      call. = FALSE
    )
  }

  if (frequency_rank[[frequency]] > period_rank[[period]]) {
    stop(
      "Cannot aggregate observations to a finer resolution.",
      call. = FALSE
    )
  }

  if (
    period == "hourly" &&
      frequency_info$interval_seconds > 3600
  ) {
    stop(
      "Sampling interval exceeds one hour.",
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

  safe_ratio <- function(x, y) {
    dplyr::if_else(
      is.finite(x) & is.finite(y) & y > 0,
      x / y,
      NA_real_
    )
  }

  calendar_unit <- switch(
    period,
    hourly = "hour",
    daily = "day",
    weekly = "week",
    monthly = "month",
    quarterly = "quarter",
    annual = "year"
  )

  get_period_start <- function(x) {
    lubridate::floor_date(
      x,
      unit = calendar_unit,
      week_start = week_start
    )
  }

  get_period_end <- function(x) {
    lubridate::ceiling_date(
      x,
      unit = calendar_unit,
      week_start = week_start,
      change_on_boundary = TRUE
    )
  }

  # BUILD EXPECTED TIMESTAMP GRID --------------------------------------

  keywords <- sort(unique(data$keyword))

  grid_start <- get_period_start(min(data$date))

  grid_end <- get_period_end(max(data$date))

  if (frequency == "monthly") {
    expected_dates <- seq(
      from = grid_start,
      to = grid_end,
      by = "month"
    )
  } else {
    interval <- frequency_info$interval_seconds

    # Preserve original sampling-grid alignment
    offset <- (as.numeric(min(data$date)) -
      as.numeric(grid_start)) %%
      interval

    expected_dates <- seq(
      from = grid_start + offset,
      to = grid_end,
      by = interval
    )
  }

  # Period boundaries are left-inclusive, right-exclusive
  expected_dates <- expected_dates[
    expected_dates < grid_end
  ]

  # EXCLUDE POTENTIALLY PARTIAL OBSERVATION -----------------------------

  if (exclude_last) {
    last_date <- max(data$date)

    data <- data |>
      dplyr::filter(date < last_date)
  }

  if (nrow(data) == 0L) {
    stop(
      "No observations remain after excluding the last timestamp.",
      call. = FALSE
    )
  }

  # COMPLETE KEYWORD-TIMESTAMP GRID ------------------------------------

  data <- tidyr::expand_grid(
    keyword = keywords,
    date = expected_dates
  ) |>
    dplyr::left_join(
      data |>
        dplyr::select(
          keyword,
          date,
          dplyr::all_of(value)
        ),
      by = c("keyword", "date"),
      relationship = "one-to-one"
    )

  # CALCULATE SHARE ----------------------------------------------------

  data <- data |>
    dplyr::group_by(date) |>
    dplyr::mutate(
      total_interest = if (all(is.finite(.data[[value]]))) {
        sum(.data[[value]])
      } else {
        NA_real_
      },

      summary_share = safe_ratio(
        .data[[value]],
        total_interest
      )
    ) |>
    dplyr::ungroup()

  # BASELINE INTEREST --------------------------------------------------

  if (!is.null(baseline)) {
    baseline_stats <- data |>
      filter_baseline(baseline) |>
      dplyr::group_by(keyword) |>
      dplyr::summarise(
        baseline_n = sum(is.finite(.data[[value]])),
        baseline_mean = safe_mean(.data[[value]]),
        baseline_share = safe_mean(summary_share),
        .groups = "drop"
      )
  }

  # CALENDAR PERIOD AGGREGATION ----------------------------------------

  result <- data |>
    dplyr::mutate(
      period_start = get_period_start(date)
    ) |>
    dplyr::group_by(keyword, period_start) |>
    dplyr::summarise(
      n_periods = dplyr::n(),

      n_observed = sum(
        is.finite(.data[[value]])
      ),

      n_share_observed = sum(
        is.finite(summary_share)
      ),

      mean_interest = safe_mean(.data[[value]]),

      median_interest = safe_median(.data[[value]]),

      mean_share = safe_mean(summary_share),

      .groups = "drop"
    ) |>
    dplyr::mutate(
      period_end = get_period_end(period_start),

      coverage = n_observed / n_periods,

      share_coverage = n_share_observed / n_periods,

      complete_period = coverage == 1 &
        share_coverage == 1,

      period = .env$period,
      frequency = .env$frequency
    )

  # PERIOD IDENTIFIERS -------------------------------------------------

  result <- result |>
    dplyr::mutate(
      year = lubridate::year(period_start),

      period_id = switch(
        .env$period,

        hourly = as.numeric(period_start) %/% 3600,

        daily = as.numeric(period_start) %/% 86400,

        weekly = as.numeric(period_start) %/% 604800,

        monthly = year * 12L + lubridate::month(period_start),

        quarterly = year * 4L + lubridate::quarter(period_start),

        annual = year
      ),

      period_label = switch(
        .env$period,

        hourly = format(
          period_start,
          "%Y-%m-%d %H:%M",
          tz = "UTC"
        ),

        daily = format(
          period_start,
          "%Y-%m-%d",
          tz = "UTC"
        ),

        weekly = format(
          period_start,
          "%Y-%m-%d",
          tz = "UTC"
        ),

        monthly = format(
          period_start,
          "%Y-%m",
          tz = "UTC"
        ),

        quarterly = paste0(
          year,
          " Q",
          lubridate::quarter(period_start)
        ),

        annual = as.character(year)
      )
    )

  # PREPARE VALID COMPARISON PERIODS -----------------------------------

  comparison <- result |>
    dplyr::transmute(
      keyword,
      period_id,

      comparison_interest = dplyr::if_else(
        complete_period,
        mean_interest,
        NA_real_
      ),

      comparison_share = dplyr::if_else(
        complete_period,
        mean_share,
        NA_real_
      )
    )

  # PREVIOUS PERIOD ----------------------------------------------------

  previous <- comparison |>
    dplyr::transmute(
      keyword,
      period_id = period_id + 1L,
      previous_interest = comparison_interest,
      previous_share = comparison_share
    )

  # YEAR-AGO PERIOD ----------------------------------------------------

  annual_offset <- switch(
    period,
    hourly = 8760L,
    daily = 365L,
    weekly = 52L,
    monthly = 12L,
    quarterly = 4L,
    annual = 1L
  )

  year_ago <- comparison |>
    dplyr::transmute(
      keyword,
      period_id = period_id + annual_offset,
      year_ago_interest = comparison_interest,
      year_ago_share = comparison_share
    )

  # CALCULATE PERFORMANCE METRICS -------------------------------------

  result <- result |>
    dplyr::left_join(
      previous,
      by = c("keyword", "period_id"),
      relationship = "one-to-one"
    ) |>
    dplyr::left_join(
      year_ago,
      by = c("keyword", "period_id"),
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      period_change = dplyr::if_else(
        complete_period,
        safe_ratio(
          mean_interest,
          previous_interest
        ) -
          1,
        NA_real_
      ),

      yoy_change = dplyr::if_else(
        complete_period,
        safe_ratio(
          mean_interest,
          year_ago_interest
        ) -
          1,
        NA_real_
      ),

      share_change = dplyr::if_else(
        complete_period,
        mean_share - previous_share,
        NA_real_
      ),

      share_yoy = dplyr::if_else(
        complete_period,
        mean_share - year_ago_share,
        NA_real_
      )
    )

  # BASELINE INDEX -----------------------------------------------------

  if (!is.null(baseline)) {
    result <- result |>
      dplyr::left_join(
        baseline_stats,
        by = "keyword",
        relationship = "many-to-one"
      ) |>
      dplyr::mutate(
        baseline_n = dplyr::coalesce(
          baseline_n,
          0L
        ),

        interest_index = 100 *
          safe_ratio(
            mean_interest,
            baseline_mean
          ),

        share_baseline_change = mean_share - baseline_share
      )
  }

  # FILTER INCOMPLETE PERIODS ------------------------------------------

  if (complete_only) {
    result <- result |>
      dplyr::filter(complete_period)
  }

  # FINAL OUTPUT -------------------------------------------------------

  result |>
    dplyr::select(
      keyword,
      period_label,
      period_start,
      period_end,
      period,
      frequency,
      n_periods,
      n_observed,
      n_share_observed,
      coverage,
      share_coverage,
      complete_period,
      mean_interest,
      median_interest,
      mean_share,
      period_change,
      yoy_change,
      share_change,
      share_yoy,
      dplyr::any_of(
        c(
          "baseline_n",
          "baseline_mean",
          "baseline_share",
          "interest_index",
          "share_baseline_change"
        )
      )
    ) |>
    dplyr::arrange(keyword, period_start)
}
