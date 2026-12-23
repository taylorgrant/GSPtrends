#' Summarize Search Interest by Calendar Period
#'
#' Aggregates search interest and competitive share into
#' calendar periods and calculates period-over-period,
#' annual, and baseline-relative performance metrics.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   and the numeric column specified by `value`.
#' @param value Name of the numeric interest column.
#'   Values must be non-negative and finite or missing.
#' @param period Calendar aggregation period. One of
#'   `"hourly"`, `"daily"`, `"weekly"`, `"monthly"`,
#'   `"quarterly"`, or `"annual"`.
#' @param frequency Input sampling frequency. If `"auto"`,
#'   the frequency is inferred from the supplied timestamps.
#'   An explicitly specified frequency must match the
#'   inferred frequency.
#' @param baseline Optional start and end boundaries for
#'   calculating baseline-relative performance.
#' @param exclude_last Logical. If TRUE, excludes the final
#'   timestamp across the entire dataset while retaining
#'   its expected position in the calendar observation grid.
#' @param complete_only Logical. If TRUE, returns only
#'   periods with complete interest and competitive share
#'   coverage.
#' @param week_start Integer from 1 to 7 specifying the
#'   first day of the week, with Monday equal to 1 and
#'   Sunday equal to 7.
#'
#' @details
#' All timestamps and calendar boundaries are evaluated
#' in UTC. Calendar periods are left-inclusive and
#' right-exclusive.
#'
#' The expected observation grid extends across the
#' complete calendar periods containing the first and
#' last supplied timestamps. The original sampling-grid
#' alignment is preserved.
#'
#' Absent observations are represented as missing values.
#' Missing observations are not imputed.
#'
#' Interest coverage is the proportion of expected
#' observations with finite interest values. Share coverage
#' is the proportion with valid competitive shares.
#'
#' A period is complete only when both interest coverage
#' and share coverage equal one.
#'
#' Share of search requires finite, non-negative interest
#' for every keyword and positive total interest at the
#' corresponding timestamp. Period share is the arithmetic
#' mean of valid periodic shares.
#'
#' Period-over-period and annual comparisons require
#' complete current and comparison periods. Comparisons
#' are aligned by calendar period identifiers rather than
#' by the positions of available rows.
#'
#' Annual comparisons use offsets of 8760 hours, 365 days,
#' 52 weeks, 12 months, four quarters, or one year.
#' Hourly, daily, and weekly offsets approximate
#' calendar-year comparisons and may differ from the
#' corresponding calendar date.
#'
#' Interest changes are relative changes requiring a
#' positive comparison denominator. Share changes are
#' absolute differences in proportions and can be
#' multiplied by 100 to obtain percentage-point changes.
#'
#' Baseline indices compare period mean interest against
#' the mean of finite baseline observations. Baseline
#' share changes compare period mean share against the
#' mean of valid baseline shares.
#'
#' When incomplete periods are retained, descriptive
#' statistics and baseline-relative metrics may be
#' calculated from partial observations. Period-over-period
#' and annual comparisons remain unavailable.
#'
#' Observations are assigned to calendar periods according
#' to their timestamps. Observations representing intervals
#' that cross calendar boundaries are not prorated.
#'
#' Mean interest represents average search intensity,
#' not cumulative search volume.
#'
#' Calendar periods containing no expected sampling
#' timestamps are not represented in the output.
#'
#' @return A tibble containing one row per keyword and
#'   calendar period, with the following columns:
#' \describe{
#'   \item{keyword}{Search keyword.}
#'   \item{period_label}{Formatted calendar period label.}
#'   \item{period_start, period_end}{Inclusive start and
#'     exclusive end timestamps in UTC.}
#'   \item{period, frequency}{Aggregation period and
#'     input sampling frequency.}
#'   \item{n_periods}{Expected observation count.}
#'   \item{n_observed}{Finite interest observation count.}
#'   \item{n_share_observed}{Valid share observation count.}
#'   \item{coverage, share_coverage}{Interest and share
#'     coverage proportions.}
#'   \item{complete_period}{Whether both coverage
#'     proportions equal one.}
#'   \item{mean_interest, median_interest}{Descriptive
#'     interest statistics.}
#'   \item{mean_share}{Mean periodic competitive share.}
#'   \item{period_change, yoy_change}{Relative interest
#'     changes against the preceding and annual periods.}
#'   \item{share_change, share_yoy}{Absolute share
#'     changes against the preceding and annual periods.}
#' }
#'
#' When a baseline is supplied, additional columns include:
#' \describe{
#'   \item{baseline_n}{Number of finite baseline
#'     interest observations.}
#'   \item{baseline_mean}{Mean baseline interest.}
#'   \item{baseline_share}{Mean baseline competitive share.}
#'   \item{interest_index}{Period mean interest relative
#'     to baseline mean interest, multiplied by 100.}
#'   \item{share_baseline_change}{Absolute difference
#'     between period mean share and baseline mean share.}
#' }
#'
#' @seealso [query_summary()], [calculate_share()],
#'   [infer_frequency()]
#'
#' @examples
#' data <- data.frame(
#'   date = seq(
#'     as.Date("2024-01-01"),
#'     by = "day",
#'     length.out = 91
#'   ),
#'   keyword = "BMW",
#'   hits_calibrated = seq_len(91)
#' )
#'
#' period_summary(
#'   data,
#'   period = "monthly",
#'   exclude_last = FALSE
#' )
#'
#' @export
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
      "No observations available.",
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

  if (any(data[[value]] < 0, na.rm = TRUE)) {
    stop(
      "Interest values cannot be negative.",
      call. = FALSE
    )
  }

  if (any(is.infinite(data[[value]]))) {
    stop(
      "Interest values cannot be infinite.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(week_start) ||
      length(week_start) != 1L ||
      !is.finite(week_start) ||
      !week_start %in% 1:7
  ) {
    stop(
      "week_start must be an integer between 1 and 7.",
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

  if (
    !is.logical(complete_only) ||
      length(complete_only) != 1L ||
      is.na(complete_only)
  ) {
    stop(
      "complete_only must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  week_start <- as.integer(week_start)

  # PREPARE DATA -------------------------------------------------------

  data <- data |>
    dplyr::ungroup() |>
    dplyr::transmute(
      interest_value = .data[[value]],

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
    ratio <- x / y

    dplyr::if_else(
      is.finite(x) &
        is.finite(y) &
        y > 0 &
        is.finite(ratio),
      ratio,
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
      dplyr::filter(date < .env$last_date)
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
      data,
      by = c("keyword", "date"),
      relationship = "one-to-one"
    )

  # CALCULATE SHARE ----------------------------------------------------

  data <- data |>
    dplyr::group_by(date) |>
    dplyr::mutate(
      total_interest = if (all(is.finite(interest_value))) {
        sum(interest_value)
      } else {
        NA_real_
      },

      summary_share = safe_ratio(
        interest_value,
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
        baseline_n = sum(is.finite(interest_value)),

        baseline_mean = safe_mean(interest_value),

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
        is.finite(interest_value)
      ),

      n_share_observed = sum(
        is.finite(summary_share)
      ),

      mean_interest = safe_mean(interest_value),

      median_interest = safe_median(interest_value),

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

      period_id = period_id + .env$annual_offset,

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
