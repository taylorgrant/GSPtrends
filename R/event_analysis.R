#' Analyze Search Interest Around an Event
#'
#' Evaluates search interest and competitive search share before,
#' during, and after a specified event using a fixed pre-event
#' reference baseline.
#'
#' @param data A data frame containing `date`, `keyword`, and the
#'   numeric interest column specified by `value`. Typically the
#'   `data` component returned by [get_trends()] or the output
#'   of another interest preparation function.
#' @param event_start Event start date or timestamp. Accepts a
#'   character string, Date, or POSIXct object.
#' @param event_end Event end date or timestamp. Defaults to
#'   `event_start`. Date-only end boundaries include the entire
#'   specified calendar day.
#' @param pre_periods Positive integer specifying the number of
#'   observation periods preceding the event. If NULL, a
#'   frequency-specific default is used.
#' @param post_periods Positive integer specifying the number of
#'   observation periods following the event. If NULL, a
#'   frequency-specific default is used.
#' @param value Name of the numeric interest column. Defaults
#'   to `"hits_calibrated"`.
#' @param event_name Optional descriptive event label. Defaults
#'   to `"Event"`.
#' @param frequency Sampling frequency. Defaults to `"auto"`,
#'   which infers frequency from the input. Explicit frequencies
#'   must match the observed sampling frequency.
#' @param exclude_last Logical indicating whether to exclude
#'   the final timestamp from observed data. Defaults to TRUE
#'   because the final Google Trends observation may represent
#'   an incomplete period.
#'
#' @details
#' ## Event alignment
#'
#' Event boundaries are interpreted in UTC and aligned to the
#' observation grid.
#'
#' Monthly observations are aligned to calendar months.
#' Other observations are aligned to the inferred sampling
#' interval and grid origin.
#'
#' An event includes every observation period from its aligned
#' start through its aligned end. Date-only end boundaries
#' include the entire specified day, whereas datetime end
#' boundaries include the observation period containing the
#' specified timestamp.
#'
#' Event alignment does not prorate observations. An observation
#' period containing an event boundary may therefore include
#' activity occurring outside the exact event interval.
#'
#' ## Default windows
#'
#' When pre-event or post-event window lengths are unspecified,
#' the following defaults are used:
#'
#' - Monthly: 3 observations.
#' - Weekly: 13 observations.
#' - Daily: 28 observations.
#' - Hourly: approximately 24 hours.
#' - Minute and subminute: approximately 60 minutes.
#'
#' Intraday window lengths are converted to whole observation
#' counts using the inferred sampling interval.
#'
#' ## Baseline estimation
#'
#' Expected interest is defined as the arithmetic mean of the
#' pre-event observations:
#'
#' \deqn{B = \frac{1}{n_{pre}}\sum_{t \in pre} Y_t}
#'
#' This baseline remains constant throughout the pre-event,
#' event, and post-event windows.
#'
#' No adjustment is made for underlying trends, seasonality,
#' serial dependence, or concurrent events.
#'
#' ## Relative lift
#'
#' Event lift is calculated as:
#'
#' \deqn{L_{event} = \bar{Y}_{event}/B - 1}
#'
#' Peak lift and post-event lift are calculated relative to
#' the same pre-event baseline.
#'
#' Relative lift requires a strictly positive, finite baseline.
#'
#' Retained lift is calculated as:
#'
#' \deqn{L_{retained} = L_{post}/L_{event}}
#'
#' Retained lift is defined only when event lift is strictly
#' positive. It is not bounded between zero and one.
#'
#' Relative lift measures are generally inappropriate for
#' centered transformations such as z-scores.
#'
#' ## Cumulative excess
#'
#' Cumulative excess is the sum of observed interest minus
#' expected interest across event periods:
#'
#' \deqn{C = \sum_{t \in event}(Y_t-B)}
#'
#' Relative excess divides cumulative excess by cumulative
#' expected interest.
#'
#' Under the fixed baseline and complete observation windows,
#' relative excess is equivalent to event lift when the
#' baseline is strictly positive.
#'
#' Cumulative measures are expressed in interest-period units
#' rather than absolute search counts.
#'
#' ## Competitive search share
#'
#' Search share is calculated at each timestamp relative to
#' all keywords in the supplied dataset.
#'
#' Share requires finite, non-negative interest observations
#' for every keyword and a strictly positive total.
#'
#' Period-level shares are arithmetic means of timestamp-level
#' shares.
#'
#' Share changes represent absolute differences in proportions,
#' rather than relative growth.
#'
#' Share should only be interpreted when the supplied interest
#' values are comparable across keywords and measured on a
#' meaningful ratio scale.
#'
#' ## Observation coverage
#'
#' A complete keyword-by-timestamp panel is constructed for
#' the requested analysis window.
#'
#' Missing observations are retained as NA. No interpolation
#' or imputation is performed.
#'
#' Period means and cumulative metrics require complete finite
#' observations for their respective windows. Peak metrics
#' require complete event observations.
#'
#' When multiple event observations share the maximum interest
#' value, the earliest timestamp is selected as the peak.
#'
#' Interest and share coverage are evaluated separately.
#'
#' When `exclude_last = TRUE`, the final timestamp is excluded
#' from observed data but retained in the expected analysis
#' grid when applicable.
#'
#' ## Interpretation
#'
#' Event analysis is descriptive and does not establish causal
#' effects, statistical significance, or incremental search
#' volume.
#'
#' The fixed pre-event mean is a reference baseline, not an
#' estimated counterfactual.
#'
#' Comparisons across events should account for sampling
#' frequency, window length, underlying seasonality, and
#' observation coverage.
#'
#' @return A list containing three components:
#'
#' \describe{
#'   \item{summary}{One row per keyword containing baseline,
#'     event and post-event interest, relative lift, peak timing,
#'     cumulative excess, competitive share, and coverage
#'     diagnostics.}
#'   \item{data}{A complete keyword-by-timestamp event panel
#'     containing observed and expected interest, excess
#'     interest, relative deviations, competitive share, and
#'     event-relative timing.}
#'   \item{config}{Event boundaries, aligned observation
#'     boundaries, analysis window lengths, sampling frequency,
#'     baseline method, and configuration.}
#' }
#'
#' The summary is ordered by decreasing event lift.
#'
#' ## Summary metrics
#'
#' \describe{
#'   \item{baseline_mean}{Mean pre-event interest.}
#'   \item{event_mean}{Mean event-period interest.}
#'   \item{event_lift}{Relative change from baseline to event.}
#'   \item{peak_interest}{Maximum observed event interest.}
#'   \item{peak_lift}{Relative change from baseline to peak.}
#'   \item{peak_date}{Timestamp of maximum event interest.}
#'   \item{time_to_peak}{Elapsed days from aligned event start
#'     to peak interest.}
#'   \item{time_to_peak_hours}{Elapsed hours from aligned event
#'     start to peak interest.}
#'   \item{time_to_peak_periods}{Observation periods from
#'     aligned event start to peak interest.}
#'   \item{cumulative_observed}{Sum of observed event interest.}
#'   \item{cumulative_expected}{Sum of expected event interest.}
#'   \item{cumulative_excess}{Sum of observed minus expected
#'     event interest.}
#'   \item{relative_excess}{Cumulative excess divided by
#'     cumulative expected interest.}
#'   \item{post_mean}{Mean post-event interest.}
#'   \item{post_lift}{Relative change from baseline to post-event.}
#'   \item{retained_lift}{Post-event lift divided by positive
#'     event lift.}
#'   \item{baseline_share}{Mean pre-event search share.}
#'   \item{event_share}{Mean event-period search share.}
#'   \item{post_share}{Mean post-event search share.}
#'   \item{event_share_change}{Event share minus baseline share.}
#'   \item{post_share_change}{Post-event share minus baseline
#'     share.}
#' }
#'
#' Coverage diagnostics are returned separately for the pre,
#' event, and post windows, using the corresponding prefixes:
#'
#' \describe{
#'   \item{n_periods}{Number of expected observation periods.}
#'   \item{n_observed}{Number of finite interest observations.}
#'   \item{n_share_observed}{Number of finite share observations.}
#'   \item{coverage}{Proportion of expected interest observations
#'     available.}
#'   \item{share_coverage}{Proportion of expected share
#'     observations available.}
#'   \item{complete}{Whether all interest observations are
#'     available.}
#'   \item{share_complete}{Whether all share observations are
#'     available.}
#' }
#'
#' In the event panel, `relative_period` is measured from the
#' aligned event start, whereas `relative_seconds`,
#' `relative_hour`, and `relative_day` are measured from the
#' actual supplied event start.
#'
#' For date-only event end boundaries, the configuration's
#' `event_end` records midnight at the beginning of that day.
#' The `event_end_date_only` flag indicates that the entire
#' calendar day was included.
#'
#' @seealso [query_summary()], [period_summary()],
#'   [calculate_share()], [detect_anomalies()]
#'
#' @examples
#' dates <- seq(
#'   as.Date("2024-01-01"),
#'   by = "day",
#'   length.out = 60
#' )
#'
#' interest <- rep(50, length(dates))
#' interest[29:31] <- c(70, 100, 80)
#' interest[32:38] <- 60
#'
#' data <- data.frame(
#'   date = dates,
#'   keyword = "BMW",
#'   hits_calibrated = interest
#' )
#'
#' result <- event_analysis(
#'   data,
#'   event_start = "2024-01-29",
#'   event_end = "2024-01-31",
#'   pre_periods = 14,
#'   post_periods = 7,
#'   event_name = "Campaign Launch"
#' )
#'
#' result$summary
#'
#' @export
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

  if (!is.data.frame(data)) {
    stop(
      "data must be a data frame.",
      call. = FALSE
    )
  }

  if (
    !is.character(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !nzchar(value)
  ) {
    stop(
      "value must be a single column name.",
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
      "data cannot be empty.",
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
    !is.logical(exclude_last) ||
      length(exclude_last) != 1L ||
      is.na(exclude_last)
  ) {
    stop(
      "exclude_last must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  if (is.null(event_name)) {
    event_name <- "Event"
  }

  if (
    !is.character(event_name) ||
      length(event_name) != 1L ||
      is.na(event_name) ||
      !nzchar(trimws(event_name))
  ) {
    stop(
      "event_name must be a non-empty character string.",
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
    hourly = floor(86400 / interval),
    minute = floor(3600 / interval),
    subminute = floor(3600 / interval),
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
      x < .Machine$integer.max &&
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
    if (
      length(x) != 1L ||
        is.na(x) ||
        !(is.character(x) ||
          inherits(x, c("Date", "POSIXct")))
    ) {
      stop(
        "Invalid event boundary.",
        call. = FALSE
      )
    }

    date_only <- inherits(x, "Date") ||
      (is.character(x) &&
        grepl("^\\d{4}-\\d{2}-\\d{2}$", x))

    timestamp <- tryCatch(
      {
        if (inherits(x, "Date")) {
          as.POSIXct(
            as.character(x),
            tz = "UTC"
          )
        } else if (inherits(x, "POSIXct")) {
          lubridate::with_tz(
            x,
            tzone = "UTC"
          )
        } else {
          as.POSIXct(x, tz = "UTC")
        }
      },
      error = function(e) {
        stop(
          "Invalid event timestamp.",
          call. = FALSE
        )
      }
    )

    if (
      length(timestamp) != 1L ||
        !is.finite(as.numeric(timestamp))
    ) {
      stop(
        "Invalid event timestamp.",
        call. = FALSE
      )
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

    event_periods <-
      (lubridate::year(event_period_end) -
        lubridate::year(event_period_start)) *
      12 +
      lubridate::month(event_period_end) -
      lubridate::month(event_period_start) +
      1
  } else {
    # Align to the actual sampling grid rather than
    # assuming timestamps begin on calendar boundaries.

    start_id <- floor(
      as.numeric(
        difftime(
          event_start,
          origin,
          units = "secs"
        )
      ) /
        interval
    )

    end_id <- if (end_boundary$date_only) {
      ceiling(
        as.numeric(
          difftime(
            end_exclusive,
            origin,
            units = "secs"
          )
        ) /
          interval
      ) -
        1
    } else {
      floor(
        as.numeric(
          difftime(
            event_end,
            origin,
            units = "secs"
          )
        ) /
          interval
      )
    }

    event_period_start <- origin +
      start_id * interval

    event_period_end <- origin +
      end_id * interval

    event_periods <- end_id - start_id + 1
  }

  # VALIDATE EVENT GRID SIZE -------------------------------------------

  total_periods <- as.double(pre_periods) +
    as.double(event_periods) +
    as.double(post_periods)

  if (
    !is.finite(event_periods) ||
      event_periods < 1 ||
      !is.finite(total_periods) ||
      total_periods > .Machine$integer.max
  ) {
    stop(
      "The requested event window is too large or invalid.",
      call. = FALSE
    )
  }

  event_periods <- as.integer(event_periods)

  keywords <- unique(data$keyword)

  if (total_periods * length(keywords) > .Machine$integer.max) {
    stop(
      "The requested keyword-by-timestamp panel is too large.",
      call. = FALSE
    )
  }

  # CONSTRUCT EVENT DATES ---------------------------------------------

  if (frequency == "monthly") {
    event_dates <- seq(
      from = event_period_start,
      by = "month",
      length.out = event_periods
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
    event_dates <- seq(
      from = event_period_start,
      by = interval,
      length.out = event_periods
    )

    pre_dates <- event_period_start -
      rev(seq_len(pre_periods)) * interval

    post_dates <- event_period_end +
      seq_len(post_periods) * interval
  }

  # CONSTRUCT EVENT GRID -----------------------------------------------

  period_dates <- tibble::tibble(
    date = c(
      pre_dates,
      event_dates,
      post_dates
    ),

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
      length.out = total_periods
    )
  )

  analysis_start <- min(period_dates$date)
  analysis_end <- max(period_dates$date)

  # PREPARE OBSERVED DATA ----------------------------------------------

  observed_data <- data |>
    dplyr::transmute(
      keyword = keyword,

      date = lubridate::with_tz(
        as.POSIXct(date, tz = "UTC"),
        tzone = "UTC"
      ),

      observed = .data[[value]]
    ) |>
    dplyr::arrange(keyword, date)

  if (exclude_last) {
    last_date <- max(observed_data$date)

    observed_data <- observed_data |>
      dplyr::filter(
        date < .env$last_date
      )
  }

  # HELPER FUNCTIONS ---------------------------------------------------

  safe_mean <- function(x) {
    if (
      length(x) == 0L ||
        any(!is.finite(x))
    ) {
      return(NA_real_)
    }

    result <- mean(x)

    if (is.finite(result)) {
      result
    } else {
      NA_real_
    }
  }

  safe_sum <- function(x) {
    if (
      length(x) == 0L ||
        any(!is.finite(x))
    ) {
      return(NA_real_)
    }

    result <- sum(x)

    if (is.finite(result)) {
      as.numeric(result)
    } else {
      NA_real_
    }
  }

  safe_ratio <- function(numerator, denominator) {
    ratio <- numerator / denominator

    dplyr::if_else(
      is.finite(numerator) &
        is.finite(denominator) &
        denominator > 0 &
        is.finite(ratio),
      ratio,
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
        safe_sum(observed)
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

      event_name = .env$event_name
    )

  # SUMMARISE PRE / EVENT / POST PERIODS --------------------------------

  period_stats <- event_data |>
    dplyr::group_by(
      keyword,
      period
    ) |>
    dplyr::summarise(
      mean_interest = safe_mean(observed),

      mean_share = safe_mean(share),

      n_periods = dplyr::n(),

      n_observed = sum(
        is.finite(observed)
      ),

      n_share_observed = sum(
        is.finite(share)
      ),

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

        cumulative_observed = safe_sum(
          .x$observed
        ),

        cumulative_expected = safe_sum(
          .x$expected
        ),

        cumulative_excess = safe_sum(
          .x$excess
        )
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
      event_name = .env$event_name,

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

      event_share_change = event_share -
        baseline_share,

      post_share_change = post_share -
        baseline_share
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
        paste0(
          p,
          "_",
          coverage_metrics
        )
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

  incomplete_interest <- any(
    !summary$pre_complete |
      !summary$event_complete |
      !summary$post_complete
  )

  incomplete_share <- any(
    !summary$pre_share_complete |
      !summary$event_share_complete |
      !summary$post_share_complete
  )

  if (incomplete_interest) {
    warning(
      paste(
        "One or more event windows have incomplete observations.",
        "Affected summary metrics have been set to NA."
      ),
      call. = FALSE
    )
  } else if (incomplete_share) {
    warning(
      paste(
        "One or more event windows have incomplete share coverage.",
        "Affected share metrics have been set to NA."
      ),
      call. = FALSE
    )
  }

  # EVENT CONFIGURATION ------------------------------------------------

  config <- list(
    event_name = event_name,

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
