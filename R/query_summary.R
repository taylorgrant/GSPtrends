#' Summarize Search Interest and Competitive Performance
#'
#' Calculates descriptive statistics, share of search,
#' rolling performance comparisons, baseline indices,
#' and measurement quality metrics for each keyword.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   and the numeric column specified by `value`.
#' @param value Name of the numeric interest column.
#' @param baseline Optional start and end boundaries for
#'   calculating baseline-relative indices.
#' @param windows Positive integer vector specifying rolling
#'   comparison windows in observations. If NULL, defaults
#'   are determined from the inferred sampling frequency.
#' @param annual_period Positive integer specifying the
#'   annual comparison offset in observations. If NULL,
#'   the offset is determined from the inferred frequency.
#' @param exclude_last Logical. If TRUE, excludes the final
#'   timestamp across the entire dataset.
#'
#' @details
#' All keywords are evaluated over a common observation
#' grid. Absent keyword-date combinations are represented
#' as missing observations.
#'
#' Descriptive statistics use finite observations.
#' Missingness is calculated relative to the expected
#' observation grid, while the proportion of zeros is
#' calculated relative to finite observations.
#'
#' Share of search is calculated independently at each
#' timestamp. A valid denominator requires finite,
#' non-negative interest for every keyword and positive
#' total interest.
#'
#' Mean share represents the arithmetic mean of periodic
#' shares, rather than share of cumulative interest.
#'
#' Rolling comparisons require complete windows of finite
#' observations. Missing observations are not imputed.
#'
#' Period-over-period comparisons use adjacent windows.
#' Annual comparisons use windows offset by `annual_period`
#' observations and therefore approximate calendar-year
#' comparisons.
#'
#' Relative interest changes require a positive comparison
#' denominator. Share changes are absolute differences in
#' proportions and can be multiplied by 100 to obtain
#' percentage-point changes.
#'
#' Baseline indices use the mean of finite observations
#' within the specified baseline period.
#'
#' When original measurement columns are available,
#' measurement quality is assessed using retrieved
#' observations rather than artificially completed rows.
#' Attaching source-level quality metrics requires a single
#' measurement source per keyword.
#'
#' Negative values are permitted, but competitive share
#' is undefined at timestamps containing negative values.
#' Relative growth, baseline indices, and coefficients of
#' variation should only be interpreted for measures with
#' meaningful ratio-scale properties.
#'
#' @return A tibble containing one row per keyword.
#'
#' Descriptive columns include observation counts,
#' interest statistics, peak date, share, missingness,
#' zero prevalence, and coefficient of variation.
#'
#' For each window `w`, additional columns include:
#' \describe{
#'   \item{recent_mean_w}{Mean interest over the latest window.}
#'   \item{recent_share_w}{Mean share over the latest window.}
#'   \item{period_change_w}{Relative change from the preceding
#'     adjacent window.}
#'   \item{yoy_change_w}{Relative change from the window
#'     offset by the annual comparison period.}
#'   \item{share_change_w}{Absolute share change from the
#'     preceding adjacent window.}
#'   \item{share_yoy_w}{Absolute share change from the
#'     annual comparison window.}
#' }
#'
#' Baseline and measurement quality columns are included
#' when the corresponding inputs are available.
#'
#' @examples
#' data <- data.frame(
#'   date = seq(
#'     as.Date("2024-01-01"),
#'     by = "week",
#'     length.out = 20
#'   ),
#'   keyword = "BMW",
#'   hits_calibrated = seq_len(20)
#' )
#'
#' query_summary(
#'   data,
#'   windows = c(4, 13),
#'   exclude_last = FALSE
#' )
#'
#' @export
query_summary <- function(
  data,
  value = "hits_calibrated",
  baseline = NULL,
  windows = NULL,
  annual_period = NULL,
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

  required_cols <- c("date", "keyword", value)

  if (
    !is.data.frame(data) ||
      !all(required_cols %in% names(data))
  ) {
    stop("Missing required columns.", call. = FALSE)
  }

  if (!is.numeric(data[[value]])) {
    stop("The value column must be numeric.", call. = FALSE)
  }

  if (!inherits(data$date, c("Date", "POSIXct"))) {
    stop("date must be Date or POSIXct.", call. = FALSE)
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

  data <- dplyr::ungroup(data)

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per date.",
      call. = FALSE
    )
  }

  if (nrow(data) == 0L) {
    stop(
      "No observations available to summarize.",
      call. = FALSE
    )
  }

  # INFER TEMPORAL RESOLUTION ------------------------------------------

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
      any(
        windows < 1 |
          windows != floor(windows) |
          windows > .Machine$integer.max
      )
  ) {
    stop(
      "windows must contain positive integers.",
      call. = FALSE
    )
  }

  if (
    length(annual_period) != 1L ||
      !is.numeric(annual_period) ||
      !is.finite(annual_period) ||
      annual_period < 1 ||
      annual_period != floor(annual_period) ||
      annual_period > .Machine$integer.max
  ) {
    stop(
      "annual_period must be a positive integer.",
      call. = FALSE
    )
  }

  windows <- sort(unique(as.integer(windows)))
  annual_period <- as.integer(annual_period)

  # HELPER FUNCTIONS --------------------------------------------------

  safe_mean <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0L) NA_real_ else mean(x)
  }

  safe_median <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0L) NA_real_ else stats::median(x)
  }

  safe_max <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0L) NA_real_ else max(x)
  }

  safe_min <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0L) NA_real_ else min(x)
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

  period_mean <- function(x, window, offset = 0L) {
    n <- length(x)

    # Avoid integer overflow when adding window and offset
    if (offset > n || window > n - offset) {
      return(NA_real_)
    }

    end <- n - offset
    start <- end - window + 1L

    values <- x[start:end]

    if (any(!is.finite(values))) {
      return(NA_real_)
    }

    mean(values)
  }

  # PREPARE DATA ------------------------------------------------------

  data <- data |>
    dplyr::arrange(keyword, date)

  # Preserve the original competitive universe
  all_keywords <- unique(data$keyword)

  n_keywords <- length(all_keywords)

  # Construct the grid using the original frequency metadata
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
      "No observations available to summarize.",
      call. = FALSE
    )
  }

  # Retain actual retrieved observations for quality assessment
  observed_data <- data

  # Complete the common analytical panel
  data <- tidyr::expand_grid(
    keyword = all_keywords,
    date = all_dates
  ) |>
    dplyr::left_join(
      data,
      by = c("keyword", "date"),
      relationship = "one-to-one"
    ) |>
    dplyr::arrange(keyword, date)

  # CALCULATE COMPETITIVE SHARE ---------------------------------------

  data <- data |>
    dplyr::group_by(date) |>
    dplyr::mutate(
      total_interest = if (
        dplyr::n() == .env$n_keywords &&
          all(is.finite(.data[[value]])) &&
          all(.data[[value]] >= 0)
      ) {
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

  # DESCRIPTIVE SUMMARY -----------------------------------------------

  result <- data |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      start_date = min(date),
      end_date = max(date),

      n_periods = dplyr::n(),
      n_observed = sum(is.finite(.data[[value]])),

      mean_interest = safe_mean(.data[[value]]),
      median_interest = safe_median(.data[[value]]),
      min_interest = safe_min(.data[[value]]),
      max_interest = safe_max(.data[[value]]),

      latest_interest = dplyr::last(.data[[value]]),

      peak_date = if (any(is.finite(.data[[value]]))) {
        date[which.max(
          replace(
            .data[[value]],
            !is.finite(.data[[value]]),
            -Inf
          )
        )]
      } else {
        date[NA_integer_]
      },

      sd_interest = stats::sd(
        .data[[value]][is.finite(.data[[value]])]
      ),

      mean_share = safe_mean(summary_share),
      latest_share = dplyr::last(summary_share),

      pct_missing = mean(!is.finite(.data[[value]])),

      pct_zero = safe_mean(
        as.numeric(
          .data[[value]][is.finite(.data[[value]])] == 0
        )
      ),

      .groups = "drop"
    ) |>
    dplyr::mutate(
      cv_interest = safe_ratio(
        sd_interest,
        mean_interest
      )
    )

  # ROLLING PERFORMANCE -----------------------------------------------

  for (w in windows) {
    rolling <- data |>
      dplyr::group_by(keyword) |>
      dplyr::summarise(
        recent_mean = period_mean(
          .data[[value]],
          window = .env$w
        ),

        previous_mean = period_mean(
          .data[[value]],
          window = .env$w,
          offset = .env$w
        ),

        year_ago_mean = period_mean(
          .data[[value]],
          window = .env$w,
          offset = .env$annual_period
        ),

        recent_share = period_mean(
          summary_share,
          window = .env$w
        ),

        previous_share = period_mean(
          summary_share,
          window = .env$w,
          offset = .env$w
        ),

        year_ago_share = period_mean(
          summary_share,
          window = .env$w,
          offset = .env$annual_period
        ),

        .groups = "drop"
      ) |>
      dplyr::mutate(
        period_change = safe_ratio(
          recent_mean,
          previous_mean
        ) -
          1,

        yoy_change = safe_ratio(
          recent_mean,
          year_ago_mean
        ) -
          1,

        share_change = recent_share - previous_share,

        share_yoy = recent_share - year_ago_share
      ) |>
      dplyr::select(
        keyword,
        recent_mean,
        recent_share,
        period_change,
        yoy_change,
        share_change,
        share_yoy
      ) |>
      dplyr::rename_with(
        ~ paste0(.x, "_", w),
        -keyword
      )

    result <- result |>
      dplyr::left_join(
        rolling,
        by = "keyword",
        relationship = "one-to-one"
      )
  }

  # BASELINE PERFORMANCE ----------------------------------------------

  if (!is.null(baseline)) {
    baseline_stats <- data |>
      filter_baseline(baseline) |>
      dplyr::group_by(keyword) |>
      dplyr::summarise(
        baseline_n = sum(is.finite(.data[[value]])),

        baseline_mean = safe_mean(.data[[value]]),

        .groups = "drop"
      )

    result <- result |>
      dplyr::left_join(
        baseline_stats,
        by = "keyword",
        relationship = "one-to-one"
      ) |>
      dplyr::mutate(
        baseline_n = dplyr::coalesce(baseline_n, 0L),

        latest_index = 100 *
          safe_ratio(
            latest_interest,
            baseline_mean
          )
      )

    for (w in windows) {
      mean_col <- paste0("recent_mean_", w)
      index_col <- paste0("recent_index_", w)

      result <- result |>
        dplyr::mutate(
          !!index_col := 100 *
            safe_ratio(
              .data[[mean_col]],
              baseline_mean
            )
        )
    }
  }

  # DATA QUALITY ------------------------------------------------------

  if ("hits_status" %in% names(observed_data)) {
    quality <- observed_data |>
      dplyr::group_by(keyword) |>
      dplyr::summarise(
        pct_reported_zero = safe_mean(
          as.numeric(hits_status == "reported_zero")
        ),

        pct_censored = safe_mean(
          as.numeric(hits_status == "censored")
        ),

        .groups = "drop"
      )

    result <- result |>
      dplyr::left_join(
        quality,
        by = "keyword",
        relationship = "one-to-one"
      )
  }

  if (
    all(
      c("hits", "hits_status", "query") %in%
        names(observed_data)
    )
  ) {
    quality_data <- observed_data |>
      dplyr::filter(!is.na(query))

    source_counts <- quality_data |>
      dplyr::distinct(keyword, query) |>
      dplyr::count(keyword, name = "n_sources")

    if (any(source_counts$n_sources > 1L)) {
      stop(
        paste(
          "Measurement quality requires one query per keyword.",
          "Consolidate measurement sources before summarizing."
        ),
        call. = FALSE
      )
    }

    quality <- if (nrow(quality_data) > 0L) {
      quality_data |>
        assess_quality() |>
        dplyr::select(
          keyword,
          query,
          n_distinct_hits,
          relative_quantization_rmse,
          quality,
          needs_refinement
        )
    } else {
      tibble::tibble(
        keyword = observed_data$keyword[0],
        query = observed_data$query[0],
        n_distinct_hits = integer(),
        relative_quantization_rmse = double(),
        quality = character(),
        needs_refinement = logical()
      )
    }

    result <- result |>
      dplyr::left_join(
        quality,
        by = "keyword",
        relationship = "one-to-one"
      )
  }

  # RETURN RESULTS ----------------------------------------------------

  result |>
    dplyr::arrange(dplyr::desc(mean_interest))
}
