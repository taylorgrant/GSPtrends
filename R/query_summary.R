query_summary <- function(
  data,
  value = "hits_calibrated",
  baseline = NULL,
  windows = NULL,
  annual_period = NULL,
  exclude_last = TRUE
) {
  # VALIDATE INPUTS ----------------------------------------------------

  required_cols <- c("date", "keyword", value)

  if (!all(required_cols %in% names(data))) {
    stop("Missing required columns.", call. = FALSE)
  }

  if (!is.numeric(data[[value]])) {
    stop("The value column must be numeric.", call. = FALSE)
  }

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per date.",
      call. = FALSE
    )
  }

  if (anyNA(data$date) || anyNA(data$keyword)) {
    stop("Dates and keywords cannot be missing.", call. = FALSE)
  }

  # INFER TEMPORAL RESOLUTION -------------------------------------------

  frequency_info <- infer_frequency(data)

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
      any(windows < 1 | windows != floor(windows))
  ) {
    stop("windows must contain positive integers.", call. = FALSE)
  }

  if (
    length(annual_period) != 1L ||
      !is.numeric(annual_period) ||
      !is.finite(annual_period) ||
      annual_period < 1 ||
      annual_period != floor(annual_period)
  ) {
    stop("annual_period must be a positive integer.", call. = FALSE)
  }

  windows <- sort(unique(as.integer(windows)))
  annual_period <- as.integer(annual_period)

  # HELPER FUNCTIONS ---------------------------------------------------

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
    dplyr::if_else(
      is.finite(x) & is.finite(y) & y > 0,
      x / y,
      NA_real_
    )
  }

  period_mean <- function(x, window, offset = 0L) {
    n <- length(x)

    if (n < window + offset) {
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

  # PREPARE DATA -------------------------------------------------------

  data <- data |>
    dplyr::ungroup() |>
    dplyr::arrange(keyword, date)

  if (exclude_last && nrow(data) > 0L) {
    last_date <- max(data$date)

    data <- data |>
      dplyr::filter(date < last_date)
  }

  if (nrow(data) == 0L) {
    stop("No observations available to summarize.", call. = FALSE)
  }

  # Ensure all keywords use the same observation grid
  all_dates <- expected_timestamps(data)

  data <- data |>
    tidyr::complete(
      keyword,
      date = all_dates
    ) |>
    dplyr::arrange(keyword, date)

  n_keywords <- dplyr::n_distinct(data$keyword)

  # CALCULATE COMPETITIVE SHARE ----------------------------------------

  data <- data |>
    dplyr::group_by(date) |>
    dplyr::mutate(
      total_interest = if (
        dplyr::n() == n_keywords &&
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

  # DESCRIPTIVE SUMMARY ------------------------------------------------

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
        as.numeric(.data[[value]] == 0)
      ),

      .groups = "drop"
    ) |>
    dplyr::mutate(
      cv_interest = safe_ratio(
        sd_interest,
        mean_interest
      )
    )

  # ROLLING PERFORMANCE ------------------------------------------------

  for (w in windows) {
    rolling <- data |>
      dplyr::group_by(keyword) |>
      dplyr::summarise(
        # Search interest
        recent_mean = period_mean(
          .data[[value]],
          window = w
        ),

        previous_mean = period_mean(
          .data[[value]],
          window = w,
          offset = w
        ),

        year_ago_mean = period_mean(
          .data[[value]],
          window = w,
          offset = annual_period
        ),

        # Share of search
        recent_share = period_mean(
          summary_share,
          window = w
        ),

        previous_share = period_mean(
          summary_share,
          window = w,
          offset = w
        ),

        year_ago_share = period_mean(
          summary_share,
          window = w,
          offset = annual_period
        ),

        .groups = "drop"
      ) |>
      dplyr::mutate(
        # Relative changes in search interest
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

        # Absolute changes in share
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

  # BASELINE PERFORMANCE -----------------------------------------------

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

  # DATA QUALITY -------------------------------------------------------

  if ("hits_status" %in% names(data)) {
    quality <- data |>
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

  if (all(c("hits", "hits_status", "query") %in% names(data))) {
    quality <- data |>
      dplyr::filter(!is.na(query)) |>
      assess_quality() |>
      dplyr::select(
        keyword,
        query,
        n_distinct_hits,
        relative_quantization_rmse,
        quality,
        needs_refinement
      )

    result <- result |>
      dplyr::left_join(
        quality,
        by = "keyword",
        relationship = "one-to-one"
      )
  }

  # RETURN RESULTS -----------------------------------------------------

  result |>
    dplyr::arrange(dplyr::desc(mean_interest))
}
