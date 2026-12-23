momentum_summary <- function(
  data,
  windows = NULL,
  annual_period = NULL,
  exclude_last = FALSE
) {
  # VALIDATE INPUTS ----------------------------------------------------

  required_cols <- c(
    "date",
    "keyword",
    "observed",
    "seasonally_adjusted",
    "trend"
  )

  if (!all(required_cols %in% names(data))) {
    stop(
      "Missing required columns: ",
      paste(setdiff(required_cols, names(data)), collapse = ", "),
      call. = FALSE
    )
  }

  # IDENTIFY TEMPORAL RESOLUTION ---------------------------------------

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
      any(windows < 1) ||
      any(windows != floor(windows))
  ) {
    stop(
      "windows must contain positive integers.",
      call. = FALSE
    )
  }

  windows <- sort(unique(as.integer(windows)))

  # OBSERVED MOMENTUM --------------------------------------------------

  observed_summary <- data |>
    query_summary(
      value = "observed",
      windows = windows,
      annual_period = annual_period,
      exclude_last = exclude_last
    ) |>
    dplyr::select(
      keyword,
      start_date,
      end_date,
      dplyr::starts_with("period_change_"),
      dplyr::starts_with("yoy_change_"),
      dplyr::starts_with("recent_share_")
    ) |>
    dplyr::rename_with(
      ~ sub(
        "^period_change_",
        "observed_momentum_",
        .x
      ),
      dplyr::starts_with("period_change_")
    ) |>
    dplyr::rename_with(
      ~ sub(
        "^yoy_change_",
        "observed_yoy_",
        .x
      ),
      dplyr::starts_with("yoy_change_")
    )

  # SEASONALLY ADJUSTED MOMENTUM ---------------------------------------

  adjusted_summary <- data |>
    query_summary(
      value = "seasonally_adjusted",
      windows = windows,
      annual_period = annual_period,
      exclude_last = exclude_last
    ) |>
    dplyr::select(
      keyword,
      dplyr::starts_with("period_change_"),
      dplyr::starts_with("yoy_change_")
    ) |>
    dplyr::rename_with(
      ~ sub(
        "^period_change_",
        "adjusted_momentum_",
        .x
      ),
      dplyr::starts_with("period_change_")
    ) |>
    dplyr::rename_with(
      ~ sub(
        "^yoy_change_",
        "adjusted_yoy_",
        .x
      ),
      dplyr::starts_with("yoy_change_")
    )

  # UNDERLYING TREND MOMENTUM ------------------------------------------

  trend_summary <- data |>
    query_summary(
      value = "trend",
      windows = windows,
      annual_period = annual_period,
      exclude_last = exclude_last
    ) |>
    dplyr::select(
      keyword,
      dplyr::starts_with("period_change_"),
      dplyr::starts_with("yoy_change_")
    ) |>
    dplyr::rename_with(
      ~ sub(
        "^period_change_",
        "trend_momentum_",
        .x
      ),
      dplyr::starts_with("period_change_")
    ) |>
    dplyr::rename_with(
      ~ sub(
        "^yoy_change_",
        "trend_yoy_",
        .x
      ),
      dplyr::starts_with("yoy_change_")
    )

  # COMBINE SUMMARIES --------------------------------------------------

  result <- observed_summary |>
    dplyr::left_join(
      adjusted_summary,
      by = "keyword",
      relationship = "one-to-one"
    ) |>
    dplyr::left_join(
      trend_summary,
      by = "keyword",
      relationship = "one-to-one"
    )

  # ORGANISE OUTPUT BY WINDOW -----------------------------------------

  metric_prefixes <- c(
    "observed_momentum_",
    "adjusted_momentum_",
    "trend_momentum_",
    "observed_yoy_",
    "adjusted_yoy_",
    "trend_yoy_",
    "recent_share_"
  )

  metric_cols <- unlist(
    lapply(
      windows,
      function(w) paste0(metric_prefixes, w)
    ),
    use.names = FALSE
  )

  result |>
    dplyr::select(
      keyword,
      start_date,
      end_date,
      dplyr::all_of(metric_cols)
    )
}
