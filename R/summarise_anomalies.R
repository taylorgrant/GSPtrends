summarise_anomalies <- function(data) {
  # VALIDATE INPUTS ----------------------------------------------------

  required_cols <- c(
    "date",
    "keyword",
    "observed",
    "expected",
    "remainder",
    "anomaly_score",
    "anomaly",
    "anomaly_direction",
    "relative_deviation"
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

  # IDENTIFY TEMPORAL RESOLUTION ---------------------------------------

  frequency_info <- infer_frequency(data)

  if (!frequency_info$aligned) {
    stop(
      "Timestamps do not align to a regular observation grid.",
      call. = FALSE
    )
  }

  all_dates <- expected_timestamps(
    data,
    info = frequency_info
  )

  # IDENTIFY CONTIGUOUS EPISODES ---------------------------------------

  episodes <- data |>
    dplyr::ungroup() |>
    dplyr::arrange(keyword, date) |>
    dplyr::mutate(
      period_id = match(date, all_dates),

      is_anomaly = dplyr::coalesce(anomaly, FALSE) &
        anomaly_direction %in% c("positive", "negative")
    ) |>
    dplyr::group_by(keyword) |>
    dplyr::mutate(
      new_episode = is_anomaly &
        (!dplyr::lag(is_anomaly, default = FALSE) |

          dplyr::coalesce(
            anomaly_direction != dplyr::lag(anomaly_direction),
            TRUE
          ) |

          dplyr::coalesce(
            period_id - dplyr::lag(period_id) != 1L,
            TRUE
          )),

      episode_id = cumsum(new_episode)
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(is_anomaly)

  # HELPER FUNCTIONS ---------------------------------------------------

  safe_mean <- function(x) {
    x <- x[is.finite(x)]

    if (length(x) == 0L) {
      NA_real_
    } else {
      mean(x)
    }
  }

  safe_sum <- function(x) {
    if (length(x) == 0L || any(!is.finite(x))) {
      NA_real_
    } else {
      sum(x)
    }
  }

  safe_ratio <- function(numerator, denominator) {
    if (
      !is.finite(numerator) ||
        !is.finite(denominator) ||
        denominator <= 0
    ) {
      return(NA_real_)
    }

    numerator / denominator
  }

  # SUMMARISE EPISODES -------------------------------------------------

  result <- episodes |>
    dplyr::group_by(
      keyword,
      episode_id,
      anomaly_direction
    ) |>
    dplyr::summarise(
      start_date = min(date),

      end_date = max(date),

      duration = dplyr::n(),

      peak_date = date[
        which.max(abs(anomaly_score))
      ],

      peak_score = anomaly_score[
        which.max(abs(anomaly_score))
      ],

      mean_observed = safe_mean(observed),

      mean_expected = safe_mean(expected),

      mean_deviation = safe_mean(relative_deviation),

      cumulative_observed = safe_sum(observed),

      cumulative_expected = safe_sum(expected),

      cumulative_excess = safe_sum(remainder),

      relative_excess = safe_ratio(
        cumulative_excess,
        cumulative_expected
      ),

      .groups = "drop"
    )

  # ADD TEMPORAL METADATA ----------------------------------------------

  result <- result |>
    dplyr::mutate(
      frequency = frequency_info$frequency,

      interval_seconds = frequency_info$interval_seconds,

      duration_seconds = duration * interval_seconds,

      duration_minutes = duration_seconds / 60,

      duration_hours = duration_seconds / 3600,

      duration_days = duration_seconds / 86400
    )

  # FINAL OUTPUT -------------------------------------------------------

  result |>
    dplyr::select(
      keyword,
      episode_id,
      anomaly_direction,
      start_date,
      end_date,
      duration,
      peak_date,
      peak_score,
      mean_observed,
      mean_expected,
      mean_deviation,
      cumulative_observed,
      cumulative_expected,
      cumulative_excess,
      relative_excess,
      frequency,
      interval_seconds,
      duration_seconds,
      duration_minutes,
      duration_hours,
      duration_days
    ) |>
    dplyr::arrange(keyword, start_date)
}
