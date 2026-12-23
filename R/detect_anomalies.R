detect_anomalies <- function(
  data,
  threshold = 3.5
) {
  required_cols <- c(
    "date",
    "keyword",
    "observed",
    "trend",
    "seasonal",
    "remainder"
  )

  if (!all(required_cols %in% names(data))) {
    stop(
      "Missing required decomposition columns.",
      call. = FALSE
    )
  }

  if (
    length(threshold) != 1L ||
      !is.finite(threshold) ||
      threshold <= 0
  ) {
    stop(
      "Threshold must be a positive number.",
      call. = FALSE
    )
  }

  data |>
    dplyr::arrange(keyword, date) |>
    dplyr::group_by(keyword) |>
    dplyr::mutate(
      expected = trend + seasonal,

      remainder_median = stats::median(
        remainder,
        na.rm = TRUE
      ),

      remainder_mad = stats::mad(
        remainder,
        na.rm = TRUE
      ),

      anomaly_score = dplyr::if_else(
        remainder_mad > 0,
        (remainder - remainder_median) / remainder_mad,
        NA_real_
      ),

      anomaly = abs(anomaly_score) >= threshold,

      anomaly_direction = dplyr::case_when(
        anomaly_score >= threshold ~ "positive",
        anomaly_score <= -threshold ~ "negative",
        is.na(anomaly_score) ~ NA_character_,
        TRUE ~ "none"
      ),

      relative_deviation = dplyr::if_else(
        expected > 0,
        observed / expected - 1,
        NA_real_
      )
    ) |>
    dplyr::ungroup()
}
