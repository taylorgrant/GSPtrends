seasonal_summary <- function(data) {
  # VALIDATE INPUTS ----------------------------------------------------

  required_cols <- c(
    "keyword",
    "period",
    "n",
    "seasonal_effect",
    "relative_effect",
    "seasonal_index",
    "frequency",
    "method"
  )

  if (!all(required_cols %in% names(data))) {
    stop(
      "Missing required columns: ",
      paste(setdiff(required_cols, names(data)), collapse = ", "),
      call. = FALSE
    )
  }

  if (!"period_label" %in% names(data)) {
    data$period_label <- as.character(data$period)
  }

  # SUMMARISE SEASONAL PROFILES ----------------------------------------

  data |>
    dplyr::ungroup() |>
    dplyr::arrange(keyword, period) |>
    dplyr::group_by(keyword, frequency, method) |>
    dplyr::group_modify(function(.x, .y) {
      valid <- .x |>
        dplyr::filter(
          is.finite(relative_effect)
        )

      if (nrow(valid) == 0L) {
        return(
          tibble::tibble(
            peak_period = NA_real_,
            peak_label = NA_character_,
            peak_effect = NA_real_,
            peak_index = NA_real_,
            trough_period = NA_real_,
            trough_label = NA_character_,
            trough_effect = NA_real_,
            trough_index = NA_real_,
            amplitude = NA_real_,
            seasonal_sd = NA_real_,
            mean_abs_effect = NA_real_,
            n_periods = 0L,
            min_n = NA_real_,
            median_n = NA_real_,
            max_n = NA_real_
          )
        )
      }

      peak <- which.max(valid$relative_effect)

      trough <- which.min(valid$relative_effect)

      tibble::tibble(
        peak_period = valid$period[peak],

        peak_label = valid$period_label[peak],

        peak_effect = valid$relative_effect[peak],

        peak_index = valid$seasonal_index[peak],

        trough_period = valid$period[trough],

        trough_label = valid$period_label[trough],

        trough_effect = valid$relative_effect[trough],

        trough_index = valid$seasonal_index[trough],

        amplitude = max(valid$relative_effect) -
          min(valid$relative_effect),

        seasonal_sd = stats::sd(
          valid$relative_effect
        ),

        mean_abs_effect = mean(
          abs(valid$relative_effect)
        ),

        n_periods = nrow(valid),

        min_n = min(valid$n),

        median_n = stats::median(valid$n),

        max_n = max(valid$n)
      )
    }) |>
    dplyr::ungroup() |>
    dplyr::arrange(
      dplyr::desc(amplitude)
    )
}

#
hourly_profile <- hourly_decomposed |>
  seasonal_profile()
