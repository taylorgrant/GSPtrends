assess_quality <- function(
  data,
  target_error = 0.05,
  max_pct_zero = 0.05,
  max_pct_censored = 0.05,
  max_pct_missing = 0.05
) {
  data |>
    dplyr::group_by(query, keyword) |>
    dplyr::summarise(
      n = dplyr::n(),

      mean_hits = mean(hits, na.rm = TRUE),

      max_hits = if (all(is.na(hits))) {
        NA_real_
      } else {
        max(hits, na.rm = TRUE)
      },

      n_distinct_hits = dplyr::n_distinct(
        hits,
        na.rm = TRUE
      ),

      pct_zero = mean(
        hits_status == "reported_zero",
        na.rm = TRUE
      ),

      pct_censored = mean(
        hits_status == "censored",
        na.rm = TRUE
      ),

      pct_missing = mean(is.na(hits)),

      .groups = "drop"
    ) |>
    dplyr::mutate(
      relative_quantization_rmse = dplyr::if_else(
        is.finite(mean_hits) & mean_hits > 0,
        1 / (sqrt(12) * mean_hits),
        Inf
      ),

      quality = dplyr::case_when(
        pct_missing == 1 ~ "unavailable",
        max_hits == 0 ~ "unresolved",
        pct_missing > max_pct_missing ~ "incomplete",
        pct_zero > max_pct_zero ~ "low_resolution",
        pct_censored > max_pct_censored ~ "low_resolution",
        relative_quantization_rmse > target_error ~ "low_resolution",
        TRUE ~ "adequate"
      ),

      needs_refinement = quality != "adequate"
    ) |>
    dplyr::arrange(mean_hits)
}
