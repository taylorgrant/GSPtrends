consolidate_trends <- function(
  data,
  target_error = 0.05,
  max_pct_zero = 0.05,
  max_pct_censored = 0.05,
  max_pct_missing = 0.05
) {
  quality <- assess_quality(
    data,
    target_error = target_error,
    max_pct_zero = max_pct_zero,
    max_pct_censored = max_pct_censored,
    max_pct_missing = max_pct_missing
  )

  # Extract query-level scaling factors
  scales <- data |>
    dplyr::distinct(query, scale)

  # Rank available sources for each keyword
  sources <- quality |>
    dplyr::left_join(
      scales,
      by = "query",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      quantization_step = scale,
      max_rounding_error = scale / 2
    ) |>
    dplyr::group_by(keyword) |>
    dplyr::arrange(
      quality == "unavailable",
      needs_refinement,
      pct_missing > max_pct_missing,
      scale,
      pct_missing,
      query,
      .by_group = TRUE
    ) |>
    dplyr::mutate(
      source_rank = dplyr::row_number(),
      selected = source_rank == 1L
    ) |>
    dplyr::ungroup()

  # Identify preferred sources
  preferred <- sources |>
    dplyr::filter(selected)

  # Retain the selected time series
  consolidated <- data |>
    dplyr::semi_join(
      preferred,
      by = c("keyword", "query")
    ) |>
    dplyr::arrange(keyword, date)

  list(
    data = consolidated,
    sources = sources,
    preferred = preferred
  )
}
