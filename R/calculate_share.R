calculate_share <- function(data) {
  required_cols <- c("date", "keyword", "hits_calibrated")

  if (!all(required_cols %in% names(data))) {
    stop(
      "Data must contain date, keyword, and hits_calibrated.",
      call. = FALSE
    )
  }

  if (anyDuplicated(data[c("date", "keyword")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per date.",
      call. = FALSE
    )
  }

  data |>
    dplyr::group_by(date) |>
    dplyr::mutate(
      total_hits = sum(hits_calibrated),
      share = dplyr::if_else(
        total_hits > 0,
        hits_calibrated / total_hits,
        NA_real_
      )
    ) |>
    dplyr::ungroup()
}
