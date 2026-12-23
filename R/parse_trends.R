parse_trends <- function(data, below_one = 0.5) {
  data |>
    dplyr::mutate(
      hits_raw = as.character(hits),

      hits_status = dplyr::case_when(
        is.na(hits_raw) ~ "missing",
        hits_raw == "<1" ~ "censored",
        hits_raw == "0" ~ "reported_zero",
        TRUE ~ "observed"
      ),

      hits = as.numeric(
        dplyr::if_else(
          hits_raw == "<1",
          as.character(below_one),
          hits_raw
        )
      )
    ) |>
    dplyr::relocate(hits_raw, hits_status, .after = hits)
}
