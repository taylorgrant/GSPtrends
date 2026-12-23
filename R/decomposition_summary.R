decomposition_summary <- function(
  data,
  horizons = NULL
) {
  # VALIDATE INPUTS ----------------------------------------------------

  required_cols <- c(
    "date",
    "keyword",
    "trend",
    "seasonal",
    "remainder"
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

  if (!frequency_info$regular) {
    stop(
      "Decomposition summaries require regular timestamps.",
      call. = FALSE
    )
  }

  if (is.null(horizons)) {
    horizons <- default_windows(frequency_info)
  }

  if (
    !is.numeric(horizons) ||
      length(horizons) == 0L ||
      any(!is.finite(horizons)) ||
      any(horizons < 1) ||
      any(horizons != floor(horizons))
  ) {
    stop(
      "horizons must contain positive integers.",
      call. = FALSE
    )
  }

  horizons <- sort(unique(as.integer(horizons)))

  # HELPER FUNCTIONS ---------------------------------------------------

  safe_growth <- function(current, previous) {
    if (
      !is.finite(current) ||
        !is.finite(previous) ||
        previous <= 0
    ) {
      return(NA_real_)
    }

    current / previous - 1
  }

  component_strength <- function(remainder, component) {
    if (
      any(!is.finite(remainder)) ||
        any(!is.finite(component))
    ) {
      return(NA_real_)
    }

    denominator <- stats::var(component + remainder)

    if (!is.finite(denominator) || denominator <= 0) {
      return(NA_real_)
    }

    max(
      0,
      1 - stats::var(remainder) / denominator
    )
  }

  trend_momentum <- function(x, horizon) {
    n <- length(x)

    if (n <= horizon) {
      return(NA_real_)
    }

    safe_growth(
      current = x[n],
      previous = x[n - horizon]
    )
  }

  # SUMMARISE DECOMPOSITION --------------------------------------------

  result <- data |>
    dplyr::ungroup() |>
    dplyr::arrange(keyword, date) |>
    dplyr::group_by(keyword) |>
    dplyr::group_modify(function(.x, .y) {
      if (
        nrow(.x) != frequency_info$n_observations ||
          any(!is.finite(.x$trend)) ||
          any(!is.finite(.x$seasonal)) ||
          any(!is.finite(.x$remainder))
      ) {
        stop(
          "Incomplete decomposition for keyword: ",
          .y$keyword,
          call. = FALSE
        )
      }

      summary <- tibble::tibble(
        trend_strength = component_strength(
          .x$remainder,
          .x$trend
        ),

        seasonal_strength = component_strength(
          .x$remainder,
          .x$seasonal
        ),

        trend_change = safe_growth(
          dplyr::last(.x$trend),
          dplyr::first(.x$trend)
        )
      )

      for (h in horizons) {
        summary[[paste0("momentum_", h)]] <-
          trend_momentum(.x$trend, h)
      }

      summary
    }) |>
    dplyr::ungroup()

  result
}
