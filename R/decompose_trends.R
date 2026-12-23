decompose_trends <- function(
  data,
  value = "hits_calibrated",
  seasonal_period = NULL,
  s.window = "periodic",
  t.window = NULL,
  robust = TRUE,
  exclude_last = TRUE
) {
  # VALIDATE INPUTS ----------------------------------------------------

  required_cols <- c("date", "keyword", value)

  if (!all(required_cols %in% names(data))) {
    stop(
      "Missing required columns: ",
      paste(setdiff(required_cols, names(data)), collapse = ", "),
      call. = FALSE
    )
  }

  if (!is.numeric(data[[value]])) {
    stop("The value column must be numeric.", call. = FALSE)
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

  if (is.null(seasonal_period)) {
    seasonal_period <- frequency_info$seasonal_period
  }

  if (
    !is.numeric(seasonal_period) ||
      length(seasonal_period) != 1L ||
      !is.finite(seasonal_period) ||
      seasonal_period < 2 ||
      seasonal_period != floor(seasonal_period)
  ) {
    stop(
      "seasonal_period must be an integer greater than one.",
      call. = FALSE
    )
  }

  seasonal_period <- as.integer(seasonal_period)

  # PREPARE DATA -------------------------------------------------------

  data <- data |>
    dplyr::ungroup() |>
    dplyr::arrange(keyword, date)

  if (exclude_last) {
    last_date <- max(data$date)

    data <- data |>
      dplyr::filter(date < last_date)
  }

  if (nrow(data) == 0L) {
    stop(
      "No observations remain after excluding the last timestamp.",
      call. = FALSE
    )
  }

  # COMPLETE TIMESTAMP GRID --------------------------------------------

  all_dates <- expected_timestamps(data)

  data <- data |>
    dplyr::select(
      keyword,
      date,
      observed = dplyr::all_of(value)
    ) |>
    tidyr::complete(
      keyword,
      date = all_dates
    ) |>
    dplyr::arrange(keyword, date)

  # VALIDATE INDIVIDUAL SERIES -----------------------------------------

  validation <- data |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      n_observations = dplyr::n(),
      n_missing = sum(!is.finite(observed)),
      seasonal_cycles = n_observations / seasonal_period,
      sufficient_history = n_observations > 2 * seasonal_period,
      .groups = "drop"
    )

  invalid <- validation |>
    dplyr::filter(
      n_missing > 0L | !sufficient_history
    )

  if (nrow(invalid) > 0L) {
    details <- paste0(
      invalid$keyword,
      ": ",
      invalid$n_observations,
      " observations, ",
      invalid$n_missing,
      " missing, ",
      round(invalid$seasonal_cycles, 2),
      " seasonal cycles"
    )

    stop(
      paste0(
        "STL requires complete observations and more than ",
        2 * seasonal_period,
        " observations for seasonal_period = ",
        seasonal_period,
        ".\n",
        paste(details, collapse = "\n")
      ),
      call. = FALSE
    )
  }

  # DECOMPOSE INDIVIDUAL SERIES ----------------------------------------

  result <- data |>
    dplyr::group_by(keyword) |>
    dplyr::group_modify(function(.x, .y) {
      .x <- dplyr::arrange(.x, date)

      series <- stats::ts(
        .x$observed,
        frequency = seasonal_period
      )

      fit <- stats::stl(
        series,
        s.window = s.window,
        t.window = t.window,
        robust = robust
      )

      components <- fit$time.series

      tibble::tibble(
        date = .x$date,
        observed = .x$observed,
        trend = as.numeric(components[, "trend"]),
        seasonal = as.numeric(components[, "seasonal"]),
        remainder = as.numeric(components[, "remainder"]),
        seasonally_adjusted = observed - seasonal
      )
    }) |>
    dplyr::ungroup()

  # FINAL OUTPUT -------------------------------------------------------

  result |>
    dplyr::mutate(
      frequency = frequency_info$frequency,
      seasonal_period = .env$seasonal_period
    ) |>
    dplyr::select(
      date,
      keyword,
      observed,
      trend,
      seasonal,
      remainder,
      seasonally_adjusted,
      frequency,
      seasonal_period
    ) |>
    dplyr::arrange(keyword, date)
}
