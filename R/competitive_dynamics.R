competitive_dynamics <- function(
  data,
  value = "hits_calibrated",
  keywords = NULL,
  windows = NULL,
  annual_period = NULL,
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

  data <- data |>
    dplyr::ungroup()

  if (!is.null(keywords)) {
    data <- data |>
      dplyr::filter(keyword %in% keywords)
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

  keywords <- sort(unique(data$keyword))

  n_keywords <- length(keywords)

  if (n_keywords < 3L) {
    stop(
      "Competitive dynamics requires at least three keywords.",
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

  if (
    !is.numeric(annual_period) ||
      length(annual_period) != 1L ||
      !is.finite(annual_period) ||
      annual_period < 1 ||
      annual_period != floor(annual_period)
  ) {
    stop(
      "annual_period must be a positive integer.",
      call. = FALSE
    )
  }

  windows <- sort(unique(as.integer(windows)))

  annual_period <- as.integer(annual_period)

  # CONSTRUCT OBSERVATION GRID -----------------------------------------

  all_dates <- expected_timestamps(
    data,
    info = frequency_info
  )

  if (exclude_last) {
    all_dates <- all_dates[-length(all_dates)]

    data <- data |>
      dplyr::filter(date %in% all_dates)
  }

  if (length(all_dates) < 3L) {
    stop(
      "At least three observation periods are required.",
      call. = FALSE
    )
  }

  competitive_data <- tidyr::expand_grid(
    keyword = keywords,
    date = all_dates
  ) |>
    dplyr::left_join(
      data |>
        dplyr::select(
          keyword,
          date,
          observed = dplyr::all_of(value)
        ),
      by = c("keyword", "date"),
      relationship = "one-to-one"
    ) |>
    dplyr::arrange(keyword, date)

  # IDENTIFY COMMON COMPLETE OBSERVATIONS ------------------------------

  competitive_data <- competitive_data |>
    dplyr::group_by(date) |>
    dplyr::mutate(
      complete_date = all(is.finite(observed))
    ) |>
    dplyr::ungroup()

  n_complete <- competitive_data |>
    dplyr::filter(complete_date) |>
    dplyr::distinct(date) |>
    nrow()

  if (n_complete < 3L) {
    stop(
      "At least three common complete observations are required.",
      call. = FALSE
    )
  }

  # STANDARDIZE KEYWORD INTEREST ---------------------------------------

  scaling <- competitive_data |>
    dplyr::filter(complete_date) |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      mean_interest = mean(observed),
      sd_interest = stats::sd(observed),
      .groups = "drop"
    )

  invalid_keywords <- scaling |>
    dplyr::filter(
      !is.finite(sd_interest) |
        sd_interest <= 0
    ) |>
    dplyr::pull(keyword)

  if (length(invalid_keywords) > 0L) {
    stop(
      "Cannot standardize constant or invalid series: ",
      paste(invalid_keywords, collapse = ", "),
      call. = FALSE
    )
  }

  competitive_data <- competitive_data |>
    dplyr::left_join(
      scaling,
      by = "keyword",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      standardized = (observed - mean_interest) / sd_interest
    )

  # CONSTRUCT LEAVE-ONE-OUT BENCHMARK -----------------------------------

  competitive_data <- competitive_data |>
    dplyr::group_by(date) |>
    dplyr::mutate(
      competitive_benchmark = if (all(complete_date)) {
        (sum(standardized) - standardized) / (n_keywords - 1L)
      } else {
        NA_real_
      }
    ) |>
    dplyr::ungroup()

  # ESTIMATE COMPETITIVE MODELS ----------------------------------------

  competitive_data <- competitive_data |>
    dplyr::group_by(keyword) |>
    dplyr::group_modify(function(.x, .y) {
      valid <- is.finite(.x$standardized) &
        is.finite(.x$competitive_benchmark)

      model_data <- .x[valid, ]

      n_model <- nrow(model_data)

      benchmark_sd <- stats::sd(
        model_data$competitive_benchmark
      )

      valid_model <- n_model >= 3L &&
        is.finite(benchmark_sd) &&
        benchmark_sd > 0

      if (!valid_model) {
        return(
          .x |>
            dplyr::mutate(
              competitive_alpha = NA_real_,
              competitive_beta = NA_real_,
              competitive_correlation = NA_real_,
              r_squared = NA_real_,
              residual_sd = NA_real_,
              n_model = n_model,
              fitted_standardized = NA_real_,
              residual = NA_real_,
              fitted_interest = NA_real_,
              residual_interest = NA_real_
            )
        )
      }

      model <- stats::lm(
        standardized ~ competitive_benchmark,
        data = model_data
      )

      coefficients <- stats::coef(model)

      alpha <- unname(coefficients[1L])

      beta <- unname(coefficients[2L])

      correlation <- stats::cor(
        model_data$standardized,
        model_data$competitive_benchmark
      )

      r_squared <- summary(model)$r.squared

      residual_sd <- stats::sd(
        stats::residuals(model)
      )

      .x |>
        dplyr::mutate(
          competitive_alpha = alpha,

          competitive_beta = beta,

          competitive_correlation = correlation,

          r_squared = .env$r_squared,

          residual_sd = .env$residual_sd,

          n_model = .env$n_model,

          fitted_standardized = alpha + beta * competitive_benchmark,

          residual = standardized - fitted_standardized,

          fitted_interest = mean_interest +
            fitted_standardized * sd_interest,

          residual_interest = observed - fitted_interest
        )
    }) |>
    dplyr::ungroup() |>
    dplyr::arrange(keyword, date)

  # HELPER FUNCTIONS ---------------------------------------------------

  period_mean <- function(x, window, offset = 0L) {
    end <- length(x) - offset

    start <- end - window + 1L

    if (start < 1L || end < 1L) {
      return(NA_real_)
    }

    values <- x[seq.int(start, end)]

    if (any(!is.finite(values))) {
      return(NA_real_)
    }

    mean(values)
  }

  # SUMMARISE COMPETITIVE PERFORMANCE ----------------------------------

  competitive_summary <- competitive_data |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      start_date = min(date),

      end_date = max(date),

      n_periods = dplyr::n(),

      n_observed = sum(is.finite(observed)),

      n_residuals = sum(is.finite(residual)),

      latest_residual = dplyr::last(residual),

      latest_residual_interest = dplyr::last(residual_interest),

      competitive_alpha = dplyr::first(competitive_alpha),

      competitive_beta = dplyr::first(competitive_beta),

      competitive_correlation = dplyr::first(competitive_correlation),

      r_squared = dplyr::first(r_squared),

      residual_sd = dplyr::first(residual_sd),

      n_model = dplyr::first(n_model),

      .groups = "drop"
    )

  # CALCULATE RESIDUAL MOMENTUM -----------------------------------------

  for (w in windows) {
    window_summary <- competitive_data |>
      dplyr::group_by(keyword) |>
      dplyr::summarise(
        recent_residual = period_mean(
          residual,
          window = w
        ),

        previous_residual = period_mean(
          residual,
          window = w,
          offset = w
        ),

        year_ago_residual = period_mean(
          residual,
          window = w,
          offset = annual_period
        ),

        .groups = "drop"
      ) |>
      dplyr::mutate(
        residual_momentum = recent_residual - previous_residual,

        residual_yoy = recent_residual - year_ago_residual
      ) |>
      dplyr::select(
        keyword,
        recent_residual,
        residual_momentum,
        residual_yoy
      ) |>
      dplyr::rename_with(
        ~ paste0(.x, "_", w),
        -keyword
      )

    competitive_summary <- competitive_summary |>
      dplyr::left_join(
        window_summary,
        by = "keyword",
        relationship = "one-to-one"
      )
  }

  competitive_summary <- competitive_summary |>
    dplyr::arrange(
      dplyr::desc(competitive_correlation)
    )

  # CALCULATE CORRELATION MATRIX ---------------------------------------

  correlation_data <- competitive_data |>
    dplyr::filter(complete_date) |>
    dplyr::select(
      date,
      keyword,
      standardized
    ) |>
    tidyr::pivot_wider(
      names_from = keyword,
      values_from = standardized
    ) |>
    dplyr::arrange(date) |>
    dplyr::select(dplyr::all_of(keywords))

  correlations <- stats::cor(
    as.matrix(correlation_data)
  )

  # CONFIGURATION ------------------------------------------------------

  config <- list(
    value = value,

    keywords = keywords,

    n_keywords = n_keywords,

    frequency = frequency_info$frequency,

    interval_seconds = frequency_info$interval_seconds,

    windows = windows,

    annual_period = annual_period,

    exclude_last = exclude_last,

    start_date = min(all_dates),

    end_date = max(all_dates),

    n_periods = length(all_dates),

    n_complete = n_complete,

    coverage = n_complete / length(all_dates),

    benchmark_method = "leave_one_out_mean",

    standardization = "z_score"
  )

  # FINAL OUTPUT -------------------------------------------------------

  list(
    summary = competitive_summary,
    data = competitive_data,
    correlations = correlations,
    config = config
  )
}
