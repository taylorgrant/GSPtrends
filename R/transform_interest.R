transform_interest <- function(
  data,
  value = "hits_calibrated",
  method = c("zscore", "robust_zscore", "index"),
  baseline = NULL
) {
  method <- match.arg(method)

  # Validate inputs
  required_cols <- c("date", "keyword", value)

  if (!all(required_cols %in% names(data))) {
    stop("Missing required columns.", call. = FALSE)
  }

  if (!is.numeric(data[[value]])) {
    stop("The value column must be numeric.", call. = FALSE)
  }

  # Calculate reference statistics by keyword
  reference <- data |>
    filter_baseline(baseline)

  reference <- reference |>
    dplyr::filter(is.finite(.data[[value]])) |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      baseline_n = dplyr::n(),
      baseline_start = min(date),
      baseline_end = max(date),

      baseline_center = switch(
        method,
        zscore = mean(.data[[value]]),
        robust_zscore = stats::median(.data[[value]]),
        index = mean(.data[[value]])
      ),

      baseline_scale = switch(
        method,
        zscore = stats::sd(.data[[value]]),
        robust_zscore = stats::mad(.data[[value]]),
        index = baseline_center
      ),

      .groups = "drop"
    )

  # Apply transformation
  result <- data |>
    dplyr::left_join(
      reference,
      by = "keyword",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      transformation_valid = !is.na(baseline_n) &
        is.finite(baseline_scale) &
        baseline_scale > 0 &
        is.finite(baseline_center),

      hits_transformed = dplyr::if_else(
        transformation_valid & is.finite(.data[[value]]),

        switch(
          method,

          zscore = (.data[[value]] - baseline_center) /
            baseline_scale,

          robust_zscore = (.data[[value]] - baseline_center) /
            baseline_scale,

          index = 100 * .data[[value]] / baseline_scale
        ),

        NA_real_
      ),

      transformation = method
    )

  # Flag keywords that could not be transformed
  invalid_keywords <- result |>
    dplyr::filter(!transformation_valid) |>
    dplyr::distinct(keyword) |>
    dplyr::pull(keyword)

  if (length(invalid_keywords) > 0L) {
    warning(
      "Transformation unavailable for: ",
      paste(invalid_keywords, collapse = ", "),
      call. = FALSE
    )
  }

  result |>
    dplyr::arrange(keyword, date)
}
