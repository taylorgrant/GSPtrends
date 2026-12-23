smooth_interest <- function(
  data,
  value = "hits_calibrated",
  window = 13L,
  align = c("right", "center", "left"),
  complete = TRUE,
  na.rm = FALSE
) {
  align <- match.arg(align)

  # Validate inputs
  required_cols <- c("date", "keyword", value)

  if (!all(required_cols %in% names(data))) {
    stop("Missing required columns.", call. = FALSE)
  }

  if (!is.numeric(data[[value]])) {
    stop("The value column must be numeric.", call. = FALSE)
  }

  if (
    length(window) != 1L ||
      !is.numeric(window) ||
      !is.finite(window) ||
      window < 1 ||
      window != floor(window)
  ) {
    stop("window must be a positive integer.", call. = FALSE)
  }

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per date.",
      call. = FALSE
    )
  }

  if (anyNA(data$date)) {
    stop("Dates cannot be missing.", call. = FALSE)
  }

  window <- as.integer(window)

  # Validate temporal regularity
  frequency_info <- infer_frequency(data)

  if (!frequency_info$regular) {
    warning(
      paste(
        "Timestamps are irregular.",
        "Smoothing windows represent observations,",
        "not fixed elapsed time."
      ),
      call. = FALSE
    )
  }

  # Determine window alignment
  before <- switch(
    align,
    right = window - 1L,
    center = floor((window - 1L) / 2L),
    left = 0L
  )

  after <- window - 1L - before

  # Rolling mean
  rolling_mean <- function(x) {
    if (na.rm && all(is.na(x))) {
      return(NA_real_)
    }

    mean(x, na.rm = na.rm)
  }

  # Calculate moving averages by keyword
  data |>
    dplyr::ungroup() |>
    dplyr::arrange(keyword, date) |>
    dplyr::group_by(keyword) |>
    dplyr::mutate(
      hits_smoothed = slider::slide_dbl(
        .data[[value]],
        .f = rolling_mean,
        .before = before,
        .after = after,
        .complete = complete
      ),

      smoothing_window = window,
      smoothing_alignment = align,
      smoothing_value = value
    ) |>
    dplyr::ungroup()
}
