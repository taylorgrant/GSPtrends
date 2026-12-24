#' Smooth Search Interest Using a Moving Average
#'
#' Calculates an observation-based moving average independently
#' for each keyword.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   and the numeric column specified by `value`.
#' @param value Name of the numeric column to smooth.
#' @param window Positive integer specifying the number
#'   of observations in the moving average.
#' @param align Window alignment. One of `"right"` (trailing),
#'   `"center"` (centered), or `"left"` (leading).
#' @param complete Logical. If TRUE, requires a complete
#'   observation window. If FALSE, permits shorter windows
#'   at the boundaries of each series.
#' @param na.rm Logical. If TRUE, excludes missing values
#'   when calculating the moving average.
#'
#' @details
#' Moving averages are calculated independently by keyword
#' after sorting observations chronologically.
#'
#' Window lengths are expressed in observations, not elapsed
#' time. A warning is issued when timestamps are irregular
#' or individual keyword series contain internal gaps.
#'
#' Missing timestamps are not inserted or imputed.
#'
#' For centered windows with an even number of observations,
#' one additional observation is included after the current
#' timestamp rather than before it.
#'
#' The `complete` argument controls whether the required
#' number of observation positions is available. It does not
#' require all values within those positions to be non-missing.
#' Missing values are handled separately through `na.rm`.
#'
#' Windows containing only missing values return NA.
#'
#' Trailing moving averages use only current and previous
#' observations. Centered and leading moving averages may
#' incorporate future observations and are therefore not
#' appropriate for strictly prospective analysis.
#'
#' Existing smoothing columns are replaced when the function
#' is applied repeatedly.
#'
#' @return The input data, sorted by keyword and date,
#'   with additional columns:
#' \describe{
#'   \item{hits_smoothed}{Moving average of the specified
#'     numeric column.}
#'   \item{smoothing_window}{Window length in observations.}
#'   \item{smoothing_alignment}{Window alignment.}
#'   \item{smoothing_value}{Name of the smoothed column.}
#' }
#'
#' @examples
#' data <- data.frame(
#'   date = seq(
#'     as.Date("2024-01-01"),
#'     by = "week",
#'     length.out = 10
#'   ),
#'   keyword = "BMW",
#'   hits_calibrated = seq(40, 85, by = 5)
#' )
#'
#' smooth_interest(data, window = 4)
#'
#' @export
smooth_interest <- function(
  data,
  value = "hits_calibrated",
  window = 13L,
  align = c("right", "center", "left"),
  complete = TRUE,
  na.rm = FALSE
) {
  align <- match.arg(align)

  # VALIDATE INPUTS ---------------------------------------------------

  if (
    !is.character(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !nzchar(value)
  ) {
    stop(
      "value must be a non-empty column name.",
      call. = FALSE
    )
  }

  required_cols <- c("date", "keyword", value)

  if (
    !is.data.frame(data) ||
      !all(required_cols %in% names(data))
  ) {
    stop("Missing required columns.", call. = FALSE)
  }

  if (!is.numeric(data[[value]])) {
    stop("The value column must be numeric.", call. = FALSE)
  }

  if (any(is.infinite(data[[value]]))) {
    stop(
      "The value column cannot contain infinite values.",
      call. = FALSE
    )
  }

  if (
    length(window) != 1L ||
      !is.numeric(window) ||
      !is.finite(window) ||
      window < 1 ||
      window != floor(window) ||
      window > .Machine$integer.max
  ) {
    stop("window must be a positive integer.", call. = FALSE)
  }

  if (
    !is.logical(complete) ||
      length(complete) != 1L ||
      is.na(complete)
  ) {
    stop(
      "complete must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  if (
    !is.logical(na.rm) ||
      length(na.rm) != 1L ||
      is.na(na.rm)
  ) {
    stop(
      "na.rm must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  if (!inherits(data$date, c("Date", "POSIXct"))) {
    stop("date must be Date or POSIXct.", call. = FALSE)
  }

  if (
    anyNA(data$date) ||
      any(!is.finite(as.numeric(data$date))) ||
      anyNA(data$keyword)
  ) {
    stop(
      "Dates and keywords must be valid and non-missing.",
      call. = FALSE
    )
  }

  data <- dplyr::ungroup(data)

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per date.",
      call. = FALSE
    )
  }

  window <- as.integer(window)

  # VALIDATE TEMPORAL REGULARITY --------------------------------------

  data <- data |>
    dplyr::arrange(keyword, date)

  if (dplyr::n_distinct(data$date) >= 2L) {
    frequency_info <- infer_frequency(data)

    regular <- frequency_info$regular

    if (regular) {
      keyword_regularity <- data |>
        dplyr::group_by(keyword) |>
        dplyr::summarise(
          regular = {
            timestamps <- lubridate::with_tz(
              as.POSIXct(date, tz = "UTC"),
              tzone = "UTC"
            )

            if (.env$frequency_info$frequency == "monthly") {
              month_id <- lubridate::year(timestamps) *
                12L +
                lubridate::month(timestamps)

              all(diff(month_id) == 1L)
            } else {
              gaps <- as.numeric(
                diff(timestamps),
                units = "secs"
              )

              all(
                gaps == .env$frequency_info$interval_seconds
              )
            }
          },
          .groups = "drop"
        )

      regular <- all(keyword_regularity$regular)
    }

    if (!regular) {
      warning(
        paste(
          "Timestamps are irregular.",
          "Smoothing windows represent observations,",
          "not fixed elapsed time."
        ),
        call. = FALSE
      )
    }
  }

  # DETERMINE WINDOW ALIGNMENT ----------------------------------------

  before <- switch(
    align,
    right = window - 1L,
    center = (window - 1L) %/% 2L,
    left = 0L
  )

  after <- window - 1L - before

  # ROLLING MEAN ------------------------------------------------------

  rolling_mean <- function(x) {
    if (all(is.na(x))) {
      return(NA_real_)
    }

    mean(x, na.rm = na.rm)
  }

  # CALCULATE MOVING AVERAGES -----------------------------------------

  data |>
    dplyr::group_by(keyword) |>
    dplyr::mutate(
      hits_smoothed = slider::slide_dbl(
        .data[[value]],
        .f = .env$rolling_mean,
        .before = .env$before,
        .after = .env$after,
        .complete = .env$complete
      ),

      smoothing_window = .env$window,
      smoothing_alignment = .env$align,
      smoothing_value = .env$value
    ) |>
    dplyr::ungroup()
}
