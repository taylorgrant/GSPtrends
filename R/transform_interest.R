#' Transform Search Interest Relative to a Baseline
#'
#' Standardizes or indexes search interest independently
#' for each keyword using reference statistics calculated
#' over a specified baseline period.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   and the numeric column specified by `value`.
#' @param value Name of the numeric interest column.
#' @param method Transformation method. One of `"zscore"`,
#'   `"robust_zscore"`, or `"index"`.
#' @param baseline Optional start and end boundaries defining
#'   the reference period. If NULL, all available observations
#'   are used.
#'
#' @details
#' Reference statistics are calculated separately for each
#' keyword using finite observations within the baseline.
#'
#' The available transformations are:
#' \describe{
#'   \item{zscore}{Subtracts the baseline mean and divides
#'     by the baseline sample standard deviation.}
#'   \item{robust_zscore}{Subtracts the baseline median and
#'     divides by the baseline median absolute deviation,
#'     using the default normal-consistency adjustment
#'     provided by stats::mad().}
#'   \item{index}{Divides interest by its baseline mean
#'     and multiplies by 100.}
#' }
#'
#' Reference statistics are applied to the entire series,
#' including observations outside the baseline period.
#'
#' Transformations are unavailable when a keyword has no
#' finite baseline observations or when the required
#' baseline scale is missing, non-finite, or non-positive.
#'
#' Non-finite input observations produce missing transformed
#' values. A warning identifies keywords for which reference
#' statistics do not support the requested transformation.
#'
#' When baseline is NULL, reference statistics are estimated
#' using the entire supplied series. This is appropriate for
#' retrospective analysis but may introduce look-ahead bias
#' in prospective applications.
#'
#' @return The input data with additional columns:
#' \describe{
#'   \item{baseline_n}{Number of finite baseline observations.}
#'   \item{baseline_start, baseline_end}{First and last
#'     finite observations within the baseline.}
#'   \item{baseline_center}{Baseline mean or median.}
#'   \item{baseline_scale}{Baseline standard deviation,
#'     adjusted MAD, or mean.}
#'   \item{transformation_valid}{Whether the keyword has
#'     valid reference statistics.}
#'   \item{hits_transformed}{Transformed interest values.}
#'   \item{transformation}{Transformation method.}
#' }
#'
#' @examples
#' data <- data.frame(
#'   date = seq(
#'     as.Date("2024-01-01"),
#'     by = "week",
#'     length.out = 5
#'   ),
#'   keyword = "BMW",
#'   hits_calibrated = c(40, 50, 60, 70, 80)
#' )
#'
#' transform_interest(data, method = "zscore")
#' transform_interest(data, method = "index")
#'
#' @export
transform_interest <- function(
  data,
  value = "hits_calibrated",
  method = c("zscore", "robust_zscore", "index"),
  baseline = NULL
) {
  method <- match.arg(method)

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

  if (anyDuplicated(data[c("date", "keyword")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per date.",
      call. = FALSE
    )
  }

  output_cols <- c(
    "baseline_n",
    "baseline_start",
    "baseline_end",
    "baseline_center",
    "baseline_scale",
    "transformation_valid",
    "hits_transformed",
    "transformation"
  )

  existing_cols <- intersect(output_cols, names(data))

  if (length(existing_cols) > 0L) {
    stop(
      "Data already contains transformation columns: ",
      paste(existing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  # CALCULATE REFERENCE STATISTICS ------------------------------------

  reference <- data |>
    filter_baseline(baseline) |>
    dplyr::filter(is.finite(.data[[value]])) |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      baseline_n = dplyr::n(),

      baseline_start = if (dplyr::n() > 0L) {
        min(date)
      } else {
        date[NA_integer_]
      },

      baseline_end = if (dplyr::n() > 0L) {
        max(date)
      } else {
        date[NA_integer_]
      },

      baseline_center = switch(
        .env$method,
        zscore = mean(.data[[value]]),
        robust_zscore = stats::median(.data[[value]]),
        index = mean(.data[[value]])
      ),

      baseline_scale = switch(
        .env$method,
        zscore = stats::sd(.data[[value]]),
        robust_zscore = stats::mad(.data[[value]]),
        index = baseline_center
      ),

      .groups = "drop"
    )

  # APPLY TRANSFORMATION ----------------------------------------------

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
          .env$method,

          zscore = (.data[[value]] - baseline_center) /
            baseline_scale,

          robust_zscore = (.data[[value]] - baseline_center) /
            baseline_scale,

          index = 100 * (.data[[value]] / baseline_scale)
        ),

        NA_real_
      ),

      transformation = .env$method
    )

  # FLAG INVALID TRANSFORMATIONS --------------------------------------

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
