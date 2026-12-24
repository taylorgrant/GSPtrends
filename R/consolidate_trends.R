#' Consolidate Calibrated Google Trends Observations
#'
#' Selects a preferred measurement source for each keyword
#' from potentially overlapping calibrated Google Trends queries.
#'
#' @param data A data frame containing calibrated observations
#'   with columns `query`, `keyword`, `date`, `hits`,
#'   `hits_status`, `scale` and `hits_calibrated`.
#' @param target_error Maximum acceptable relative quantization
#'   RMSE.
#' @param max_pct_zero Maximum acceptable proportion of reported
#'   zero observations.
#' @param max_pct_censored Maximum acceptable proportion of
#'   censored observations.
#' @param max_pct_missing Maximum acceptable proportion of
#'   missing observations.
#'
#' @details
#' Measurement quality is assessed separately for each
#' keyword-query combination.
#'
#' Sources are ranked using the following criteria, in order:
#'
#' - Measurement availability.
#' - Whether refinement is required.
#' - Whether missingness exceeds the specified threshold.
#' - Calibration scaling factor.
#' - Proportion of missing observations.
#' - Query identifier.
#'
#' Smaller calibration factors provide finer absolute
#' measurement resolution on the common calibrated scale.
#' The calibrated quantization step is equal to the scaling
#' factor, and the maximum propagated rounding error is
#' half the scaling factor.
#'
#' These quantities describe rounding error conditional on
#' the selected calibration factor. They do not incorporate
#' calibration ambiguity or sampling variability.
#'
#' A single source is selected for each keyword across its
#' entire time series. Observations from different sources
#' are not combined or used to fill missing values.
#'
#' The best available source is retained even when no source
#' satisfies all measurement quality criteria. Quality and
#' refinement indicators remain available in the returned
#' source tables.
#'
#' @return A list containing:
#'   \describe{
#'     \item{data}{Consolidated observations from the preferred
#'       source for each keyword.}
#'     \item{sources}{Measurement quality, calibration scale
#'       and ranking information for all available sources.}
#'     \item{preferred}{One selected source per keyword.}
#'   }
#'
#' @keywords internal
#' @noRd
consolidate_trends <- function(
  data,
  target_error = 0.05,
  max_pct_zero = 0.05,
  max_pct_censored = 0.05,
  max_pct_missing = 0.05
) {
  # VALIDATE INPUT -------------------------------------------------------

  required_cols <- c(
    "query",
    "keyword",
    "date",
    "hits",
    "hits_status",
    "scale",
    "hits_calibrated"
  )

  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

  missing_cols <- setdiff(required_cols, names(data))

  if (length(missing_cols) > 0L) {
    stop(
      "Missing required columns: ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  if (nrow(data) == 0L) {
    stop("No observations supplied.", call. = FALSE)
  }

  if (
    anyNA(data$query) ||
      anyNA(data$keyword) ||
      anyNA(data$date)
  ) {
    stop(
      "query, keyword and date must not contain missing values.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(data$scale) ||
      any(!is.finite(data$scale)) ||
      any(data$scale <= 0)
  ) {
    stop(
      "Scaling factors must be finite and positive.",
      call. = FALSE
    )
  }

  if (!is.numeric(data$hits_calibrated)) {
    stop(
      "hits_calibrated must be numeric.",
      call. = FALSE
    )
  }

  if (
    anyDuplicated(
      data[c("query", "keyword", "date")]
    ) >
      0L
  ) {
    stop(
      "Duplicate query-keyword-date observations detected.",
      call. = FALSE
    )
  }

  data <- dplyr::ungroup(data)

  # EXTRACT QUERY-LEVEL SCALING FACTORS -----------------------------------

  scales <- data |>
    dplyr::distinct(query, scale)

  if (anyDuplicated(scales$query) > 0L) {
    stop(
      "Each query must have exactly one scaling factor.",
      call. = FALSE
    )
  }

  # ASSESS MEASUREMENT QUALITY -------------------------------------------

  quality <- assess_quality(
    data,
    target_error = target_error,
    max_pct_zero = max_pct_zero,
    max_pct_censored = max_pct_censored,
    max_pct_missing = max_pct_missing
  )

  # RANK AVAILABLE SOURCES -----------------------------------------------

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
      pct_missing > .env$max_pct_missing,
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

  # IDENTIFY PREFERRED SOURCES -------------------------------------------

  preferred <- sources |>
    dplyr::filter(selected)

  # RETAIN PREFERRED TIME SERIES -----------------------------------------

  consolidated <- data |>
    dplyr::semi_join(
      preferred,
      by = c("keyword", "query")
    ) |>
    dplyr::arrange(keyword, date)

  # RETURN RESULTS -------------------------------------------------------

  list(
    data = consolidated,
    sources = sources,
    preferred = preferred
  )
}
