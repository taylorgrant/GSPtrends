#' Calibrate Google Trends Queries
#'
#' Places search interest observations from multiple Google Trends
#' queries onto a common measurement scale using overlapping keywords.
#'
#' @param data A data frame containing parsed Google Trends observations
#'   with columns `query`, `keyword`, `date`, `hits` and `hits_status`.
#'   An optional logical `is_partial` column identifies partial
#'   observations.
#' @param reference Character string identifying the reference query.
#'   If NULL, the first query appearing in the data is used.
#'
#' @details
#' Calibration is based on feasible multiplicative scaling intervals
#' derived from overlapping keywords and timestamps under a
#' nearest-integer rounding model.
#'
#' Constraints are intersected across shared keywords and solved
#' jointly using a graph-based difference-constraint formulation.
#' The reference query is assigned a scaling factor of 1.
#'
#' The final timestamp within each query and observations explicitly
#' flagged as partial are excluded from constraint construction.
#' These observations are retained in the calibrated output.
#'
#' For a single query, no calibration is necessary and all observations
#' receive a scaling factor of 1.
#'
#' Calibration requires a connected and jointly feasible network.
#' Contradictory constraints or queries without usable connections
#' result in an error.
#'
#' Calibrated search interest values may exceed 100 because they
#' are expressed relative to the reference query's measurement scale.
#'
#' Calibration intervals represent deterministic feasibility bounds
#' under the assumed rounding model, not statistical confidence
#' intervals.
#'
#' @return A list containing:
#'   \describe{
#'     \item{data}{Original observations with `scale` and
#'       `hits_calibrated` columns appended.}
#'     \item{factors}{Query-level calibration factors and feasible bounds.}
#'     \item{constraints}{Keyword-level pairwise calibration constraints.}
#'     \item{intervals}{Aggregated query-level calibration intervals.}
#'   }
#'
#' @keywords internal
#' @noRd
calibrate_trends <- function(
  data,
  reference = NULL
) {
  # VALIDATE INPUT -------------------------------------------------------

  required_cols <- c(
    "query",
    "keyword",
    "date",
    "hits",
    "hits_status"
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

  if (!is.numeric(data$hits)) {
    stop("hits must be numeric.", call. = FALSE)
  }

  if (!inherits(data$date, c("Date", "POSIXct"))) {
    stop(
      "date must be a Date or POSIXct vector.",
      call. = FALSE
    )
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
    any(
      !is.na(data$hits) &
        (!is.finite(data$hits) |
          data$hits < 0 |
          data$hits > 100)
    )
  ) {
    stop(
      "Non-missing hits must be finite and between 0 and 100.",
      call. = FALSE
    )
  }

  valid_status <- c(
    "observed",
    "censored",
    "reported_zero",
    "missing"
  )

  if (
    anyNA(data$hits_status) ||
      any(!data$hits_status %in% valid_status)
  ) {
    stop("Invalid hits_status values.", call. = FALSE)
  }

  if (
    any(
      c("scale", "hits_calibrated") %in% names(data)
    )
  ) {
    stop(
      "data already contains calibration columns.",
      call. = FALSE
    )
  }

  if ("is_partial" %in% names(data) && !is.logical(data$is_partial)) {
    stop("is_partial must be logical.", call. = FALSE)
  }

  data <- data |>
    dplyr::ungroup() |>
    dplyr::mutate(
      query = as.character(query),
      keyword = as.character(keyword)
    )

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

  queries <- unique(data$query)

  # SELECT REFERENCE -----------------------------------------------------

  if (is.null(reference)) {
    reference <- queries[1L]
  }

  if (
    !is.character(reference) ||
      length(reference) != 1L ||
      is.na(reference) ||
      !nzchar(reference)
  ) {
    stop(
      "reference must be a non-empty query identifier.",
      call. = FALSE
    )
  }

  if (!reference %in% queries) {
    stop("Reference query not found.", call. = FALSE)
  }

  # SINGLE-QUERY CASE ----------------------------------------------------

  if (length(queries) == 1L) {
    factors <- tibble::tibble(
      query = reference,
      lower = 1,
      upper = 1,
      scale = 1,
      relative_width = 0
    )

    calibrated <- data |>
      dplyr::mutate(
        scale = 1,
        hits_calibrated = hits * scale
      )

    return(list(
      data = calibrated,
      factors = factors,
      constraints = build_constraints(data),
      intervals = tibble::tibble(
        reference = character(),
        target = character(),
        n_anchors = integer(),
        lower = double(),
        upper = double(),
        feasible = logical()
      )
    ))
  }

  # SELECT CALIBRATION OBSERVATIONS --------------------------------------

  constraint_data <- data |>
    dplyr::group_by(query) |>
    dplyr::filter(date < max(date)) |>
    dplyr::ungroup()

  if ("is_partial" %in% names(constraint_data)) {
    constraint_data <- constraint_data |>
      dplyr::filter(
        !dplyr::coalesce(is_partial, FALSE)
      )
  }

  # CONSTRUCT CALIBRATION CONSTRAINTS ------------------------------------

  constraints <- build_constraints(constraint_data)

  if (nrow(constraints) == 0L) {
    stop(
      "No usable calibration constraints found.",
      call. = FALSE
    )
  }

  # AGGREGATE SHARED KEYWORD CONSTRAINTS ----------------------------------

  intervals <- constraints |>
    dplyr::group_by(reference, target) |>
    dplyr::summarise(
      n_anchors = dplyr::n_distinct(keyword),
      lower = max(lower_bound),
      upper = min(upper_bound),
      feasible = lower <= upper,
      .groups = "drop"
    )

  # VERIFY QUERY REPRESENTATION -----------------------------------------

  connected_queries <- unique(
    c(intervals$reference, intervals$target)
  )

  unrepresented <- setdiff(
    queries,
    connected_queries
  )

  if (length(unrepresented) > 0L) {
    stop(
      "Unable to calibrate queries: ",
      paste(unrepresented, collapse = ", "),
      call. = FALSE
    )
  }

  # SOLVE CALIBRATION NETWORK --------------------------------------------

  factors <- solve_calibration(
    intervals,
    reference = reference
  )

  uncalibrated <- setdiff(queries, factors$query)

  if (length(uncalibrated) > 0L) {
    stop(
      "Unable to calibrate queries: ",
      paste(uncalibrated, collapse = ", "),
      call. = FALSE
    )
  }

  # APPLY CALIBRATION FACTORS --------------------------------------------

  calibrated <- data |>
    dplyr::left_join(
      factors |>
        dplyr::select(query, scale),
      by = "query",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      hits_calibrated = hits * scale
    )

  # RETURN RESULTS -------------------------------------------------------

  list(
    data = calibrated,
    factors = factors,
    constraints = constraints,
    intervals = intervals
  )
}
