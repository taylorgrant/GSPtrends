#' Solve Cross-Query Calibration Constraints
#'
#' Determines feasible multiplicative calibration factors for a
#' connected network of Google Trends queries.
#'
#' @param intervals A data frame containing `reference`, `target`,
#'   `lower`, `upper` and `feasible` columns describing pairwise
#'   scaling intervals.
#' @param reference Character string identifying the query whose
#'   calibration factor is fixed at 1. Defaults to `"q1"`.
#'
#' @details
#' Pairwise multiplicative scaling constraints are transformed
#' into additive difference constraints in log space.
#'
#' Each constraint is represented by two directed, weighted
#' edges in a calibration graph. Shortest-path distances are
#' calculated using the Bellman-Ford algorithm.
#'
#' The shortest-path distances determine the tightest feasible
#' lower and upper bounds for each query's calibration factor,
#' relative to the reference query.
#'
#' Calibration factors are selected as the geometric midpoint
#' of their feasible intervals. Under the difference-constraint
#' formulation, this produces a jointly feasible solution.
#'
#' The calibration network must be connected and must not
#' contain contradictory constraints.
#'
#' Feasible intervals are deterministic bounds conditional on
#' the assumed measurement model. They are not statistical
#' confidence intervals.
#'
#' @return A tibble containing one row per query:
#'   \describe{
#'     \item{query}{Query identifier.}
#'     \item{lower}{Minimum feasible calibration factor.}
#'     \item{upper}{Maximum feasible calibration factor.}
#'     \item{scale}{Geometric midpoint of the feasible interval.}
#'     \item{relative_width}{Interval width divided by the
#'       selected calibration factor.}
#'   }
#'
#' @keywords internal
#' @noRd
solve_calibration <- function(intervals, reference = "q1") {
  # VALIDATE INPUT -------------------------------------------------------

  required_columns <- c(
    "reference",
    "target",
    "lower",
    "upper",
    "feasible"
  )

  if (
    !is.data.frame(intervals) ||
      !all(required_columns %in% names(intervals))
  ) {
    stop(
      "intervals must contain: ",
      paste(required_columns, collapse = ", "),
      call. = FALSE
    )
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

  if (nrow(intervals) == 0L) {
    stop(
      "No calibration intervals supplied.",
      call. = FALSE
    )
  }

  if (
    !is.logical(intervals$feasible) ||
      anyNA(intervals$feasible)
  ) {
    stop(
      "feasible must contain non-missing logical values.",
      call. = FALSE
    )
  }

  if (any(!intervals$feasible)) {
    stop(
      "One or more pairwise intervals are infeasible.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(intervals$lower) ||
      !is.numeric(intervals$upper) ||
      any(
        !is.finite(intervals$lower) |
          !is.finite(intervals$upper) |
          intervals$lower <= 0 |
          intervals$upper < intervals$lower
      )
  ) {
    stop(
      "Calibration intervals must be finite, positive and ordered.",
      call. = FALSE
    )
  }

  if (
    anyNA(intervals$reference) ||
      anyNA(intervals$target) ||
      any(!nzchar(as.character(intervals$reference))) ||
      any(!nzchar(as.character(intervals$target)))
  ) {
    stop(
      "Query identifiers must be non-missing and non-empty.",
      call. = FALSE
    )
  }

  if (any(intervals$reference == intervals$target)) {
    stop(
      "Calibration intervals must connect distinct queries.",
      call. = FALSE
    )
  }

  intervals <- intervals |>
    dplyr::ungroup()

  # CONSTRUCT DIFFERENCE CONSTRAINTS -------------------------------------

  edges <- dplyr::bind_rows(
    intervals |>
      dplyr::transmute(
        from = as.character(.data$reference),
        to = as.character(.data$target),
        weight = log(.data$upper)
      ),
    intervals |>
      dplyr::transmute(
        from = as.character(.data$target),
        to = as.character(.data$reference),
        weight = -log(.data$lower)
      )
  )

  # CONSTRUCT CALIBRATION GRAPH ------------------------------------------

  graph <- igraph::graph_from_data_frame(
    edges,
    directed = TRUE
  )

  if (!reference %in% igraph::V(graph)$name) {
    stop(
      "Reference query not found.",
      call. = FALSE
    )
  }

  if (!igraph::is_connected(graph, mode = "strong")) {
    stop(
      "Calibration network is disconnected.",
      call. = FALSE
    )
  }

  # SOLVE DIFFERENCE CONSTRAINTS -----------------------------------------

  distances <- tryCatch(
    igraph::distances(
      graph,
      mode = "out",
      weights = igraph::E(graph)$weight,
      algorithm = "bellman-ford"
    ),
    error = function(e) {
      stop(
        "Unable to solve calibration network: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  queries <- rownames(distances)

  log_lower <- -distances[queries, reference]
  log_upper <- distances[reference, queries]

  # SELECT CALIBRATION FACTORS -------------------------------------------

  tolerance <- sqrt(.Machine$double.eps)

  if (
    any(!is.finite(log_lower)) ||
      any(!is.finite(log_upper)) ||
      any(log_lower > log_upper + tolerance)
  ) {
    stop(
      "Calibration network has invalid or infeasible bounds.",
      call. = FALSE
    )
  }

  log_scale <- (log_lower + log_upper) / 2

  # VERIFY JOINT FEASIBILITY ---------------------------------------------

  log_ratio <-
    log_scale[as.character(intervals$target)] -
    log_scale[as.character(intervals$reference)]

  if (
    anyNA(log_ratio) ||
      any(log_ratio < log(intervals$lower) - tolerance) ||
      any(log_ratio > log(intervals$upper) + tolerance)
  ) {
    stop(
      "Selected calibration factors violate pairwise constraints.",
      call. = FALSE
    )
  }

  # CONSTRUCT OUTPUT -----------------------------------------------------

  lower <- exp(log_lower)
  upper <- exp(log_upper)
  scale <- exp(log_scale)

  if (
    any(!is.finite(lower)) ||
      any(!is.finite(upper)) ||
      any(!is.finite(scale)) ||
      any(lower <= 0 | upper <= 0 | scale <= 0)
  ) {
    stop(
      "Calibration factors exceed numerical limits.",
      call. = FALSE
    )
  }

  tibble::tibble(
    query = queries,
    lower = unname(lower),
    upper = unname(upper),
    scale = unname(scale),
    relative_width = (upper - lower) / scale
  )
}
