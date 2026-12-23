solve_calibration <- function(intervals, reference = "q1") {
  if (any(!intervals$feasible)) {
    stop("One or more pairwise intervals are infeasible.")
  }

  if (
    any(
      !is.finite(intervals$lower) |
        !is.finite(intervals$upper) |
        intervals$lower <= 0 |
        intervals$upper < intervals$lower
    )
  ) {
    stop("Calibration intervals must be finite and positive.")
  }

  edges <- dplyr::bind_rows(
    intervals |>
      dplyr::transmute(
        from = reference,
        to = target,
        weight = log(upper)
      ),
    intervals |>
      dplyr::transmute(
        from = target,
        to = reference,
        weight = -log(lower)
      )
  )

  graph <- igraph::graph_from_data_frame(
    edges,
    directed = TRUE
  )

  if (!reference %in% igraph::V(graph)$name) {
    stop("Reference query not found.")
  }

  if (!igraph::is_connected(graph, mode = "strong")) {
    stop("Calibration network is disconnected.")
  }

  distances <- igraph::distances(
    graph,
    mode = "out",
    weights = igraph::E(graph)$weight,
    algorithm = "bellman-ford"
  )

  queries <- rownames(distances)

  log_lower <- -distances[queries, reference]
  log_upper <- distances[reference, queries]

  tibble::tibble(
    query = queries,
    lower = exp(log_lower),
    upper = exp(log_upper),
    scale = exp((log_lower + log_upper) / 2),
    relative_width = (upper - lower) / scale
  )
}
