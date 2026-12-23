calibrate_trends <- function(
  data,
  reference = NULL
) {
  # Validate input
  required_cols <- c(
    "query",
    "keyword",
    "date",
    "hits",
    "hits_status"
  )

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

  if (anyNA(data$query)) {
    stop("Query identifiers cannot be missing.", call. = FALSE)
  }

  queries <- unique(data$query)

  # Default to the first query as the reference
  if (is.null(reference)) {
    reference <- queries[1]
  }

  if (!reference %in% queries) {
    stop("Reference query not found.", call. = FALSE)
  }

  # Single-query case: no calibration necessary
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
        hits_calibrated = hits
      )

    return(list(
      data = calibrated,
      factors = factors,
      constraints = tibble::tibble(),
      intervals = tibble::tibble()
    ))
  }

  # Construct calibration constraints
  constraint_data <- data |>
    dplyr::group_by(query) |>
    dplyr::filter(date < max(date)) |>
    dplyr::ungroup()

  constraints <- build_constraints(constraint_data)

  if (nrow(constraints) == 0L) {
    stop(
      "No usable calibration constraints found.",
      call. = FALSE
    )
  }

  # Combine constraints across shared anchors
  intervals <- constraints |>
    dplyr::group_by(reference, target) |>
    dplyr::summarise(
      n_anchors = dplyr::n_distinct(keyword),
      lower = max(lower_bound),
      upper = min(upper_bound),
      feasible = lower <= upper,
      .groups = "drop"
    )

  # Solve the calibration network
  factors <- solve_calibration(
    intervals,
    reference = reference
  )

  # Confirm that every query was calibrated
  uncalibrated <- setdiff(queries, factors$query)

  if (length(uncalibrated) > 0L) {
    stop(
      "Unable to calibrate queries: ",
      paste(uncalibrated, collapse = ", "),
      call. = FALSE
    )
  }

  # Apply scaling factors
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

  list(
    data = calibrated,
    factors = factors,
    constraints = constraints,
    intervals = intervals
  )
}
