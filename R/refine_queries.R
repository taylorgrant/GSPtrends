#' Plan an Adaptive Query Refinement
#'
#' Constructs a new Google Trends query intended to improve
#' measurement resolution for inadequately measured keywords
#' while maintaining a connection to the existing calibration
#' network.
#'
#' @param calibrated_data A data frame containing calibrated
#'   observations with columns `query`, `keyword` and
#'   `hits_calibrated`.
#' @param quality A measurement quality table returned by
#'   [assess_quality()].
#' @param existing_queries A named list of previously executed
#'   keyword combinations.
#' @param min_anchor_hits Minimum mean uncalibrated search
#'   interest required for a potential calibration anchor.
#'   Defaults to 3.
#' @param max_keywords Maximum number of keywords in a query.
#'   Must be an integer between 2 and 5.
#'
#' @details
#' The best available measurement source is identified for
#' each keyword using availability, refinement status,
#' relative quantization RMSE and missingness.
#'
#' Mean calibrated search interest is used as a proxy for
#' relative search volume.
#'
#' Keywords requiring refinement are ordered by decreasing
#' estimated search volume. Potential calibration anchors
#' are ordered by increasing estimated search volume.
#'
#' Eligible anchors must have positive finite calibrated
#' search interest, sufficient mean uncalibrated search
#' interest and no more than 5 percent missing, reported
#' zero or censored observations.
#'
#' A proposed anchor must have lower estimated search volume
#' than the largest-volume keyword in each previous query
#' containing a refinement target.
#'
#' Previously executed keyword combinations are not repeated,
#' regardless of keyword ordering.
#'
#' This is a greedy refinement heuristic. It does not guarantee
#' improved measurement resolution or successful calibration
#' of the resulting query.
#'
#' @return A named list containing one proposed keyword
#'   combination, or NULL if no suitable refinement query
#'   can be constructed.
#'
#' @keywords internal
#' @noRd
refine_queries <- function(
  calibrated_data,
  quality,
  existing_queries,
  min_anchor_hits = 3,
  max_keywords = 5L
) {
  # VALIDATE INPUT -------------------------------------------------------

  required_data_cols <- c(
    "query",
    "keyword",
    "hits_calibrated"
  )

  required_quality_cols <- c(
    "query",
    "keyword",
    "quality",
    "needs_refinement",
    "relative_quantization_rmse",
    "mean_hits",
    "pct_missing",
    "pct_zero",
    "pct_censored"
  )

  if (
    !is.data.frame(calibrated_data) ||
      !all(required_data_cols %in% names(calibrated_data))
  ) {
    stop(
      "calibrated_data must contain: ",
      paste(required_data_cols, collapse = ", "),
      call. = FALSE
    )
  }

  if (
    !is.data.frame(quality) ||
      !all(required_quality_cols %in% names(quality))
  ) {
    stop(
      "quality must contain: ",
      paste(required_quality_cols, collapse = ", "),
      call. = FALSE
    )
  }

  if (
    !is.numeric(min_anchor_hits) ||
      length(min_anchor_hits) != 1L ||
      !is.finite(min_anchor_hits) ||
      min_anchor_hits <= 0 ||
      min_anchor_hits > 100
  ) {
    stop(
      "min_anchor_hits must be a number greater than 0 and at most 100.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(max_keywords) ||
      length(max_keywords) != 1L ||
      !is.finite(max_keywords) ||
      !max_keywords %in% 2:5
  ) {
    stop(
      "max_keywords must be an integer between 2 and 5.",
      call. = FALSE
    )
  }

  if (!is.list(existing_queries)) {
    stop(
      "existing_queries must be a named list.",
      call. = FALSE
    )
  }

  if (length(existing_queries) > 0L) {
    query_names <- names(existing_queries)

    if (
      is.null(query_names) ||
        anyNA(query_names) ||
        any(!nzchar(query_names)) ||
        anyDuplicated(query_names) > 0L
    ) {
      stop(
        "existing_queries must have unique, non-empty names.",
        call. = FALSE
      )
    }

    valid_queries <- vapply(
      existing_queries,
      function(x) {
        is.character(x) &&
          length(x) >= 1L &&
          length(x) <= 5L &&
          !anyNA(x) &&
          all(nzchar(x)) &&
          anyDuplicated(x) == 0L
      },
      logical(1)
    )

    if (!all(valid_queries)) {
      stop(
        "existing_queries must contain valid keyword combinations.",
        call. = FALSE
      )
    }
  }

  if (
    anyNA(calibrated_data$query) ||
      anyNA(calibrated_data$keyword) ||
      anyNA(quality$query) ||
      anyNA(quality$keyword)
  ) {
    stop(
      "Query and keyword identifiers cannot be missing.",
      call. = FALSE
    )
  }

  if (
    !is.logical(quality$needs_refinement) ||
      anyNA(quality$needs_refinement)
  ) {
    stop(
      "needs_refinement must contain non-missing logical values.",
      call. = FALSE
    )
  }

  if (
    anyDuplicated(
      quality[c("query", "keyword")]
    ) >
      0L
  ) {
    stop(
      "quality must contain one row per query-keyword combination.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(calibrated_data$hits_calibrated) ||
      any(
        !is.na(calibrated_data$hits_calibrated) &
          (!is.finite(calibrated_data$hits_calibrated) |
            calibrated_data$hits_calibrated < 0)
      )
  ) {
    stop(
      "Calibrated hits must be finite and non-negative or missing.",
      call. = FALSE
    )
  }

  if (nrow(quality) == 0L) {
    return(NULL)
  }

  # SELECT BEST MEASUREMENT SOURCES --------------------------------------

  best_sources <- quality |>
    dplyr::ungroup() |>
    dplyr::group_by(keyword) |>
    dplyr::arrange(
      quality == "unavailable",
      needs_refinement,
      relative_quantization_rmse,
      pct_missing,
      query,
      .by_group = TRUE
    ) |>
    dplyr::slice_head(n = 1L) |>
    dplyr::ungroup()

  # ESTIMATE RELATIVE SEARCH VOLUMES -------------------------------------

  volumes <- calibrated_data |>
    dplyr::ungroup() |>
    dplyr::semi_join(
      best_sources,
      by = c("keyword", "query")
    ) |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      mean_calibrated = if (all(is.na(hits_calibrated))) {
        NA_real_
      } else {
        mean(hits_calibrated, na.rm = TRUE)
      },
      .groups = "drop"
    )

  candidates <- best_sources |>
    dplyr::left_join(
      volumes,
      by = "keyword",
      relationship = "one-to-one"
    )

  # IDENTIFY REFINEMENT TARGETS ------------------------------------------

  targets <- candidates |>
    dplyr::filter(needs_refinement) |>
    dplyr::arrange(
      dplyr::desc(mean_calibrated),
      keyword
    )

  if (nrow(targets) == 0L) {
    return(NULL)
  }

  # IDENTIFY POTENTIAL CALIBRATION ANCHORS --------------------------------

  anchors <- candidates |>
    dplyr::filter(
      is.finite(mean_calibrated),
      mean_calibrated > 0,
      mean_hits >= .env$min_anchor_hits,
      pct_missing <= 0.05,
      pct_zero <= 0.05,
      pct_censored <= 0.05
    ) |>
    dplyr::arrange(
      mean_calibrated,
      keyword
    )

  if (nrow(anchors) == 0L) {
    return(NULL)
  }

  # PRECOMPUTE PREVIOUS QUERY VOLUMES -------------------------------------

  previous_maxima <- vapply(
    existing_queries,
    function(q) {
      values <- candidates$mean_calibrated[
        candidates$keyword %in% q
      ]

      values <- values[is.finite(values)]

      if (length(values) == 0L) {
        return(NA_real_)
      }

      max(values)
    },
    numeric(1)
  )

  # CONSTRUCT REFINEMENT QUERY -------------------------------------------

  for (anchor in anchors$keyword) {
    anchor_volume <- candidates$mean_calibrated[
      candidates$keyword == anchor
    ]

    remaining_targets <- setdiff(
      targets$keyword,
      anchor
    )

    remaining_targets <- remaining_targets[
      vapply(
        remaining_targets,
        function(target) {
          previous <- vapply(
            existing_queries,
            function(q) target %in% q,
            logical(1)
          )

          previous_max <- previous_maxima[previous]

          all(
            is.finite(previous_max) &
              anchor_volume < previous_max
          )
        },
        logical(1)
      )
    ]

    if (length(remaining_targets) == 0L) {
      next
    }

    new_query <- c(
      anchor,
      utils::head(
        remaining_targets,
        max_keywords - 1L
      )
    )

    duplicate <- any(
      vapply(
        existing_queries,
        function(q) setequal(q, new_query),
        logical(1)
      )
    )

    if (duplicate) {
      next
    }

    # GENERATE UNIQUE QUERY IDENTIFIER -----------------------------------

    query_number <- length(existing_queries) + 1L
    query_id <- paste0("q", query_number)

    while (query_id %in% names(existing_queries)) {
      query_number <- query_number + 1L
      query_id <- paste0("q", query_number)
    }

    return(
      stats::setNames(
        list(new_query),
        query_id
      )
    )
  }

  NULL
}
