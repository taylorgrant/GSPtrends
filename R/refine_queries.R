refine_queries <- function(
  calibrated_data,
  quality,
  existing_queries,
  min_anchor_hits = 3,
  max_keywords = 5L
) {
  # Select the best available measurement for each keyword
  best_sources <- quality |>
    dplyr::group_by(keyword) |>
    dplyr::arrange(
      needs_refinement,
      relative_quantization_rmse,
      pct_missing
    ) |>
    dplyr::slice_head(n = 1) |>
    dplyr::ungroup()

  # Estimate relative volumes on the common scale
  volumes <- calibrated_data |>
    dplyr::semi_join(
      best_sources,
      by = c("keyword", "query")
    ) |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      mean_calibrated = mean(
        hits_calibrated,
        na.rm = TRUE
      ),
      .groups = "drop"
    )

  candidates <- best_sources |>
    dplyr::left_join(volumes, by = "keyword")

  # Identify keywords requiring refinement
  targets <- candidates |>
    dplyr::filter(needs_refinement) |>
    dplyr::arrange(
      dplyr::desc(mean_calibrated),
      keyword
    )

  if (nrow(targets) == 0L) {
    return(NULL)
  }

  # Identify potential calibration anchors
  anchors <- candidates |>
    dplyr::filter(
      is.finite(mean_calibrated),
      mean_calibrated > 0,
      mean_hits >= min_anchor_hits,
      pct_missing <= 0.05,
      pct_zero <= 0.05,
      pct_censored <= 0.05
    ) |>
    dplyr::arrange(mean_calibrated)

  if (nrow(anchors) == 0L) {
    return(NULL)
  }

  # Try alternative anchors until a unique query is found
  for (anchor in anchors$keyword) {
    remaining_targets <- setdiff(
      targets$keyword,
      anchor
    )

    # Skip targets already measured alongside a smaller anchor
    remaining_targets <- remaining_targets[
      vapply(
        remaining_targets,
        function(target) {
          previous_queries <- existing_queries[
            vapply(
              existing_queries,
              \(x) target %in% x,
              logical(1)
            )
          ]

          anchor_volume <- candidates$mean_calibrated[
            candidates$keyword == anchor
          ]

          all(vapply(
            previous_queries,
            function(q) {
              previous_max <- max(
                candidates$mean_calibrated[
                  candidates$keyword %in% q
                ],
                na.rm = TRUE
              )

              anchor_volume < previous_max
            },
            logical(1)
          ))
        },
        logical(1)
      )
    ]

    if (length(remaining_targets) == 0L) {
      next
    }

    new_query <- c(
      anchor,
      head(remaining_targets, max_keywords - 1L)
    )

    duplicate <- any(
      vapply(
        existing_queries,
        \(x) setequal(x, new_query),
        logical(1)
      )
    )

    if (duplicate) {
      next
    }

    query_id <- paste0(
      "q",
      length(existing_queries) + 1L
    )

    return(
      stats::setNames(
        list(new_query),
        query_id
      )
    )
  }

  NULL
}
