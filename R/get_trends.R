get_trends <- function(
  keywords,
  geo = "US",
  time = "today+5-y",
  category = 0,
  gprop = "web",
  anchor = NULL,
  target_error = 0.05,
  max_refinements = 10L,
  delay = 60,
  checkpoint = NULL,
  fetch = fetch_trends,
  verbose = TRUE
) {
  # Request configuration
  config <- list(
    keywords = keywords,
    geo = geo,
    time = time,
    category = category,
    gprop = gprop,
    anchor = anchor,
    target_error = target_error
  )

  # Initialize or resume state
  if (!is.null(checkpoint) && file.exists(checkpoint)) {
    state <- readRDS(checkpoint)

    if (!identical(state$config, config)) {
      stop(
        "Checkpoint configuration does not match.",
        call. = FALSE
      )
    }

    if (verbose) {
      message("Resuming from checkpoint.")
    }
  } else {
    state <- list(
      config = config,
      queries = plan_queries(keywords, anchor = anchor),
      observations = list(),
      n_refinements = 0L
    )
  }

  save_checkpoint <- function() {
    if (!is.null(checkpoint)) {
      dir.create(
        dirname(checkpoint),
        recursive = TRUE,
        showWarnings = FALSE
      )

      tmp <- paste0(checkpoint, ".tmp")

      saveRDS(state, tmp)

      if (!file.rename(tmp, checkpoint)) {
        stop("Unable to save checkpoint.", call. = FALSE)
      }
    }
  }

  status <- "complete"
  error <- NULL
  stop_reason <- NULL

  calibration <- NULL
  consolidated <- NULL

  repeat {
    # Identify requests that haven't been retrieved
    pending <- setdiff(
      names(state$queries),
      names(state$observations)
    )

    # Retrieve pending queries
    for (query_id in pending) {
      if (length(state$observations) > 0L && delay > 0) {
        Sys.sleep(delay)
      }

      if (verbose) {
        message(
          query_id,
          ": ",
          paste(state$queries[[query_id]], collapse = ", ")
        )
      }

      result <- tryCatch(
        {
          fetch(
            keywords = state$queries[[query_id]],
            geo = geo,
            time = time,
            category = category,
            gprop = gprop
          ) |>
            parse_trends() |>
            dplyr::mutate(query = query_id)
        },
        error = function(e) e
      )

      if (inherits(result, "error")) {
        status <- "partial"
        stop_reason <- "retrieval_failed"
        error <- conditionMessage(result)

        break
      }

      state$observations[[query_id]] <- result

      save_checkpoint()
    }

    if (status == "partial") {
      break
    }

    # Combine all retrieved observations
    raw_data <- dplyr::bind_rows(
      state$observations
    )

    # Calibrate
    result <- tryCatch(
      calibrate_trends(
        raw_data,
        reference = "q1"
      ),
      error = function(e) e
    )

    if (inherits(result, "error")) {
      status <- "partial"
      stop_reason <- "calibration_failed"
      error <- conditionMessage(result)

      break
    }

    calibration <- result

    # Assess measurement quality
    quality <- assess_quality(
      calibration$data,
      target_error = target_error
    )

    consolidated <- consolidate_trends(
      calibration$data,
      target_error = target_error
    )

    n_remaining <- sum(
      consolidated$preferred$needs_refinement
    )

    if (verbose) {
      message(
        "Keywords requiring refinement: ",
        n_remaining
      )
    }

    # Stop if quality target is achieved
    if (n_remaining == 0L) {
      stop_reason <- "quality_target_met"
      break
    }

    # Stop if refinement budget is exhausted
    if (state$n_refinements >= max_refinements) {
      stop_reason <- "refinement_budget_reached"
      break
    }

    # Construct the next refinement query
    new_query <- refine_queries(
      calibrated_data = calibration$data,
      quality = quality,
      existing_queries = state$queries
    )

    if (is.null(new_query)) {
      stop_reason <- "no_refinement_available"
      break
    }

    state$queries <- c(
      state$queries,
      new_query
    )

    state$n_refinements <- state$n_refinements + 1L

    save_checkpoint()
  }

  save_checkpoint()

  if (!is.null(error)) {
    warning(error, call. = FALSE)
  }

  list(
    status = status,
    stop_reason = stop_reason,
    error = error,
    config = config,
    data = consolidated$data,
    raw_data = dplyr::bind_rows(state$observations),
    factors = calibration$factors,
    constraints = calibration$constraints,
    intervals = calibration$intervals,
    sources = consolidated$sources,
    preferred = consolidated$preferred,
    queries = state$queries,
    n_requests = length(state$observations),
    n_refinements = state$n_refinements
  )
}
