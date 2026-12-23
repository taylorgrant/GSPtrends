#' Retrieve and Calibrate Google Trends Search Interest
#'
#' Retrieves Google Trends search interest across multiple
#' queries, calibrates observations onto a common measurement
#' scale and adaptively refines queries to improve measurement
#' resolution.
#'
#' @param keywords Character vector of search keywords.
#' @param geo Geographic region. Defaults to "US".
#' @param time Google Trends time range. Defaults to "today+5-y".
#' @param category Google Trends category identifier.
#' @param gprop Google Trends search property.
#' @param anchor Optional keyword used as the initial common
#'   calibration anchor. Defaults to the first keyword.
#' @param target_error Maximum acceptable relative quantization
#'   RMSE. Defaults to 0.05.
#' @param max_refinements Maximum number of additional refinement
#'   queries beyond the initial query plan.
#' @param delay Delay in seconds between successive query
#'   retrievals. Defaults to 60.
#' @param checkpoint Optional path to an RDS checkpoint file.
#' @param fetch Retrieval function with arguments `keywords`,
#'   `geo`, `time`, `category` and `gprop`. Defaults to
#'   [fetch_trends()].
#' @param verbose Logical indicating whether retrieval progress
#'   should be reported.
#'
#' @details
#' Keywords are partitioned into queries containing no more than
#' five keywords. Overlapping keywords connect queries to a
#' common calibration network.
#'
#' Following retrieval, query-level scaling factors are estimated
#' using feasible rounding intervals. Measurement quality is
#' assessed and a preferred source is selected for each keyword.
#'
#' Additional queries may be generated to improve measurement
#' resolution until the quality target is met, the refinement
#' budget is exhausted or no further refinement is available.
#'
#' Checkpoints retain the request configuration, planned queries,
#' successfully retrieved observations and refinement count.
#' Existing checkpoints must match the requested configuration.
#'
#' The refinement budget, request delay and verbosity may be
#' changed when resuming a checkpoint.
#'
#' Relative time ranges are evaluated by Google at retrieval time.
#' Consequently, requests made at different times may cover
#' different absolute periods. Explicit historical date ranges
#' are recommended for retrievals spanning multiple sessions.
#'
#' Retrieval or analytical failures return partial results when
#' available. Previously successful calibration and consolidation
#' results are retained or reconstructed where possible.
#'
#' A status of "complete" indicates that processing terminated
#' normally, not necessarily that all keywords satisfied the
#' measurement quality target.
#'
#' @return A list containing:
#'   \describe{
#'     \item{status}{Processing status: "complete" or "partial".}
#'     \item{stop_reason}{Reason processing terminated.}
#'     \item{error}{Error message, if applicable.}
#'     \item{config}{Request configuration.}
#'     \item{data}{Consolidated calibrated observations.}
#'     \item{raw_data}{All successfully retrieved parsed observations.}
#'     \item{factors}{Query-level calibration factors.}
#'     \item{constraints}{Keyword-level calibration constraints.}
#'     \item{intervals}{Query-level calibration intervals.}
#'     \item{sources}{Measurement quality and source rankings.}
#'     \item{preferred}{Preferred source for each keyword.}
#'     \item{queries}{Initial and refinement query combinations.}
#'     \item{n_requests}{Number of successfully retrieved queries,
#'       not the number of underlying HTTP requests.}
#'     \item{n_refinements}{Number of planned refinement queries,
#'       including any pending refinement.}
#'   }
#'
#' @seealso [fetch_trends()], [assess_quality()], [parse_trends()]
#'
#' @export
get_trends <- function(
  keywords,
  geo = "US",
  time = "today+5-y",
  category = 0,
  gprop = "web",
  anchor = NULL,
  target_error = 0.05,
  max_refinements = 10L,
  delay = 30,
  checkpoint = NULL,
  fetch = fetch_trends,
  verbose = TRUE
) {
  # VALIDATE INPUT -------------------------------------------------------

  if (
    !is.character(keywords) ||
      length(keywords) == 0L ||
      anyNA(keywords) ||
      any(!nzchar(trimws(keywords)))
  ) {
    stop(
      "keywords must contain non-empty character values.",
      call. = FALSE
    )
  }

  keywords <- unique(trimws(keywords))

  if (!is.null(anchor)) {
    if (
      !is.character(anchor) ||
        length(anchor) != 1L ||
        is.na(anchor) ||
        !nzchar(trimws(anchor))
    ) {
      stop(
        "anchor must be a non-empty keyword.",
        call. = FALSE
      )
    }

    anchor <- trimws(anchor)
  }

  if (
    !is.character(geo) ||
      length(geo) != 1L ||
      is.na(geo)
  ) {
    stop(
      "geo must be a character string.",
      call. = FALSE
    )
  }

  if (
    !is.character(time) ||
      length(time) != 1L ||
      is.na(time) ||
      !nzchar(trimws(time))
  ) {
    stop(
      "time must be a non-empty character string.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(category) ||
      length(category) != 1L ||
      !is.finite(category) ||
      category < 0 ||
      category != floor(category)
  ) {
    stop(
      "category must be a non-negative integer.",
      call. = FALSE
    )
  }

  if (
    !is.character(gprop) ||
      length(gprop) != 1L ||
      is.na(gprop) ||
      !gprop %in%
        c(
          "web",
          "images",
          "news",
          "youtube",
          "froogle"
        )
  ) {
    stop("Invalid gprop.", call. = FALSE)
  }

  if (
    !is.numeric(target_error) ||
      length(target_error) != 1L ||
      !is.finite(target_error) ||
      target_error <= 0
  ) {
    stop(
      "target_error must be a finite positive number.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(max_refinements) ||
      length(max_refinements) != 1L ||
      !is.finite(max_refinements) ||
      max_refinements < 0 ||
      max_refinements != floor(max_refinements)
  ) {
    stop(
      "max_refinements must be a non-negative integer.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(delay) ||
      length(delay) != 1L ||
      !is.finite(delay) ||
      delay < 0
  ) {
    stop(
      "delay must be a finite non-negative number.",
      call. = FALSE
    )
  }

  if (
    !is.null(checkpoint) &&
      (!is.character(checkpoint) ||
        length(checkpoint) != 1L ||
        is.na(checkpoint) ||
        !nzchar(checkpoint))
  ) {
    stop(
      "checkpoint must be NULL or a non-empty file path.",
      call. = FALSE
    )
  }

  if (!is.function(fetch)) {
    stop("fetch must be a function.", call. = FALSE)
  }

  if (
    !is.logical(verbose) ||
      length(verbose) != 1L ||
      is.na(verbose)
  ) {
    stop(
      "verbose must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  # REQUEST CONFIGURATION ------------------------------------------------

  initial_queries <- plan_queries(
    keywords,
    anchor = anchor
  )

  config <- list(
    keywords = keywords,
    geo = geo,
    time = time,
    category = category,
    gprop = gprop,
    anchor = anchor,
    target_error = target_error
  )

  # VALIDATE RETRIEVED OBSERVATIONS ---------------------------------------

  validate_observations <- function(
    data,
    query_id,
    expected_keywords
  ) {
    required_cols <- c(
      "query",
      "keyword",
      "date",
      "hits",
      "hits_status"
    )

    if (
      !is.data.frame(data) ||
        !all(required_cols %in% names(data))
    ) {
      stop(
        "Invalid observation structure for ",
        query_id,
        ".",
        call. = FALSE
      )
    }

    if (nrow(data) == 0L) {
      stop(
        "No observations returned for ",
        query_id,
        ".",
        call. = FALSE
      )
    }

    if (
      anyNA(data$query) ||
        any(data$query != query_id)
    ) {
      stop(
        "Invalid query identifier for ",
        query_id,
        ".",
        call. = FALSE
      )
    }

    if (
      anyNA(data$keyword) ||
        !setequal(
          unique(data$keyword),
          expected_keywords
        )
    ) {
      stop(
        "Returned keywords do not match requested keywords for ",
        query_id,
        ".",
        call. = FALSE
      )
    }

    if (
      !inherits(data$date, c("Date", "POSIXct")) ||
        anyNA(data$date)
    ) {
      stop(
        "Invalid observation dates for ",
        query_id,
        ".",
        call. = FALSE
      )
    }

    if (
      anyDuplicated(
        data[c("keyword", "date")]
      ) >
        0L
    ) {
      stop(
        "Duplicate keyword-date observations for ",
        query_id,
        ".",
        call. = FALSE
      )
    }

    # Validate measurement values and statuses
    assess_quality(
      data,
      target_error = target_error
    )

    invisible(TRUE)
  }

  # INITIALIZE OR RESUME STATE -------------------------------------------

  if (
    !is.null(checkpoint) &&
      file.exists(checkpoint)
  ) {
    state <- tryCatch(
      readRDS(checkpoint),
      error = function(e) {
        stop(
          "Unable to read checkpoint: ",
          conditionMessage(e),
          call. = FALSE
        )
      }
    )

    required_state <- c(
      "config",
      "queries",
      "observations",
      "n_refinements"
    )

    if (
      !is.list(state) ||
        !all(required_state %in% names(state))
    ) {
      stop(
        "Invalid checkpoint structure.",
        call. = FALSE
      )
    }

    if (!identical(state$config, config)) {
      stop(
        "Checkpoint configuration does not match.",
        call. = FALSE
      )
    }

    if (
      !is.list(state$queries) ||
        !is.list(state$observations) ||
        length(state$queries) < length(initial_queries)
    ) {
      stop(
        "Invalid checkpoint query state.",
        call. = FALSE
      )
    }

    query_names <- names(state$queries)

    if (
      is.null(query_names) ||
        anyNA(query_names) ||
        any(!nzchar(query_names)) ||
        anyDuplicated(query_names) > 0L
    ) {
      stop(
        "Invalid checkpoint query identifiers.",
        call. = FALSE
      )
    }

    if (
      !identical(
        state$queries[seq_along(initial_queries)],
        initial_queries
      )
    ) {
      stop(
        "Checkpoint initial query plan does not match.",
        call. = FALSE
      )
    }

    valid_queries <- vapply(
      state$queries,
      function(x) {
        is.character(x) &&
          length(x) >= 1L &&
          length(x) <= 5L &&
          !anyNA(x) &&
          anyDuplicated(x) == 0L &&
          all(x %in% keywords)
      },
      logical(1)
    )

    if (!all(valid_queries)) {
      stop(
        "Invalid checkpoint keyword combinations.",
        call. = FALSE
      )
    }

    observation_names <- names(state$observations)

    if (
      length(state$observations) > 0L &&
        (is.null(observation_names) ||
          anyNA(observation_names) ||
          anyDuplicated(observation_names) > 0L ||
          !all(observation_names %in% query_names))
    ) {
      stop(
        "Invalid checkpoint observation identifiers.",
        call. = FALSE
      )
    }

    if (
      !is.numeric(state$n_refinements) ||
        length(state$n_refinements) != 1L ||
        !is.finite(state$n_refinements) ||
        state$n_refinements < 0 ||
        state$n_refinements != length(state$queries) - length(initial_queries)
    ) {
      stop(
        "Invalid checkpoint refinement count.",
        call. = FALSE
      )
    }

    for (query_id in observation_names) {
      validate_observations(
        state$observations[[query_id]],
        query_id,
        state$queries[[query_id]]
      )
    }

    if (verbose) {
      message("Resuming from checkpoint.")
    }
  } else {
    state <- list(
      config = config,
      queries = initial_queries,
      observations = list(),
      n_refinements = 0L
    )
  }

  # CHECKPOINT MANAGEMENT ------------------------------------------------

  save_checkpoint <- function() {
    if (is.null(checkpoint)) {
      return(invisible(NULL))
    }

    dir.create(
      dirname(checkpoint),
      recursive = TRUE,
      showWarnings = FALSE
    )

    tmp <- tempfile(
      pattern = ".gsptrends-",
      tmpdir = dirname(checkpoint)
    )

    on.exit(unlink(tmp), add = TRUE)

    saveRDS(state, tmp)

    if (!file.rename(tmp, checkpoint)) {
      stop(
        "Unable to save checkpoint.",
        call. = FALSE
      )
    }

    invisible(NULL)
  }

  # INITIALIZE PROCESSING STATE ------------------------------------------

  status <- "complete"
  error <- NULL
  stop_reason <- NULL

  calibration <- NULL
  consolidated <- NULL

  # RETRIEVAL AND REFINEMENT LOOP -----------------------------------------

  repeat {
    pending <- setdiff(
      names(state$queries),
      names(state$observations)
    )

    # Retrieve pending queries

    for (query_id in pending) {
      if (
        length(state$observations) > 0L &&
          delay > 0
      ) {
        Sys.sleep(delay)
      }

      if (verbose) {
        message(
          query_id,
          ": ",
          paste(
            state$queries[[query_id]],
            collapse = ", "
          )
        )
      }

      result <- tryCatch(
        {
          observations <- fetch(
            keywords = state$queries[[query_id]],
            geo = geo,
            time = time,
            category = category,
            gprop = gprop
          ) |>
            parse_trends() |>
            dplyr::ungroup() |>
            dplyr::mutate(
              query = .env$query_id
            )

          validate_observations(
            observations,
            query_id,
            state$queries[[query_id]]
          )

          observations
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

    # Combine retrieved observations

    raw_data <- dplyr::bind_rows(
      state$observations
    )

    # Calibrate observations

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

    new_calibration <- result

    # Assess quality and consolidate observations

    result <- tryCatch(
      consolidate_trends(
        new_calibration$data,
        target_error = target_error
      ),
      error = function(e) e
    )

    if (inherits(result, "error")) {
      status <- "partial"
      stop_reason <- "consolidation_failed"
      error <- conditionMessage(result)

      break
    }

    # Update both analytical results together

    calibration <- new_calibration
    consolidated <- result

    n_remaining <- sum(
      consolidated$preferred$needs_refinement
    )

    if (verbose) {
      message(
        "Keywords requiring refinement: ",
        n_remaining
      )
    }

    # Stop when quality target is achieved

    if (n_remaining == 0L) {
      stop_reason <- "quality_target_met"

      break
    }

    # Stop when refinement budget is exhausted

    if (state$n_refinements >= max_refinements) {
      stop_reason <- "refinement_budget_reached"

      break
    }

    # Construct next refinement query

    new_query <- tryCatch(
      refine_queries(
        calibrated_data = calibration$data,
        quality = consolidated$sources,
        existing_queries = state$queries
      ),
      error = function(e) e
    )

    if (inherits(new_query, "error")) {
      status <- "partial"
      stop_reason <- "refinement_failed"
      error <- conditionMessage(new_query)

      break
    }

    if (is.null(new_query)) {
      stop_reason <- "no_refinement_available"

      break
    }

    state$queries <- c(
      state$queries,
      new_query
    )

    state$n_refinements <-
      state$n_refinements + 1L

    save_checkpoint()
  }

  # RECOVER PARTIAL ANALYTICAL RESULTS -----------------------------------

  if (
    status == "partial" &&
      length(state$observations) > 0L
  ) {
    retrieved <- intersect(
      names(state$queries),
      names(state$observations)
    )

    # Find the largest successfully calibrated prefix
    # of the retrieved query sequence.

    for (n in rev(seq_along(retrieved))) {
      query_ids <- retrieved[seq_len(n)]

      if (!"q1" %in% query_ids) {
        next
      }

      # Do not replace an existing analytical result
      # with one based on fewer queries.

      if (
        !is.null(calibration) &&
          n <= nrow(calibration$factors)
      ) {
        break
      }

      recovered <- tryCatch(
        {
          recovered_calibration <- calibrate_trends(
            dplyr::bind_rows(
              state$observations[query_ids]
            ),
            reference = "q1"
          )

          recovered_consolidated <- consolidate_trends(
            recovered_calibration$data,
            target_error = target_error
          )

          list(
            calibration = recovered_calibration,
            consolidated = recovered_consolidated
          )
        },
        error = function(e) NULL
      )

      if (!is.null(recovered)) {
        calibration <- recovered$calibration
        consolidated <- recovered$consolidated

        break
      }
    }
  }

  # FINAL CHECKPOINT -----------------------------------------------------

  save_checkpoint()

  if (!is.null(error)) {
    warning(error, call. = FALSE)
  }

  # RETURN RESULTS -------------------------------------------------------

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
