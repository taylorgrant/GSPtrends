make_test_fetch <- function(
  fail_on = integer(),
  volumes = c(
    BMW = 80,
    Audi = 40,
    Lexus = 30,
    Acura = 20,
    Ferrari = 10,
    Koenigsegg = 3,
    Pagani = 2,
    "Gumpert Apollo" = 1
  )
) {
  calls <- list()

  fetch <- function(
    keywords,
    geo,
    time,
    category,
    gprop
  ) {
    calls[[length(calls) + 1L]] <<- keywords

    if (length(calls) %in% fail_on) {
      stop("Simulated retrieval failure.")
    }

    dates <- as.Date("2026-01-01") + 0:19

    profile <- seq(
      0.6,
      1,
      length.out = length(dates)
    )

    query_max <- max(volumes[keywords])

    purrr::map_dfr(
      keywords,
      function(keyword) {
        hits <- round(
          100 *
            volumes[[keyword]] *
            profile /
            query_max
        )

        tibble::tibble(
          date = dates,
          hits = hits,
          keyword = keyword,
          geo = geo,
          time = time,
          category = category,
          gprop = gprop,
          is_partial = FALSE
        )
      }
    )
  }

  list(
    fetch = fetch,
    calls = function() calls
  )
}

test_that("single-query retrieval completes successfully", {
  mock <- make_test_fetch()

  result <- get_trends(
    keywords = c("BMW", "Audi"),
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  expect_identical(result$status, "complete")

  expect_identical(
    result$stop_reason,
    "quality_target_met"
  )

  expect_null(result$error)

  expect_equal(result$n_requests, 1L)
  expect_equal(result$n_refinements, 0L)

  expect_equal(nrow(result$data), 40L)

  expect_equal(
    result$data$hits_calibrated,
    result$data$hits
  )

  expect_equal(length(mock$calls()), 1L)
})


test_that("retrieval returns a consistent output structure", {
  mock <- make_test_fetch()

  result <- get_trends(
    keywords = "BMW",
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  expect_named(
    result,
    c(
      "status",
      "stop_reason",
      "error",
      "config",
      "data",
      "raw_data",
      "factors",
      "constraints",
      "intervals",
      "sources",
      "preferred",
      "queries",
      "n_requests",
      "n_refinements"
    )
  )
})

test_that("multiple initial queries are calibrated and consolidated", {
  mock <- make_test_fetch()

  keywords <- c(
    "BMW",
    "Audi",
    "Lexus",
    "Acura",
    "Ferrari",
    "Koenigsegg",
    "Pagani",
    "Gumpert Apollo"
  )

  result <- get_trends(
    keywords = keywords,
    anchor = "BMW",
    max_refinements = 0L,
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  expect_identical(result$status, "complete")

  expect_equal(result$n_requests, 2L)
  expect_equal(result$n_refinements, 0L)

  expect_setequal(
    unique(result$data$keyword),
    keywords
  )

  expect_equal(
    nrow(result$data),
    length(keywords) * 20L
  )

  expect_equal(nrow(result$factors), 2L)

  expect_equal(
    anyDuplicated(
      result$data[c("keyword", "date")]
    ),
    0L
  )

  expect_equal(
    result$data$hits_calibrated,
    result$data$hits * result$data$scale
  )
})

test_that("adaptive refinement improves measurement quality", {
  mock <- make_test_fetch()

  keywords <- c(
    "BMW",
    "Ferrari",
    "Koenigsegg",
    "Pagani",
    "Gumpert Apollo"
  )

  initial <- get_trends(
    keywords = keywords,
    max_refinements = 0L,
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  refined <- get_trends(
    keywords = keywords,
    max_refinements = 5L,
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  expect_identical(initial$status, "complete")
  expect_identical(refined$status, "complete")

  expect_gt(refined$n_refinements, 0L)

  expect_lt(
    sum(refined$preferred$needs_refinement),
    sum(initial$preferred$needs_refinement)
  )

  expect_setequal(
    unique(refined$data$keyword),
    keywords
  )

  expect_equal(
    refined$n_requests,
    length(refined$queries)
  )
})


test_that("refinement terminates when the budget is exhausted", {
  mock <- make_test_fetch()

  result <- get_trends(
    keywords = c(
      "BMW",
      "Koenigsegg",
      "Pagani",
      "Gumpert Apollo"
    ),
    max_refinements = 0L,
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  expect_identical(result$status, "complete")

  expect_identical(
    result$stop_reason,
    "refinement_budget_reached"
  )

  expect_equal(result$n_refinements, 0L)
  expect_equal(result$n_requests, 1L)

  expect_true(
    any(result$preferred$needs_refinement)
  )
})


test_that("processing stops when no refinement is available", {
  mock <- make_test_fetch(
    volumes = c(
      BMW = 100,
      Pagani = 1
    )
  )

  result <- get_trends(
    keywords = c("BMW", "Pagani"),
    max_refinements = 5L,
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  expect_identical(result$status, "complete")

  expect_identical(
    result$stop_reason,
    "no_refinement_available"
  )

  expect_equal(result$n_refinements, 0L)
})

test_that("failure of the first request returns a partial result", {
  mock <- make_test_fetch(fail_on = 1L)

  expect_warning(
    result <- get_trends(
      keywords = "BMW",
      fetch = mock$fetch,
      delay = 0,
      verbose = FALSE
    ),
    "Simulated retrieval failure"
  )

  expect_identical(result$status, "partial")

  expect_identical(
    result$stop_reason,
    "retrieval_failed"
  )

  expect_equal(result$n_requests, 0L)
  expect_equal(nrow(result$raw_data), 0L)

  expect_null(result$data)
  expect_null(result$factors)
})


test_that("successful observations survive later retrieval failures", {
  mock <- make_test_fetch(fail_on = 2L)

  keywords <- c(
    "BMW",
    "Audi",
    "Lexus",
    "Acura",
    "Ferrari",
    "Pagani"
  )

  expect_warning(
    result <- get_trends(
      keywords = keywords,
      fetch = mock$fetch,
      delay = 0,
      verbose = FALSE
    ),
    "Simulated retrieval failure"
  )

  expect_identical(result$status, "partial")
  expect_equal(result$n_requests, 1L)

  expect_gt(nrow(result$raw_data), 0L)
  expect_gt(nrow(result$data), 0L)

  expect_equal(nrow(result$factors), 1L)

  expect_setequal(
    unique(result$data$keyword),
    result$queries$q1
  )
})

test_that("empty retrieval responses are not recorded as successful", {
  mock <- make_test_fetch()

  empty_fetch <- function(...) {
    mock$fetch(...)[0, ]
  }

  expect_warning(
    result <- get_trends(
      keywords = "BMW",
      fetch = empty_fetch,
      delay = 0,
      verbose = FALSE
    ),
    "No observations returned"
  )

  expect_identical(result$status, "partial")
  expect_equal(result$n_requests, 0L)
})


test_that("responses missing requested keywords are rejected", {
  mock <- make_test_fetch()

  incomplete_fetch <- function(...) {
    mock$fetch(...) |>
      dplyr::filter(keyword == "BMW")
  }

  expect_warning(
    result <- get_trends(
      keywords = c("BMW", "Audi"),
      fetch = incomplete_fetch,
      delay = 0,
      verbose = FALSE
    ),
    "Returned keywords do not match"
  )

  expect_identical(result$status, "partial")
  expect_equal(result$n_requests, 0L)
})


test_that("duplicate retrieval observations are rejected", {
  mock <- make_test_fetch()

  duplicate_fetch <- function(...) {
    data <- mock$fetch(...)

    dplyr::bind_rows(data, data[1, ])
  }

  expect_warning(
    result <- get_trends(
      keywords = "BMW",
      fetch = duplicate_fetch,
      delay = 0,
      verbose = FALSE
    ),
    "Duplicate keyword-date"
  )

  expect_identical(result$status, "partial")
  expect_equal(result$n_requests, 0L)
})

test_that("successful retrievals are saved to a checkpoint", {
  checkpoint <- tempfile(fileext = ".rds")

  on.exit(unlink(checkpoint), add = TRUE)

  mock <- make_test_fetch()

  result <- get_trends(
    keywords = c("BMW", "Audi"),
    checkpoint = checkpoint,
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  expect_true(file.exists(checkpoint))

  state <- readRDS(checkpoint)

  expect_equal(state$config, result$config)
  expect_equal(state$queries, result$queries)

  expect_equal(
    length(state$observations),
    result$n_requests
  )

  expect_equal(
    state$n_refinements,
    result$n_refinements
  )
})


test_that("completed checkpoints do not repeat retrievals", {
  checkpoint <- tempfile(fileext = ".rds")

  on.exit(unlink(checkpoint), add = TRUE)

  mock <- make_test_fetch()

  original <- get_trends(
    keywords = c("BMW", "Audi"),
    checkpoint = checkpoint,
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  resumed <- get_trends(
    keywords = c("BMW", "Audi"),
    checkpoint = checkpoint,
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  expect_equal(length(mock$calls()), 1L)

  expect_equal(original, resumed)
})


test_that("resumption retrieves only pending queries", {
  checkpoint <- tempfile(fileext = ".rds")

  on.exit(unlink(checkpoint), add = TRUE)

  keywords <- c(
    "BMW",
    "Audi",
    "Lexus",
    "Acura",
    "Ferrari",
    "Pagani"
  )

  failing <- make_test_fetch(fail_on = 2L)

  expect_warning(
    partial <- get_trends(
      keywords = keywords,
      checkpoint = checkpoint,
      max_refinements = 0L,
      fetch = failing$fetch,
      delay = 0,
      verbose = FALSE
    ),
    "Simulated retrieval failure"
  )

  working <- make_test_fetch()

  resumed <- get_trends(
    keywords = keywords,
    checkpoint = checkpoint,
    max_refinements = 0L,
    fetch = working$fetch,
    delay = 0,
    verbose = FALSE
  )

  expect_identical(resumed$status, "complete")
  expect_equal(resumed$n_requests, 2L)

  expect_equal(length(working$calls()), 1L)

  expect_identical(
    working$calls()[[1L]],
    partial$queries$q2
  )
})

test_that("partial analytical results survive checkpoint resumption", {
  checkpoint <- tempfile(fileext = ".rds")

  on.exit(unlink(checkpoint), add = TRUE)

  keywords <- c(
    "BMW",
    "Ferrari",
    "Koenigsegg",
    "Pagani",
    "Gumpert Apollo"
  )

  first <- make_test_fetch(fail_on = 2L)

  expect_warning(
    original <- get_trends(
      keywords = keywords,
      checkpoint = checkpoint,
      fetch = first$fetch,
      delay = 0,
      verbose = FALSE
    ),
    "Simulated retrieval failure"
  )

  second <- make_test_fetch(fail_on = 1L)

  expect_warning(
    resumed <- get_trends(
      keywords = keywords,
      checkpoint = checkpoint,
      fetch = second$fetch,
      delay = 0,
      verbose = FALSE
    ),
    "Simulated retrieval failure"
  )

  expect_identical(original$status, "partial")
  expect_identical(resumed$status, "partial")

  expect_equal(original$data, resumed$data)
  expect_equal(original$factors, resumed$factors)
  expect_equal(original$preferred, resumed$preferred)

  expect_equal(
    original$n_refinements,
    resumed$n_refinements
  )
})

test_that("refinement budgets can be increased on resume", {
  checkpoint <- tempfile(fileext = ".rds")

  on.exit(unlink(checkpoint), add = TRUE)

  mock <- make_test_fetch()

  keywords <- c(
    "BMW",
    "Ferrari",
    "Koenigsegg",
    "Pagani",
    "Gumpert Apollo"
  )

  initial <- get_trends(
    keywords = keywords,
    max_refinements = 0L,
    checkpoint = checkpoint,
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  resumed <- get_trends(
    keywords = keywords,
    max_refinements = 5L,
    checkpoint = checkpoint,
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  expect_equal(initial$n_requests, 1L)
  expect_gt(resumed$n_requests, 1L)

  expect_gt(resumed$n_refinements, 0L)

  expect_lt(
    sum(resumed$preferred$needs_refinement),
    sum(initial$preferred$needs_refinement)
  )

  expect_equal(
    length(mock$calls()),
    resumed$n_requests
  )
})

test_that("incompatible checkpoint configurations are rejected", {
  checkpoint <- tempfile(fileext = ".rds")

  on.exit(unlink(checkpoint), add = TRUE)

  mock <- make_test_fetch()

  get_trends(
    keywords = "BMW",
    checkpoint = checkpoint,
    fetch = mock$fetch,
    delay = 0,
    verbose = FALSE
  )

  expect_error(
    get_trends(
      keywords = "Audi",
      checkpoint = checkpoint,
      fetch = mock$fetch,
      delay = 0,
      verbose = FALSE
    ),
    "Checkpoint configuration does not match"
  )

  expect_equal(length(mock$calls()), 1L)
})


test_that("invalid checkpoint structures are rejected", {
  checkpoint <- tempfile(fileext = ".rds")

  on.exit(unlink(checkpoint), add = TRUE)

  saveRDS(list(invalid = TRUE), checkpoint)

  mock <- make_test_fetch()

  expect_error(
    get_trends(
      keywords = "BMW",
      checkpoint = checkpoint,
      fetch = mock$fetch,
      delay = 0,
      verbose = FALSE
    ),
    "Invalid checkpoint structure"
  )

  expect_equal(length(mock$calls()), 0L)
})

test_that("invalid arguments are rejected before retrieval", {
  mock <- make_test_fetch()

  expect_error(
    get_trends(
      character(),
      fetch = mock$fetch
    ),
    "keywords"
  )

  expect_error(
    get_trends(
      "BMW",
      anchor = "Audi",
      fetch = mock$fetch
    ),
    "anchor"
  )

  expect_error(
    get_trends(
      "BMW",
      max_refinements = -1,
      fetch = mock$fetch
    ),
    "max_refinements"
  )

  expect_error(
    get_trends(
      "BMW",
      max_refinements = 1.5,
      fetch = mock$fetch
    ),
    "max_refinements"
  )

  expect_error(
    get_trends(
      "BMW",
      delay = -1,
      fetch = mock$fetch
    ),
    "delay"
  )

  expect_error(
    get_trends(
      "BMW",
      target_error = 0,
      fetch = mock$fetch
    ),
    "target_error"
  )

  expect_error(
    get_trends(
      "BMW",
      gprop = "invalid",
      fetch = mock$fetch
    ),
    "gprop"
  )

  expect_error(
    get_trends(
      "BMW",
      fetch = NULL
    ),
    "fetch must be a function"
  )

  expect_equal(length(mock$calls()), 0L)
})
