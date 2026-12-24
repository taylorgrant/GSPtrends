refinement_fixture <- function() {
  data <- tibble::tibble(
    query = "q1",
    keyword = rep(
      c(
        "BMW",
        "Ferrari",
        "Pagani",
        "Koenigsegg",
        "Gumpert Apollo"
      ),
      each = 5
    ),
    date = rep(
      as.Date("2026-01-01") + 0:4,
      times = 5
    ),
    hits = rep(
      c(80, 20, 2, 3, 1),
      each = 5
    ),
    hits_status = "observed",
    scale = 1
  ) |>
    dplyr::mutate(
      hits_calibrated = hits * scale
    )

  list(
    data = data,
    quality = assess_quality(data),
    queries = list(
      q1 = unique(data$keyword)
    )
  )
}

test_that("refinement selects the smallest viable anchor", {
  fixture <- refinement_fixture()

  result <- refine_queries(
    fixture$data,
    fixture$quality,
    fixture$queries
  )

  expect_named(result, "q2")

  expect_identical(
    result$q2,
    c("Koenigsegg", "Pagani", "Gumpert Apollo")
  )
})


test_that("refinement respects minimum anchor resolution", {
  fixture <- refinement_fixture()

  result <- refine_queries(
    fixture$data,
    fixture$quality,
    fixture$queries,
    min_anchor_hits = 5
  )

  expect_identical(
    result$q2,
    c(
      "Ferrari",
      "Koenigsegg",
      "Pagani",
      "Gumpert Apollo"
    )
  )
})


test_that("refinement respects maximum query capacity", {
  fixture <- refinement_fixture()

  result <- refine_queries(
    fixture$data,
    fixture$quality,
    fixture$queries,
    max_keywords = 2L
  )

  expect_identical(
    result$q2,
    c("Koenigsegg", "Pagani")
  )

  expect_lte(length(result$q2), 2L)
})

test_that("no refinement is proposed when all sources are adequate", {
  fixture <- refinement_fixture()

  data <- fixture$data |>
    dplyr::mutate(
      hits = 50,
      hits_calibrated = hits * scale
    )

  result <- refine_queries(
    data,
    assess_quality(data),
    fixture$queries
  )

  expect_null(result)
})


test_that("no refinement is proposed without viable anchors", {
  fixture <- refinement_fixture()

  result <- refine_queries(
    fixture$data,
    fixture$quality,
    fixture$queries,
    min_anchor_hits = 100
  )

  expect_null(result)
})


test_that("refinement does not propose a query containing only an anchor", {
  fixture <- refinement_fixture()

  data <- fixture$data |>
    dplyr::filter(keyword == "Koenigsegg")

  result <- refine_queries(
    data,
    assess_quality(data),
    list(q1 = "Koenigsegg")
  )

  expect_null(result)
})


test_that("empty quality tables return no refinement", {
  fixture <- refinement_fixture()

  result <- refine_queries(
    fixture$data,
    fixture$quality[0, ],
    fixture$queries
  )

  expect_null(result)
})

test_that("previous low-volume queries prevent redundant refinement", {
  fixture <- refinement_fixture()

  queries <- c(
    fixture$queries,
    list(
      q2 = c(
        "Koenigsegg",
        "Pagani",
        "Gumpert Apollo"
      )
    )
  )

  result <- refine_queries(
    fixture$data,
    fixture$quality,
    queries
  )

  expect_null(result)
})


test_that("previous query keyword ordering does not affect refinement", {
  fixture <- refinement_fixture()

  queries <- c(
    fixture$queries,
    list(
      q2 = c(
        "Gumpert Apollo",
        "Pagani",
        "Koenigsegg"
      )
    )
  )

  result <- refine_queries(
    fixture$data,
    fixture$quality,
    queries
  )

  expect_null(result)
})


test_that("generated query identifiers do not collide", {
  fixture <- refinement_fixture()

  queries <- list(
    q1 = fixture$queries$q1,
    q3 = "BMW"
  )

  result <- refine_queries(
    fixture$data,
    fixture$quality,
    queries
  )

  expect_named(result, "q4")
})

test_that("anchors with excessive missingness are excluded", {
  fixture <- refinement_fixture()

  data <- fixture$data |>
    dplyr::mutate(
      hits = dplyr::if_else(
        keyword == "Koenigsegg" &
          date == min(date),
        NA_real_,
        hits
      ),
      hits_status = dplyr::if_else(
        is.na(hits),
        "missing",
        "observed"
      ),
      hits_calibrated = hits * scale
    )

  result <- refine_queries(
    data,
    assess_quality(data),
    fixture$queries
  )

  expect_identical(result$q2[1], "Ferrari")
})


test_that("anchors with excessive censoring are excluded", {
  fixture <- refinement_fixture()

  data <- fixture$data |>
    dplyr::mutate(
      hits = dplyr::if_else(
        keyword == "Koenigsegg" &
          date == min(date),
        0.5,
        hits
      ),
      hits_status = dplyr::if_else(
        hits == 0.5,
        "censored",
        "observed"
      ),
      hits_calibrated = hits * scale
    )

  result <- refine_queries(
    data,
    assess_quality(data),
    fixture$queries
  )

  expect_identical(result$q2[1], "Ferrari")
})

test_that("unavailable keywords remain eligible refinement targets", {
  fixture <- refinement_fixture()

  data <- fixture$data |>
    dplyr::mutate(
      hits = dplyr::if_else(
        keyword == "Gumpert Apollo",
        NA_real_,
        hits
      ),
      hits_status = dplyr::if_else(
        is.na(hits),
        "missing",
        "observed"
      ),
      hits_calibrated = hits * scale
    )

  result <- refine_queries(
    data,
    assess_quality(data),
    fixture$queries
  )

  expect_true("Gumpert Apollo" %in% result$q2)

  expect_identical(result$q2[1], "Koenigsegg")
})


test_that("missing previous query volumes are handled without warnings", {
  fixture <- refinement_fixture()

  data <- fixture$data |>
    dplyr::mutate(
      hits = dplyr::if_else(
        keyword == "Gumpert Apollo",
        NA_real_,
        hits
      ),
      hits_status = dplyr::if_else(
        is.na(hits),
        "missing",
        "observed"
      ),
      hits_calibrated = hits * scale
    )

  queries <- c(
    fixture$queries,
    list(q2 = "Gumpert Apollo")
  )

  expect_no_warning(
    result <- refine_queries(
      data,
      assess_quality(data),
      queries
    )
  )

  expect_identical(
    result$q3,
    c("Koenigsegg", "Pagani")
  )
})

test_that("refinement is invariant to input row ordering", {
  fixture <- refinement_fixture()

  set.seed(42)

  original <- refine_queries(
    fixture$data,
    fixture$quality,
    fixture$queries
  )

  reordered <- refine_queries(
    fixture$data[
      sample.int(nrow(fixture$data)),
    ],
    fixture$quality[
      sample.int(nrow(fixture$quality)),
    ],
    fixture$queries
  )

  expect_identical(original, reordered)
})

test_that("invalid refinement inputs are rejected", {
  fixture <- refinement_fixture()

  expect_error(
    refine_queries(
      data.frame(x = 1),
      fixture$quality,
      fixture$queries
    ),
    "calibrated_data must contain"
  )

  expect_error(
    refine_queries(
      fixture$data,
      data.frame(x = 1),
      fixture$queries
    ),
    "quality must contain"
  )

  expect_error(
    refine_queries(
      fixture$data,
      fixture$quality,
      fixture$queries,
      max_keywords = 6L
    ),
    "max_keywords"
  )

  expect_error(
    refine_queries(
      fixture$data,
      fixture$quality,
      fixture$queries,
      max_keywords = 2.5
    ),
    "max_keywords"
  )

  expect_error(
    refine_queries(
      fixture$data,
      fixture$quality,
      fixture$queries,
      min_anchor_hits = 0
    ),
    "min_anchor_hits"
  )

  expect_error(
    refine_queries(
      fixture$data,
      fixture$quality,
      unname(fixture$queries)
    ),
    "unique, non-empty names"
  )

  expect_error(
    refine_queries(
      fixture$data,
      dplyr::bind_rows(
        fixture$quality,
        fixture$quality[1, ]
      ),
      fixture$queries
    ),
    "one row per query-keyword"
  )
})

test_that("successful refinement eliminates further query requests", {
  fixture <- refinement_fixture()

  refined <- tibble::tibble(
    query = "q2",
    keyword = rep(
      c(
        "Koenigsegg",
        "Pagani",
        "Gumpert Apollo"
      ),
      each = 5
    ),
    date = rep(
      as.Date("2026-01-01") + 0:4,
      times = 3
    ),
    hits = rep(
      c(90, 60, 30),
      each = 5
    ),
    hits_status = "observed",
    scale = 1 / 30
  ) |>
    dplyr::mutate(
      hits_calibrated = hits * scale
    )

  data <- dplyr::bind_rows(
    fixture$data,
    refined
  )

  quality <- assess_quality(data)

  queries <- c(
    fixture$queries,
    list(
      q2 = unique(refined$keyword)
    )
  )

  result <- refine_queries(
    data,
    quality,
    queries
  )

  expect_null(result)
})
