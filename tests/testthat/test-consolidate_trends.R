consolidation_fixture <- function() {
  dates <- as.Date("2026-01-01") + 0:4

  tibble::tibble(
    query = rep(c("q1", "q2"), each = 5),
    keyword = "BMW",
    date = rep(dates, times = 2),
    hits = c(
      20,
      30,
      40,
      50,
      30,
      40,
      60,
      80,
      100,
      60
    ),
    hits_status = "observed",
    scale = rep(c(2, 1), each = 5)
  ) |>
    dplyr::mutate(
      hits_calibrated = hits * scale
    )
}

test_that("consolidation returns the expected output structure", {
  result <- consolidate_trends(
    consolidation_fixture()
  )

  expect_named(
    result,
    c("data", "sources", "preferred")
  )

  expect_equal(nrow(result$data), 5L)
  expect_equal(nrow(result$sources), 2L)
  expect_equal(nrow(result$preferred), 1L)

  expect_equal(sum(result$sources$selected), 1L)

  expect_equal(
    result$sources$quantization_step,
    result$sources$scale
  )

  expect_equal(
    result$sources$max_rounding_error,
    result$sources$scale / 2
  )
})


test_that("sources with finer measurement resolution are preferred", {
  result <- consolidate_trends(
    consolidation_fixture()
  )

  expect_identical(result$preferred$query, "q2")
  expect_equal(result$preferred$scale, 1)
  expect_equal(result$preferred$source_rank, 1L)

  expect_true(all(result$data$query == "q2"))
})

test_that("available sources take precedence over unavailable sources", {
  data <- consolidation_fixture() |>
    dplyr::mutate(
      hits = dplyr::if_else(
        query == "q2",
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

  result <- consolidate_trends(data)

  expect_identical(result$preferred$query, "q1")
  expect_true(all(result$data$query == "q1"))
})


test_that("excessive missingness can outweigh finer resolution", {
  data <- consolidation_fixture() |>
    dplyr::mutate(
      hits = dplyr::if_else(
        query == "q2" &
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

  result <- consolidate_trends(
    data,
    max_pct_missing = 0.05
  )

  expect_identical(result$preferred$query, "q1")
})


test_that("missingness thresholds affect source selection", {
  data <- consolidation_fixture() |>
    dplyr::mutate(
      hits = dplyr::if_else(
        query == "q2" &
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

  strict <- consolidate_trends(
    data,
    max_pct_missing = 0.05
  )

  relaxed <- consolidate_trends(
    data,
    max_pct_missing = 0.25
  )

  expect_identical(strict$preferred$query, "q1")
  expect_identical(relaxed$preferred$query, "q2")
})

test_that("consolidation retains complete preferred source series", {
  data <- consolidation_fixture() |>
    dplyr::mutate(
      hits = dplyr::if_else(
        query == "q2" &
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

  result <- consolidate_trends(
    data,
    max_pct_missing = 0.25
  )

  expect_true(all(result$data$query == "q2"))
  expect_equal(nrow(result$data), 5L)

  # Missing observations are not filled from another query
  expect_equal(sum(is.na(result$data$hits)), 1L)

  expected <- data |>
    dplyr::filter(query == "q2") |>
    dplyr::arrange(keyword, date)

  expect_equal(result$data, expected)
})

test_that("source selection occurs independently for each keyword", {
  bmw <- consolidation_fixture()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      hits = dplyr::if_else(
        query == "q2",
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

  result <- dplyr::bind_rows(bmw, audi) |>
    consolidate_trends()

  expect_equal(nrow(result$preferred), 2L)

  expect_identical(
    result$preferred$query[
      result$preferred$keyword == "BMW"
    ],
    "q2"
  )

  expect_identical(
    result$preferred$query[
      result$preferred$keyword == "Audi"
    ],
    "q1"
  )

  expect_equal(
    anyDuplicated(result$data[c("keyword", "date")]),
    0L
  )
})


test_that("keywords with only one source are retained", {
  data <- consolidation_fixture() |>
    dplyr::filter(query == "q1")

  result <- consolidate_trends(data)

  expect_equal(result$data, data)
  expect_equal(nrow(result$preferred), 1L)
  expect_equal(result$preferred$source_rank, 1L)
  expect_true(result$preferred$selected)
})


test_that("inadequate sources are retained when no alternative exists", {
  data <- consolidation_fixture() |>
    dplyr::filter(query == "q1") |>
    dplyr::mutate(
      hits = 1,
      hits_calibrated = hits * scale
    )

  result <- consolidate_trends(data)

  expect_equal(nrow(result$data), nrow(data))
  expect_equal(nrow(result$preferred), 1L)
  expect_true(result$preferred$needs_refinement)
})

test_that("equivalent sources are resolved by query identifier", {
  data <- consolidation_fixture() |>
    dplyr::mutate(
      hits = hits_calibrated,
      scale = 1
    )

  result <- consolidate_trends(data)

  expect_identical(result$preferred$query, "q1")
})


test_that("source selection is invariant to observation ordering", {
  data <- consolidation_fixture()

  set.seed(42)

  original <- consolidate_trends(data)

  reordered <- consolidate_trends(
    data[sample.int(nrow(data)), ]
  )

  expect_equal(original$preferred, reordered$preferred)
  expect_equal(original$data, reordered$data)
})

test_that("invalid consolidation inputs are rejected", {
  data <- consolidation_fixture()

  expect_error(
    consolidate_trends(data.frame(x = 1)),
    "Missing required columns"
  )

  expect_error(
    consolidate_trends(data[0, ]),
    "No observations"
  )

  expect_error(
    consolidate_trends(
      dplyr::bind_rows(data, data[1, ])
    ),
    "Duplicate"
  )

  expect_error(
    consolidate_trends(
      dplyr::mutate(data, scale = 0)
    ),
    "finite and positive"
  )

  expect_error(
    consolidate_trends(
      dplyr::mutate(data, scale = NA_real_)
    ),
    "finite and positive"
  )

  expect_error(
    consolidate_trends(
      dplyr::mutate(data, scale = Inf)
    ),
    "finite and positive"
  )
})


test_that("inconsistent scaling factors within queries are rejected", {
  data <- consolidation_fixture()

  data$scale[1] <- 3

  expect_error(
    consolidate_trends(data),
    "exactly one scaling factor"
  )
})

test_that("calibrated observations can be consolidated directly", {
  raw <- consolidation_fixture() |>
    dplyr::select(-scale, -hits_calibrated)

  calibrated <- calibrate_trends(raw)

  result <- consolidate_trends(calibrated$data)

  expect_equal(nrow(result$data), 5L)
  expect_equal(nrow(result$sources), 2L)
  expect_equal(nrow(result$preferred), 1L)

  expect_identical(result$preferred$query, "q2")

  expect_equal(
    result$data$hits_calibrated,
    result$data$hits * result$data$scale
  )
})
