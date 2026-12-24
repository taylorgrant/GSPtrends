quality_fixture <- function(
  hits,
  hits_status = NULL,
  query = "q1",
  keyword = "BMW"
) {
  if (is.null(hits_status)) {
    hits_status <- dplyr::case_when(
      is.na(hits) ~ "missing",
      hits == 0 ~ "reported_zero",
      hits > 0 & hits < 1 ~ "censored",
      TRUE ~ "observed"
    )
  }

  tibble::tibble(
    query = query,
    keyword = keyword,
    hits = hits,
    hits_status = hits_status
  )
}

test_that("measurement quality metrics are calculated correctly", {
  data <- quality_fixture(
    c(10, 20, 30, 40, 50)
  )

  result <- assess_quality(data)

  expect_equal(nrow(result), 1L)
  expect_equal(result$n, 5L)
  expect_equal(result$mean_hits, 30)
  expect_equal(result$max_hits, 50)
  expect_equal(result$n_distinct_hits, 5L)

  expect_equal(result$pct_zero, 0)
  expect_equal(result$pct_censored, 0)
  expect_equal(result$pct_missing, 0)

  expect_equal(
    result$relative_quantization_rmse,
    1 / (sqrt(12) * 30)
  )

  expect_identical(result$quality, "adequate")
  expect_false(result$needs_refinement)
})


test_that("measurement proportions use a common denominator", {
  data <- quality_fixture(
    c(10, 20, 0, 0.5, NA_real_)
  )

  result <- assess_quality(data)

  expect_equal(result$n, 5L)
  expect_equal(result$pct_zero, 0.2)
  expect_equal(result$pct_censored, 0.2)
  expect_equal(result$pct_missing, 0.2)

  expect_equal(
    result$mean_hits,
    mean(c(10, 20, 0, 0.5))
  )

  expect_equal(result$n_distinct_hits, 4L)
})

test_that("fully missing series are unavailable", {
  data <- quality_fixture(
    rep(NA_real_, 10)
  )

  result <- assess_quality(data)

  expect_identical(result$quality, "unavailable")
  expect_true(result$needs_refinement)

  expect_identical(result$mean_hits, NA_real_)
  expect_identical(result$max_hits, NA_real_)

  expect_equal(result$n_distinct_hits, 0L)
  expect_equal(result$pct_missing, 1)
  expect_equal(result$relative_quantization_rmse, Inf)
})


test_that("all-zero series are unresolved", {
  result <- quality_fixture(rep(0, 10)) |>
    assess_quality()

  expect_identical(result$quality, "unresolved")
  expect_true(result$needs_refinement)

  expect_equal(result$mean_hits, 0)
  expect_equal(result$max_hits, 0)
  expect_equal(result$pct_zero, 1)
  expect_equal(result$relative_quantization_rmse, Inf)
})


test_that("excessive missingness produces incomplete quality", {
  result <- quality_fixture(
    c(rep(50, 9), NA_real_)
  ) |>
    assess_quality()

  expect_identical(result$quality, "incomplete")
  expect_equal(result$pct_missing, 0.1)
  expect_true(result$needs_refinement)
})


test_that("excessive reported zeros produce low resolution", {
  result <- quality_fixture(
    c(rep(50, 9), 0)
  ) |>
    assess_quality()

  expect_identical(result$quality, "low_resolution")
  expect_equal(result$pct_zero, 0.1)

  expect_lt(result$relative_quantization_rmse, 0.05)
  expect_true(result$needs_refinement)
})


test_that("excessive censoring produces low resolution", {
  result <- quality_fixture(
    c(rep(50, 9), 0.5)
  ) |>
    assess_quality()

  expect_identical(result$quality, "low_resolution")
  expect_equal(result$pct_censored, 0.1)

  expect_lt(result$relative_quantization_rmse, 0.05)
  expect_true(result$needs_refinement)
})


test_that("excessive quantization error produces low resolution", {
  result <- quality_fixture(rep(5, 10)) |>
    assess_quality()

  expect_identical(result$quality, "low_resolution")

  expect_gt(
    result$relative_quantization_rmse,
    0.05
  )

  expect_true(result$needs_refinement)
})


test_that("adequate measurement resolution passes quality checks", {
  result <- quality_fixture(rep(6, 10)) |>
    assess_quality()

  expect_identical(result$quality, "adequate")

  expect_lt(
    result$relative_quantization_rmse,
    0.05
  )

  expect_false(result$needs_refinement)
})

test_that("unresolved quality takes precedence over missingness", {
  result <- quality_fixture(
    c(rep(0, 5), rep(NA_real_, 5))
  ) |>
    assess_quality()

  expect_identical(result$quality, "unresolved")
  expect_equal(result$pct_missing, 0.5)
})


test_that("incomplete quality takes precedence over low resolution", {
  result <- quality_fixture(
    c(rep(1, 5), rep(NA_real_, 5))
  ) |>
    assess_quality()

  expect_identical(result$quality, "incomplete")

  expect_gt(
    result$relative_quantization_rmse,
    0.05
  )
})

test_that("measurement quality thresholds are inclusive", {
  data <- quality_fixture(
    c(rep(50, 17), 0, 0.5, NA_real_)
  )

  result <- assess_quality(
    data,
    max_pct_zero = 0.05,
    max_pct_censored = 0.05,
    max_pct_missing = 0.05
  )

  expect_equal(result$pct_zero, 0.05)
  expect_equal(result$pct_censored, 0.05)
  expect_equal(result$pct_missing, 0.05)

  expect_identical(result$quality, "adequate")
})


test_that("quantization RMSE threshold is inclusive", {
  data <- quality_fixture(rep(10, 10))

  threshold <- 1 / (sqrt(12) * 10)

  result <- assess_quality(
    data,
    target_error = threshold
  )

  expect_identical(result$quality, "adequate")
})


test_that("relaxing quality thresholds can eliminate refinement", {
  data <- quality_fixture(rep(5, 10))

  strict <- assess_quality(
    data,
    target_error = 0.05
  )

  relaxed <- assess_quality(
    data,
    target_error = 0.06
  )

  expect_true(strict$needs_refinement)
  expect_false(relaxed$needs_refinement)
})


test_that("zero missingness tolerance is supported", {
  data <- quality_fixture(
    c(rep(50, 99), NA_real_)
  )

  result <- assess_quality(
    data,
    max_pct_missing = 0
  )

  expect_identical(result$quality, "incomplete")
})

test_that("quality is assessed independently by query and keyword", {
  data <- dplyr::bind_rows(
    quality_fixture(
      rep(50, 10),
      query = "q1",
      keyword = "BMW"
    ),
    quality_fixture(
      rep(1, 10),
      query = "q1",
      keyword = "Ferrari"
    ),
    quality_fixture(
      rep(20, 10),
      query = "q2",
      keyword = "Ferrari"
    )
  )

  result <- assess_quality(data)

  expect_equal(nrow(result), 3L)

  expect_identical(
    result$quality[
      result$query == "q1" &
        result$keyword == "BMW"
    ],
    "adequate"
  )

  expect_identical(
    result$quality[
      result$query == "q1" &
        result$keyword == "Ferrari"
    ],
    "low_resolution"
  )

  expect_identical(
    result$quality[
      result$query == "q2" &
        result$keyword == "Ferrari"
    ],
    "adequate"
  )
})


test_that("calibration factors do not affect quality assessment", {
  data <- quality_fixture(c(10, 20, 30, 40))

  original <- assess_quality(data)

  calibrated <- data |>
    dplyr::mutate(
      scale = 10,
      hits_calibrated = hits * scale
    ) |>
    assess_quality()

  expect_equal(original, calibrated)
})


test_that("few distinct values do not imply inadequate quality", {
  result <- quality_fixture(rep(50, 100)) |>
    assess_quality()

  expect_equal(result$n_distinct_hits, 1L)
  expect_identical(result$quality, "adequate")
})

test_that("invalid quality assessment inputs are rejected", {
  data <- quality_fixture(c(10, 20, 30))

  expect_error(
    assess_quality(data.frame(x = 1)),
    "Missing required columns"
  )

  expect_error(
    assess_quality(data[0, ]),
    "No observations"
  )

  expect_error(
    assess_quality(
      dplyr::mutate(data, hits = -1)
    ),
    "between 0 and 100"
  )

  expect_error(
    assess_quality(
      dplyr::mutate(data, hits = Inf)
    ),
    "between 0 and 100"
  )

  expect_error(
    assess_quality(
      dplyr::mutate(data, hits_status = "unknown")
    ),
    "Invalid hits_status"
  )

  expect_error(
    assess_quality(
      dplyr::mutate(data, hits_status = NA_character_)
    ),
    "Invalid hits_status"
  )
})


test_that("inconsistent measurement statuses are rejected", {
  expect_error(
    assess_quality(
      quality_fixture(NA_real_, "observed")
    ),
    "inconsistent"
  )

  expect_error(
    assess_quality(
      quality_fixture(10, "missing")
    ),
    "inconsistent"
  )

  expect_error(
    assess_quality(
      quality_fixture(10, "reported_zero")
    ),
    "inconsistent"
  )

  expect_error(
    assess_quality(
      quality_fixture(10, "censored")
    ),
    "inconsistent"
  )

  expect_error(
    assess_quality(
      quality_fixture(0, "observed")
    ),
    "inconsistent"
  )
})


test_that("invalid quality thresholds are rejected", {
  data <- quality_fixture(c(10, 20, 30))

  expect_error(
    assess_quality(data, target_error = 0),
    "finite positive"
  )

  expect_error(
    assess_quality(data, target_error = NA_real_),
    "finite positive"
  )

  expect_error(
    assess_quality(data, target_error = Inf),
    "finite positive"
  )

  expect_error(
    assess_quality(data, max_pct_zero = -0.1),
    "max_pct_zero"
  )

  expect_error(
    assess_quality(data, max_pct_censored = 1.1),
    "max_pct_censored"
  )

  expect_error(
    assess_quality(data, max_pct_missing = NA_real_),
    "max_pct_missing"
  )

  expect_error(
    assess_quality(data, max_pct_missing = c(0.05, 0.1)),
    "max_pct_missing"
  )
})
