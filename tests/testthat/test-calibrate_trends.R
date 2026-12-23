calibration_fixture <- function() {
  dates <- as.Date("2026-01-01") + 0:4

  tibble::tibble(
    query = rep(c("q1", "q2"), each = 5),
    keyword = "BMW",
    date = rep(dates, times = 2),
    hits = c(
      40,
      60,
      80,
      100,
      60,
      20,
      30,
      40,
      50,
      30
    ),
    hits_status = "observed",
    is_partial = FALSE
  )
}

test_that("calibration returns the expected output structure", {
  data <- calibration_fixture()
  result <- calibrate_trends(data)

  expect_named(
    result,
    c("data", "factors", "constraints", "intervals")
  )

  expect_equal(nrow(result$data), nrow(data))
  expect_equal(nrow(result$factors), 2L)
  expect_equal(nrow(result$constraints), 1L)
  expect_equal(nrow(result$intervals), 1L)

  expect_equal(
    result$data$hits_calibrated,
    result$data$hits * result$data$scale
  )

  expect_equal(
    result$data[names(data)],
    data
  )
})


test_that("calibration recovers feasible bounds for known factors", {
  result <- calibrate_trends(calibration_fixture())

  q1 <- result$factors |>
    dplyr::filter(query == "q1")

  q2 <- result$factors |>
    dplyr::filter(query == "q2")

  expect_equal(q1$scale, 1)

  expect_true(q2$lower <= 2)
  expect_true(q2$upper >= 2)

  expect_equal(
    q2$scale,
    2,
    tolerance = 0.001
  )

  expect_true(all(result$constraints$feasible))
  expect_true(all(result$intervals$feasible))
})


test_that("alternative reference queries are supported", {
  data <- calibration_fixture()

  original <- calibrate_trends(
    data,
    reference = "q1"
  )

  alternative <- calibrate_trends(
    data,
    reference = "q2"
  )

  expect_equal(
    alternative$factors$scale[
      alternative$factors$query == "q2"
    ],
    1
  )

  reference_scale <- original$factors$scale[
    original$factors$query == "q2"
  ]

  expect_equal(
    alternative$data$hits_calibrated,
    original$data$hits_calibrated / reference_scale
  )
})

test_that("single-query observations require no calibration", {
  data <- calibration_fixture() |>
    dplyr::filter(query == "q1")

  result <- calibrate_trends(data)

  expect_equal(nrow(result$factors), 1L)
  expect_equal(result$factors$lower, 1)
  expect_equal(result$factors$upper, 1)
  expect_equal(result$factors$scale, 1)
  expect_equal(result$factors$relative_width, 0)

  expect_equal(
    result$data$hits_calibrated,
    data$hits
  )

  expect_equal(nrow(result$constraints), 0L)
  expect_equal(nrow(result$intervals), 0L)

  expect_equal(ncol(result$constraints), 7L)
  expect_equal(ncol(result$intervals), 6L)
})


test_that("single and multiple queries return consistent schemas", {
  data <- calibration_fixture()

  multiple <- calibrate_trends(data)

  single <- data |>
    dplyr::filter(query == "q1") |>
    calibrate_trends()

  expect_identical(
    names(single$constraints),
    names(multiple$constraints)
  )

  expect_identical(
    names(single$intervals),
    names(multiple$intervals)
  )

  expect_identical(
    names(single$factors),
    names(multiple$factors)
  )

  expect_identical(
    names(single$data),
    names(multiple$data)
  )
})

test_that("final observations do not influence calibration factors", {
  data <- calibration_fixture()

  original <- calibrate_trends(data)

  modified <- data |>
    dplyr::group_by(query) |>
    dplyr::mutate(
      hits = dplyr::if_else(
        date == max(date),
        100,
        hits
      )
    ) |>
    dplyr::ungroup()

  result <- calibrate_trends(modified)

  expect_equal(result$factors, original$factors)
  expect_equal(result$constraints, original$constraints)

  expect_equal(result$constraints$n, 4L)
  expect_equal(nrow(result$data), nrow(data))
})


test_that("explicitly partial observations are excluded from constraints", {
  data <- calibration_fixture() |>
    dplyr::mutate(
      is_partial = query == "q2" &
        date == as.Date("2026-01-02"),
      hits = dplyr::if_else(
        is_partial,
        100,
        hits
      )
    )

  result <- calibrate_trends(data)

  expect_equal(result$constraints$n, 3L)
  expect_true(all(result$intervals$feasible))

  expect_equal(nrow(result$data), nrow(data))
  expect_equal(sum(result$data$is_partial), 1L)
})


test_that("calibration supports data without partial flags", {
  data <- calibration_fixture()

  original <- calibrate_trends(data)

  result <- data |>
    dplyr::select(-is_partial) |>
    calibrate_trends()

  expect_equal(result$factors, original$factors)
  expect_equal(result$constraints, original$constraints)
})

test_that("constraints are intersected across shared keywords", {
  bmw <- calibration_fixture()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      hits = hits / 2
    )

  data <- dplyr::bind_rows(bmw, audi)

  result <- calibrate_trends(data)

  expect_equal(nrow(result$constraints), 2L)
  expect_equal(nrow(result$intervals), 1L)
  expect_equal(result$intervals$n_anchors, 2L)

  expect_equal(
    result$intervals$lower,
    max(result$constraints$lower_bound)
  )

  expect_equal(
    result$intervals$upper,
    min(result$constraints$upper_bound)
  )
})


test_that("contradictory shared keywords are rejected", {
  bmw <- calibration_fixture()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      hits = dplyr::if_else(
        query == "q2",
        hits * 2,
        hits
      )
    )

  data <- dplyr::bind_rows(bmw, audi)

  expect_error(
    calibrate_trends(data),
    "pairwise intervals are infeasible"
  )
})

test_that("calibration propagates through intermediate queries", {
  dates <- as.Date("2026-01-01") + 0:4

  data <- tibble::tibble(
    query = rep(
      c("q1", "q2", "q2", "q3"),
      each = 5
    ),
    keyword = rep(
      c("BMW", "BMW", "Ferrari", "Ferrari"),
      each = 5
    ),
    date = rep(dates, times = 4),
    hits = c(
      40,
      60,
      80,
      100,
      60,
      20,
      30,
      40,
      50,
      30,
      20,
      40,
      60,
      80,
      40,
      10,
      20,
      30,
      40,
      20
    ),
    hits_status = "observed"
  )

  result <- calibrate_trends(data)

  expect_equal(nrow(result$factors), 3L)
  expect_equal(nrow(result$intervals), 2L)

  true_scale <- c(q1 = 1, q2 = 2, q3 = 4)

  actual <- unname(
    true_scale[result$factors$query]
  )

  expect_true(all(result$factors$lower <= actual))
  expect_true(all(result$factors$upper >= actual))

  expect_equal(
    result$factors$scale,
    actual,
    tolerance = 0.001
  )
})

test_that("queries without usable overlaps are rejected", {
  data <- calibration_fixture() |>
    dplyr::mutate(
      keyword = dplyr::if_else(
        query == "q2",
        "Audi",
        keyword
      )
    )

  expect_error(
    calibrate_trends(data),
    "No usable calibration constraints"
  )
})


test_that("queries absent from the constraint network are identified", {
  data <- calibration_fixture()

  disconnected <- data |>
    dplyr::filter(query == "q1") |>
    dplyr::mutate(
      query = "q3",
      keyword = "Audi"
    )

  data <- dplyr::bind_rows(data, disconnected)

  expect_error(
    calibrate_trends(data),
    "Unable to calibrate queries: q3"
  )
})

test_that("missing and censored observations are retained", {
  data <- calibration_fixture() |>
    dplyr::mutate(
      hits = dplyr::case_when(
        query == "q2" &
          date == as.Date("2026-01-01") ~ NA_real_,
        query == "q2" &
          date == as.Date("2026-01-02") ~ 0.5,
        TRUE ~ hits
      ),
      hits_status = dplyr::case_when(
        is.na(hits) ~ "missing",
        hits == 0.5 ~ "censored",
        TRUE ~ "observed"
      )
    )

  result <- calibrate_trends(data)

  expect_equal(result$constraints$n, 2L)

  missing <- result$data |>
    dplyr::filter(hits_status == "missing")

  censored <- result$data |>
    dplyr::filter(hits_status == "censored")

  expect_true(is.na(missing$hits_calibrated))

  expect_equal(
    censored$hits_calibrated,
    0.5 * censored$scale
  )
})


test_that("calibrated values may exceed 100", {
  data <- calibration_fixture() |>
    dplyr::mutate(
      hits = dplyr::if_else(
        query == "q2" &
          date == max(date),
        100,
        hits
      )
    )

  result <- calibrate_trends(data)

  expect_gt(
    max(result$data$hits_calibrated),
    100
  )
})

test_that("invalid calibration inputs are rejected", {
  data <- calibration_fixture()

  expect_error(
    calibrate_trends(data.frame(x = 1)),
    "Missing required columns"
  )

  expect_error(
    calibrate_trends(data[0, ]),
    "No observations"
  )

  expect_error(
    calibrate_trends(data, reference = "q3"),
    "Reference query not found"
  )

  expect_error(
    calibrate_trends(data, reference = c("q1", "q2")),
    "reference must be"
  )

  expect_error(
    calibrate_trends(
      dplyr::bind_rows(data, data[1, ])
    ),
    "Duplicate"
  )

  expect_error(
    calibrate_trends(
      dplyr::mutate(data, hits = -1)
    ),
    "between 0 and 100"
  )

  expect_error(
    calibrate_trends(
      dplyr::mutate(data, hits_status = "unknown")
    ),
    "Invalid hits_status"
  )

  expect_error(
    calibrate_trends(
      dplyr::mutate(data, scale = 1)
    ),
    "already contains calibration columns"
  )
})
