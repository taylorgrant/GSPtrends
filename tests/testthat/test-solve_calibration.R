test_that("a two-query network produces correct calibration factors", {
  intervals <- tibble::tibble(
    reference = "q1",
    target = "q2",
    lower = 1.9,
    upper = 2.1,
    feasible = TRUE
  )

  result <- solve_calibration(intervals)

  q1 <- result[result$query == "q1", ]
  q2 <- result[result$query == "q2", ]

  expect_equal(q1$lower, 1)
  expect_equal(q1$upper, 1)
  expect_equal(q1$scale, 1)
  expect_equal(q1$relative_width, 0)

  expect_equal(q2$lower, 1.9)
  expect_equal(q2$upper, 2.1)
  expect_equal(q2$scale, sqrt(1.9 * 2.1))

  expect_equal(
    q2$relative_width,
    (2.1 - 1.9) / sqrt(1.9 * 2.1)
  )
})


test_that("alternative reference queries are supported", {
  intervals <- tibble::tibble(
    reference = "q1",
    target = "q2",
    lower = 1.9,
    upper = 2.1,
    feasible = TRUE
  )

  result <- solve_calibration(
    intervals,
    reference = "q2"
  )

  q1 <- result[result$query == "q1", ]
  q2 <- result[result$query == "q2", ]

  expect_equal(q2$scale, 1)
  expect_equal(q1$lower, 1 / 2.1)
  expect_equal(q1$upper, 1 / 1.9)
  expect_equal(q1$scale, 1 / sqrt(1.9 * 2.1))
})


test_that("exact calibration intervals are supported", {
  intervals <- tibble::tibble(
    reference = "q1",
    target = "q2",
    lower = 2,
    upper = 2,
    feasible = TRUE
  )

  result <- solve_calibration(intervals)

  expect_equal(
    result$scale[match(c("q1", "q2"), result$query)],
    c(1, 2)
  )

  expect_equal(result$relative_width, c(0, 0))
})

test_that("indirect calibration propagates through query chains", {
  intervals <- tibble::tibble(
    reference = c("q1", "q2"),
    target = c("q2", "q3"),
    lower = c(1.9, 2.9),
    upper = c(2.1, 3.1),
    feasible = TRUE
  )

  result <- solve_calibration(intervals)

  q3 <- result[result$query == "q3", ]

  expect_equal(q3$lower, 1.9 * 2.9)
  expect_equal(q3$upper, 2.1 * 3.1)

  expect_equal(
    q3$scale,
    sqrt((1.9 * 2.9) * (2.1 * 3.1))
  )
})


test_that("redundant constraints tighten feasible intervals", {
  intervals <- tibble::tibble(
    reference = c("q1", "q2", "q1"),
    target = c("q2", "q3", "q3"),
    lower = c(1.9, 1.9, 3.9),
    upper = c(2.1, 2.1, 4.1),
    feasible = TRUE
  )

  result <- solve_calibration(intervals)

  q3 <- result[result$query == "q3", ]

  expect_equal(q3$lower, 3.9)
  expect_equal(q3$upper, 4.1)
})


test_that("indirect constraints can tighten direct calibration bounds", {
  intervals <- tibble::tibble(
    reference = c("q1", "q2", "q1"),
    target = c("q2", "q3", "q3"),
    lower = c(1, 2, 6),
    upper = c(10, 3, 8),
    feasible = TRUE
  )

  result <- solve_calibration(intervals)

  q2 <- result[result$query == "q2", ]

  expect_equal(q2$lower, 6 / 3)
  expect_equal(q2$upper, 8 / 2)
})

test_that("invalid calibration inputs are rejected", {
  intervals <- tibble::tibble(
    reference = "q1",
    target = "q2",
    lower = 1.9,
    upper = 2.1,
    feasible = TRUE
  )

  expect_error(
    solve_calibration(data.frame(x = 1)),
    "intervals must contain"
  )

  expect_error(
    solve_calibration(intervals[0, ]),
    "No calibration intervals"
  )

  expect_error(
    solve_calibration(intervals, reference = NA),
    "reference must be"
  )

  expect_error(
    solve_calibration(
      dplyr::mutate(intervals, lower = 0)
    ),
    "finite, positive and ordered"
  )

  expect_error(
    solve_calibration(
      dplyr::mutate(intervals, upper = Inf)
    ),
    "finite, positive and ordered"
  )

  expect_error(
    solve_calibration(
      dplyr::mutate(intervals, feasible = NA)
    ),
    "non-missing logical"
  )

  expect_error(
    solve_calibration(
      dplyr::mutate(intervals, target = "q1")
    ),
    "distinct queries"
  )
})

test_that("calibration recovers feasible bounds for known factors", {
  set.seed(42)

  true_scale <- c(
    q1 = 1,
    q2 = 2,
    q3 = 0.5,
    q4 = 5,
    q5 = 10
  )

  pairs <- utils::combn(
    names(true_scale),
    2,
    simplify = FALSE
  )

  intervals <- purrr::map_dfr(
    pairs,
    function(p) {
      ratio <- unname(
        true_scale[p[2]] / true_scale[p[1]]
      )

      tibble::tibble(
        reference = p[1],
        target = p[2],
        lower = ratio * stats::runif(1, 0.9, 0.99),
        upper = ratio * stats::runif(1, 1.01, 1.1),
        feasible = TRUE
      )
    }
  )

  result <- solve_calibration(intervals)

  actual <- unname(true_scale[result$query])

  # True factors fall within feasible bounds
  expect_true(all(result$lower <= actual))
  expect_true(all(result$upper >= actual))

  # Selected factors fall within feasible bounds
  expect_true(all(result$scale >= result$lower))
  expect_true(all(result$scale <= result$upper))

  # Reference factor is fixed at 1
  expect_equal(
    result$scale[result$query == "q1"],
    1
  )

  # Selected factors satisfy every original constraint
  estimated <- stats::setNames(
    result$scale,
    result$query
  )

  ratios <-
    estimated[intervals$target] /
    estimated[intervals$reference]

  tolerance <- sqrt(.Machine$double.eps)

  expect_true(
    all(log(ratios) >= log(intervals$lower) - tolerance)
  )

  expect_true(
    all(log(ratios) <= log(intervals$upper) + tolerance)
  )
})

test_that("calibration is invariant to constraint row ordering", {
  intervals <- tibble::tibble(
    reference = c("q1", "q2", "q1"),
    target = c("q2", "q3", "q3"),
    lower = c(1.9, 1.9, 3.9),
    upper = c(2.1, 2.1, 4.1),
    feasible = TRUE
  )

  original <- solve_calibration(intervals) |>
    dplyr::arrange(query)

  reordered <- solve_calibration(
    intervals[c(3, 1, 2), ]
  ) |>
    dplyr::arrange(query)

  expect_equal(original, reordered)
})
