test_that("a single matched observation produces correct bounds", {
  data <- tibble::tibble(
    query = c("q1", "q2"),
    date = as.Date("2026-01-01"),
    keyword = "BMW",
    hits = c(50, 25),
    hits_status = "observed"
  )

  result <- build_constraints(data)

  expect_equal(nrow(result), 1L)
  expect_identical(result$reference, "q1")
  expect_identical(result$target, "q2")
  expect_equal(result$n, 1L)

  expect_equal(
    result$lower_bound,
    49.5 / 25.5
  )

  expect_equal(
    result$upper_bound,
    50.5 / 24.5
  )

  expect_true(result$feasible)
})


test_that("constraints intersect across matched observations", {
  data <- tibble::tibble(
    query = rep(c("q1", "q2"), each = 3),
    date = rep(
      as.Date("2026-01-01") + 0:2,
      times = 2
    ),
    keyword = "BMW",
    hits = c(40, 60, 80, 20, 30, 40),
    hits_status = "observed"
  )

  result <- build_constraints(data)

  expect_equal(result$n, 3L)

  expect_equal(
    result$lower_bound,
    max(
      (c(40, 60, 80) - 0.5) /
        (c(20, 30, 40) + 0.5)
    )
  )

  expect_equal(
    result$upper_bound,
    min(
      (c(40, 60, 80) + 0.5) /
        (c(20, 30, 40) - 0.5)
    )
  )

  expect_true(result$feasible)
  expect_true(result$lower_bound <= 2)
  expect_true(result$upper_bound >= 2)
})


test_that("incompatible observations produce infeasible constraints", {
  data <- tibble::tibble(
    query = rep(c("q1", "q2"), each = 2),
    date = rep(
      as.Date("2026-01-01") + 0:1,
      times = 2
    ),
    keyword = "BMW",
    hits = c(50, 90, 25, 30),
    hits_status = "observed"
  )

  result <- build_constraints(data)

  expect_false(result$feasible)
  expect_gt(result$lower_bound, result$upper_bound)
})


test_that("censored, zero and missing observations are excluded", {
  data <- tibble::tibble(
    query = rep(c("q1", "q2"), each = 4),
    date = rep(
      as.Date("2026-01-01") + 0:3,
      times = 2
    ),
    keyword = "BMW",
    hits = c(50, 0.5, 0, NA, 25, 20, 20, 20),
    hits_status = c(
      "observed",
      "censored",
      "reported_zero",
      "missing",
      rep("observed", 4)
    )
  )

  result <- build_constraints(data)

  expect_equal(result$n, 1L)
  expect_equal(result$lower_bound, 49.5 / 25.5)
  expect_equal(result$upper_bound, 50.5 / 24.5)
})


test_that("observations are matched by keyword and timestamp", {
  data <- tibble::tibble(
    query = c("q1", "q1", "q2", "q2"),
    date = as.Date("2026-01-01") + c(0, 1, 0, 2),
    keyword = "BMW",
    hits = c(50, 80, 25, 10),
    hits_status = "observed"
  )

  result <- build_constraints(data)

  expect_equal(result$n, 1L)
  expect_equal(result$lower_bound, 49.5 / 25.5)
  expect_equal(result$upper_bound, 50.5 / 24.5)
})


test_that("overlapping keywords produce separate constraints", {
  data <- tibble::tibble(
    query = rep(c("q1", "q2"), each = 2),
    date = as.Date("2026-01-01"),
    keyword = rep(c("BMW", "Audi"), times = 2),
    hits = c(80, 40, 40, 20),
    hits_status = "observed"
  )

  result <- build_constraints(data)

  expect_equal(nrow(result), 2L)
  expect_setequal(result$keyword, c("BMW", "Audi"))
  expect_true(all(result$feasible))
  expect_true(all(result$n == 1L))
})


test_that("all query pairs are evaluated", {
  data <- tibble::tibble(
    query = c("q1", "q2", "q3"),
    date = as.Date("2026-01-01"),
    keyword = "BMW",
    hits = c(80, 40, 20),
    hits_status = "observed"
  )

  result <- build_constraints(data)

  expect_equal(nrow(result), 3L)

  expect_setequal(
    paste(result$reference, result$target),
    c("q1 q2", "q1 q3", "q2 q3")
  )

  expect_true(all(result$feasible))
})


test_that("single queries return typed empty constraints", {
  data <- tibble::tibble(
    query = "q1",
    date = as.Date("2026-01-01"),
    keyword = "BMW",
    hits = 50,
    hits_status = "observed"
  )

  result <- build_constraints(data)

  expect_equal(nrow(result), 0L)

  expect_named(
    result,
    c(
      "reference",
      "target",
      "feasible",
      "keyword",
      "n",
      "lower_bound",
      "upper_bound"
    )
  )

  expect_type(result$reference, "character")
  expect_type(result$feasible, "logical")
  expect_type(result$n, "integer")
  expect_type(result$lower_bound, "double")
})


test_that("queries without overlapping keywords return no constraints", {
  data <- tibble::tibble(
    query = c("q1", "q2"),
    date = as.Date("2026-01-01"),
    keyword = c("BMW", "Audi"),
    hits = c(50, 25),
    hits_status = "observed"
  )

  result <- build_constraints(data)

  expect_equal(nrow(result), 0L)
  expect_equal(ncol(result), 7L)
})


test_that("duplicate observations are rejected", {
  data <- tibble::tibble(
    query = c("q1", "q1", "q2"),
    date = as.Date("2026-01-01"),
    keyword = "BMW",
    hits = c(50, 50, 25),
    hits_status = "observed"
  )

  expect_error(
    build_constraints(data),
    "Duplicate"
  )
})


test_that("invalid inputs are rejected", {
  expect_error(
    build_constraints(data.frame(x = 1)),
    "data must contain"
  )

  data <- tibble::tibble(
    query = c("q1", "q2"),
    date = as.Date("2026-01-01"),
    keyword = "BMW",
    hits = c(101, 25),
    hits_status = "observed"
  )

  expect_error(
    build_constraints(data),
    "Eligible hits"
  )
})

test_that("feasible intervals contain known scaling factors", {
  set.seed(42)

  latent <- stats::runif(1000, min = 10, max = 90)

  for (k in c(0.5, 0.75, 1, 1.5, 2, 5)) {
    target <- latent / max(1, k)
    reference <- target * k

    data <- tibble::tibble(
      query = rep(c("q1", "q2"), each = length(latent)),
      date = rep(
        as.Date("2020-01-01") + seq_along(latent),
        times = 2
      ),
      keyword = "BMW",
      hits = c(round(reference), round(target)),
      hits_status = "observed"
    )

    result <- build_constraints(data)

    expect_true(result$feasible)
    expect_true(result$lower_bound <= k)
    expect_true(result$upper_bound >= k)
  }
})
