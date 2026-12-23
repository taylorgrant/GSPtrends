test_that("search interest values are parsed correctly", {
  data <- tibble::tibble(
    hits = c("100", "25", "<1", "0", NA_character_)
  )

  result <- parse_trends(data)

  expect_equal(
    result$hits,
    c(100, 25, 0.5, 0, NA_real_)
  )

  expect_identical(
    result$hits_raw,
    data$hits
  )

  expect_identical(
    result$hits_status,
    c(
      "observed",
      "observed",
      "censored",
      "reported_zero",
      "missing"
    )
  )
})


test_that("custom censoring values are respected", {
  data <- tibble::tibble(hits = c("<1", "0", "10"))

  result <- parse_trends(data, below_one = 0.25)

  expect_equal(result$hits, c(0.25, 0, 10))
})


test_that("numeric search interest values are supported", {
  data <- tibble::tibble(
    hits = c(100L, 25L, 0L, NA_integer_)
  )

  result <- parse_trends(data)

  expect_equal(
    result$hits,
    c(100, 25, 0, NA_real_)
  )

  expect_identical(
    result$hits_status,
    c("observed", "observed", "reported_zero", "missing")
  )
})


test_that("alternative zero representations are classified correctly", {
  data <- tibble::tibble(
    hits = c("0", "0.0", "0.00")
  )

  result <- parse_trends(data)

  expect_true(all(result$hits == 0))
  expect_true(all(result$hits_status == "reported_zero"))
})


test_that("metadata and timestamps are preserved", {
  data <- tibble::tibble(
    date = as.POSIXct(
      c("2026-12-20 12:00:00", "2026-12-20 13:00:00"),
      tz = "UTC"
    ),
    keyword = c("BMW", "BMW"),
    hits = c(50L, 60L),
    is_partial = c(FALSE, TRUE)
  )

  result <- parse_trends(data)

  expect_identical(result$date, data$date)
  expect_identical(result$keyword, data$keyword)
  expect_identical(result$is_partial, data$is_partial)
  expect_equal(nrow(result), nrow(data))
})


test_that("invalid inputs are rejected", {
  expect_error(
    parse_trends(data.frame(x = 1)),
    "hits column"
  )

  data <- tibble::tibble(hits = "<1")

  expect_error(parse_trends(data, below_one = 0), "below_one")
  expect_error(parse_trends(data, below_one = 1), "below_one")
  expect_error(parse_trends(data, below_one = NA), "below_one")
  expect_error(parse_trends(data, below_one = -1), "below_one")

  expect_error(
    parse_trends(tibble::tibble(hits = "invalid")),
    "Invalid search interest"
  )

  expect_error(
    parse_trends(tibble::tibble(hits = 101)),
    "Invalid search interest"
  )

  expect_error(
    parse_trends(tibble::tibble(hits = -1)),
    "Invalid search interest"
  )
})


test_that("repeated parsing does not overwrite measurement status", {
  data <- tibble::tibble(hits = "<1")

  parsed <- parse_trends(data)

  expect_error(
    parse_trends(parsed),
    "already contains"
  )
})


test_that("empty inputs are handled correctly", {
  data <- tibble::tibble(hits = character())

  result <- parse_trends(data)

  expect_equal(nrow(result), 0L)
  expect_type(result$hits, "double")
  expect_type(result$hits_raw, "character")
  expect_type(result$hits_status, "character")
})
