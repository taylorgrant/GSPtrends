make_share_data <- function() {
  tibble::tibble(
    date = rep(
      as.Date(c("2024-01-01", "2024-01-08")),
      each = 3
    ),
    keyword = rep(c("BMW", "Audi", "Lexus"), 2),
    hits_calibrated = c(60, 30, 30, 80, 40, 40)
  )
}


test_that("shares are calculated correctly", {
  result <- calculate_share(make_share_data())

  expect_equal(
    result$total_hits,
    c(120, 120, 120, 160, 160, 160)
  )

  expect_equal(
    result$share,
    rep(c(0.5, 0.25, 0.25), 2)
  )
})


test_that("shares sum to one at each complete timestamp", {
  result <- calculate_share(make_share_data()) |>
    dplyr::group_by(date) |>
    dplyr::summarise(
      total_share = sum(share),
      .groups = "drop"
    )

  expect_equal(result$total_share, c(1, 1))
})


test_that("share is invariant to common multiplicative scaling", {
  data <- make_share_data()

  scaled <- data |>
    dplyr::mutate(
      hits_calibrated = hits_calibrated * 5
    )

  expect_equal(
    calculate_share(data)$share,
    calculate_share(scaled)$share
  )
})


test_that("calibrated interest may exceed 100", {
  data <- make_share_data() |>
    dplyr::mutate(
      hits_calibrated = hits_calibrated * 10
    )

  expect_equal(
    calculate_share(data)$share,
    rep(c(0.5, 0.25, 0.25), 2)
  )
})


test_that("zero interest produces zero share when totals are positive", {
  data <- make_share_data()
  data$hits_calibrated[1:3] <- c(60, 0, 30)

  result <- calculate_share(data)

  expect_equal(
    result$share[1:3],
    c(2 / 3, 0, 1 / 3)
  )
})


test_that("zero total interest produces undefined shares", {
  data <- make_share_data()
  data$hits_calibrated[1:3] <- 0

  result <- calculate_share(data)

  expect_equal(result$total_hits[1:3], rep(0, 3))
  expect_true(all(is.na(result$share[1:3])))
  expect_equal(result$share[4:6], c(0.5, 0.25, 0.25))
})


test_that("missing interest invalidates the timestamp denominator", {
  data <- make_share_data()
  data$hits_calibrated[2] <- NA_real_

  result <- calculate_share(data)

  expect_true(all(is.na(result$total_hits[1:3])))
  expect_true(all(is.na(result$share[1:3])))
  expect_equal(result$share[4:6], c(0.5, 0.25, 0.25))
})


test_that("absent keywords invalidate the timestamp denominator", {
  data <- make_share_data()[-6, ]

  result <- calculate_share(data)

  expect_equal(result$share[1:3], c(0.5, 0.25, 0.25))
  expect_true(all(is.na(result$total_hits[4:5])))
  expect_true(all(is.na(result$share[4:5])))
  expect_equal(nrow(result), nrow(data))
})


test_that("single-keyword datasets produce shares of one", {
  data <- make_share_data() |>
    dplyr::filter(keyword == "BMW")

  result <- calculate_share(data)

  expect_equal(result$share, c(1, 1))
})


test_that("fractional calibrated interest is supported", {
  data <- make_share_data()
  data$hits_calibrated[1:3] <- c(0.5, 1.5, 3)

  result <- calculate_share(data)

  expect_equal(result$share[1:3], c(0.1, 0.3, 0.6))
})


test_that("metadata and row ordering are preserved", {
  data <- make_share_data() |>
    dplyr::mutate(
      query = "q1",
      scale = 1,
      geo = "US"
    )

  result <- calculate_share(data)

  expect_identical(result[names(data)], data)
})


test_that("input grouping does not affect share calculations", {
  data <- make_share_data()

  grouped <- data |>
    dplyr::group_by(keyword)

  expect_equal(
    calculate_share(grouped),
    calculate_share(data)
  )

  expect_false(
    dplyr::is_grouped_df(calculate_share(grouped))
  )
})


test_that("empty datasets return empty share columns", {
  data <- make_share_data()[0, ]

  result <- calculate_share(data)

  expect_equal(nrow(result), 0)
  expect_type(result$total_hits, "double")
  expect_type(result$share, "double")
})


test_that("duplicate keyword-date combinations are rejected", {
  data <- make_share_data()

  duplicated <- dplyr::bind_rows(data, data[1, ])

  expect_error(
    calculate_share(duplicated),
    "one observation per keyword per date"
  )
})


test_that("invalid calibrated interest is rejected", {
  for (value in c(-1, Inf, -Inf)) {
    data <- make_share_data()
    data$hits_calibrated[1] <- value

    expect_error(
      calculate_share(data),
      "finite and non-negative"
    )
  }

  data <- make_share_data()
  data$hits_calibrated <- as.character(data$hits_calibrated)

  expect_error(
    calculate_share(data),
    "must be numeric"
  )
})


test_that("missing identifiers are rejected", {
  data <- make_share_data()
  data$keyword[1] <- NA_character_

  expect_error(
    calculate_share(data),
    "valid and non-missing"
  )

  data <- make_share_data()
  data$date[1] <- NA

  expect_error(
    calculate_share(data),
    "valid and non-missing"
  )
})


test_that("invalid input structures are rejected", {
  expect_error(
    calculate_share(NULL),
    "Data must contain"
  )

  expect_error(
    calculate_share(tibble::tibble(date = Sys.Date())),
    "Data must contain"
  )

  data <- make_share_data()
  data$date <- as.character(data$date)

  expect_error(
    calculate_share(data),
    "Date or POSIXct"
  )
})
