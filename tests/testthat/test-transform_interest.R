make_transform_data <- function() {
  dates <- seq(
    as.Date("2024-01-01"),
    by = "week",
    length.out = 5
  )

  tibble::tibble(
    date = rep(dates, 2),
    keyword = rep(c("BMW", "Audi"), each = 5),
    hits_calibrated = c(
      40,
      50,
      60,
      70,
      80,
      20,
      25,
      30,
      35,
      40
    )
  )
}

test_that("standard z-scores are calculated correctly", {
  data <- make_transform_data()

  result <- transform_interest(
    data,
    method = "zscore"
  ) |>
    dplyr::filter(keyword == "BMW")

  x <- c(40, 50, 60, 70, 80)

  expect_equal(
    result$hits_transformed,
    (x - mean(x)) / stats::sd(x)
  )

  expect_equal(mean(result$hits_transformed), 0)
  expect_equal(stats::sd(result$hits_transformed), 1)
  expect_true(all(result$transformation_valid))
})


test_that("robust z-scores use the median and adjusted MAD", {
  data <- make_transform_data()

  result <- transform_interest(
    data,
    method = "robust_zscore"
  ) |>
    dplyr::filter(keyword == "BMW")

  x <- c(40, 50, 60, 70, 80)

  expect_equal(
    result$hits_transformed,
    (x - stats::median(x)) / stats::mad(x)
  )

  expect_equal(
    stats::median(result$hits_transformed),
    0
  )

  expect_equal(
    stats::mad(result$hits_transformed),
    1
  )
})


test_that("index transformations use a baseline of 100", {
  result <- transform_interest(
    make_transform_data(),
    method = "index"
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_equal(
    result$hits_transformed,
    100 * c(40, 50, 60, 70, 80) / 60
  )

  expect_equal(mean(result$hits_transformed), 100)
})


test_that("reference statistics are calculated independently by keyword", {
  result <- transform_interest(
    make_transform_data(),
    method = "zscore"
  )

  bmw <- result |>
    dplyr::filter(keyword == "BMW")

  audi <- result |>
    dplyr::filter(keyword == "Audi")

  expect_equal(unique(bmw$baseline_center), 60)
  expect_equal(unique(audi$baseline_center), 30)

  expect_equal(
    bmw$hits_transformed,
    audi$hits_transformed
  )
})


test_that("alternative numeric value columns are supported", {
  data <- make_transform_data() |>
    dplyr::mutate(alternative = hits_calibrated * 2)

  result <- transform_interest(
    data,
    value = "alternative",
    method = "index"
  )

  expected <- transform_interest(
    data,
    method = "index"
  )

  expect_equal(
    result$hits_transformed,
    expected$hits_transformed
  )
})

test_that("reference statistics use only the specified baseline", {
  result <- transform_interest(
    make_transform_data(),
    method = "index",
    baseline = c("2024-01-01", "2024-01-15")
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_equal(unique(result$baseline_n), 3)
  expect_equal(unique(result$baseline_center), 50)

  expect_equal(
    unique(result$baseline_start),
    as.Date("2024-01-01")
  )

  expect_equal(
    unique(result$baseline_end),
    as.Date("2024-01-15")
  )

  expect_equal(
    result$hits_transformed,
    c(80, 100, 120, 140, 160)
  )
})


test_that("baseline transformations retain observations outside the baseline", {
  data <- make_transform_data()

  result <- transform_interest(
    data,
    baseline = c("2024-01-01", "2024-01-15")
  )

  expect_equal(nrow(result), nrow(data))
  expect_true(all(is.finite(result$hits_transformed)))
})


test_that("keywords without baseline observations are flagged", {
  data <- make_transform_data() |>
    dplyr::filter(
      keyword == "BMW" |
        date > as.Date("2024-01-15")
    )

  expect_warning(
    result <- transform_interest(
      data,
      baseline = c("2024-01-01", "2024-01-15")
    ),
    "Transformation unavailable for: Audi"
  )

  audi <- result |>
    dplyr::filter(keyword == "Audi")

  bmw <- result |>
    dplyr::filter(keyword == "BMW")

  expect_true(all(is.na(audi$hits_transformed)))
  expect_false(any(audi$transformation_valid))
  expect_true(all(bmw$transformation_valid))
})


test_that("non-finite observations are excluded from baseline statistics", {
  data <- make_transform_data()

  data$hits_calibrated[1:2] <- c(NA_real_, Inf)

  result <- transform_interest(
    data,
    method = "index"
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_equal(unique(result$baseline_n), 3)
  expect_equal(unique(result$baseline_center), 70)

  expect_true(all(is.na(result$hits_transformed[1:2])))
  expect_true(all(result$transformation_valid))

  expect_equal(
    unique(result$baseline_start),
    as.Date("2024-01-15")
  )
})

test_that("constant series cannot be standardized", {
  data <- make_transform_data() |>
    dplyr::filter(keyword == "BMW") |>
    dplyr::mutate(hits_calibrated = 50)

  for (method in c("zscore", "robust_zscore")) {
    expect_warning(
      result <- transform_interest(
        data,
        method = method
      ),
      "Transformation unavailable for: BMW"
    )

    expect_false(any(result$transformation_valid))
    expect_true(all(is.na(result$hits_transformed)))
  }
})


test_that("positive constant series can be indexed", {
  data <- make_transform_data() |>
    dplyr::mutate(hits_calibrated = 50)

  result <- transform_interest(
    data,
    method = "index"
  )

  expect_equal(
    result$hits_transformed,
    rep(100, nrow(data))
  )

  expect_true(all(result$transformation_valid))
})


test_that("zero MAD invalidates robust standardization", {
  data <- make_transform_data() |>
    dplyr::filter(keyword == "BMW")

  data$hits_calibrated <- c(10, 10, 10, 10, 50)

  expect_warning(
    result <- transform_interest(
      data,
      method = "robust_zscore"
    ),
    "Transformation unavailable"
  )

  expect_equal(unique(result$baseline_scale), 0)
  expect_true(all(is.na(result$hits_transformed)))
})


test_that("non-positive baseline means invalidate indexing", {
  for (x in c(0, -10)) {
    data <- make_transform_data() |>
      dplyr::filter(keyword == "BMW") |>
      dplyr::mutate(hits_calibrated = x)

    expect_warning(
      result <- transform_interest(
        data,
        method = "index"
      ),
      "Transformation unavailable"
    )

    expect_false(any(result$transformation_valid))
    expect_true(all(is.na(result$hits_transformed)))
  }
})


test_that("a single baseline observation supports indexing but not z-scores", {
  data <- make_transform_data() |>
    dplyr::filter(keyword == "BMW")

  baseline <- c("2024-01-01", "2024-01-01")

  expect_warning(
    standardized <- transform_interest(
      data,
      method = "zscore",
      baseline = baseline
    ),
    "Transformation unavailable"
  )

  indexed <- transform_interest(
    data,
    method = "index",
    baseline = baseline
  )

  expect_false(any(standardized$transformation_valid))
  expect_true(all(indexed$transformation_valid))
  expect_equal(indexed$hits_transformed[1], 100)
})

test_that("transformations are invariant to positive multiplicative scaling", {
  data <- make_transform_data()

  scaled <- data |>
    dplyr::mutate(
      hits_calibrated = hits_calibrated * 5
    )

  for (method in c("zscore", "robust_zscore", "index")) {
    original <- transform_interest(
      data,
      method = method
    )

    transformed <- transform_interest(
      scaled,
      method = method
    )

    expect_equal(
      original$hits_transformed,
      transformed$hits_transformed
    )
  }
})


test_that("z-score transformations are invariant to additive shifts", {
  data <- make_transform_data()

  shifted <- data |>
    dplyr::mutate(
      hits_calibrated = hits_calibrated + 100
    )

  for (method in c("zscore", "robust_zscore")) {
    expect_equal(
      transform_interest(data, method = method)$hits_transformed,
      transform_interest(shifted, method = method)$hits_transformed
    )
  }
})

test_that("metadata and output ordering are preserved", {
  data <- make_transform_data() |>
    dplyr::mutate(
      query = "q1",
      geo = "US",
      scale = 1
    )

  result <- transform_interest(data)

  expected <- data |>
    dplyr::arrange(keyword, date)

  expect_identical(result[names(data)], expected)
})


test_that("input grouping does not affect transformations", {
  data <- make_transform_data()

  grouped <- data |>
    dplyr::group_by(date)

  expect_equal(
    transform_interest(grouped),
    transform_interest(data)
  )
})


test_that("empty datasets return an empty transformed dataset", {
  data <- make_transform_data()[0, ]

  result <- transform_interest(data)

  expect_equal(nrow(result), 0)
  expect_type(result$hits_transformed, "double")
  expect_type(result$transformation_valid, "logical")
})


test_that("method columns do not mask the method argument", {
  data <- make_transform_data() |>
    dplyr::mutate(method = "index")

  result <- transform_interest(
    data,
    method = "zscore"
  )

  expect_true(all(result$transformation == "zscore"))
})


test_that("duplicate observations are rejected", {
  data <- make_transform_data()

  expect_error(
    transform_interest(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per keyword per date"
  )
})


test_that("existing transformation columns are rejected", {
  result <- transform_interest(make_transform_data())

  expect_error(
    transform_interest(result),
    "already contains transformation columns"
  )
})


test_that("invalid inputs are rejected", {
  data <- make_transform_data()

  expect_error(
    transform_interest(data, value = "missing"),
    "Missing required columns"
  )

  expect_error(
    transform_interest(data, value = c("x", "y")),
    "non-empty column name"
  )

  expect_error(
    transform_interest(data, value = "keyword"),
    "must be numeric"
  )

  expect_error(
    transform_interest(data, method = "invalid")
  )

  invalid <- data
  invalid$date[1] <- NA

  expect_error(
    transform_interest(invalid),
    "valid and non-missing"
  )

  invalid <- data
  invalid$keyword[1] <- NA_character_

  expect_error(
    transform_interest(invalid),
    "valid and non-missing"
  )

  invalid <- data
  invalid$date <- as.character(invalid$date)

  expect_error(
    transform_interest(invalid),
    "Date or POSIXct"
  )
})

test_that("baselines outside the observation range are handled", {
  expect_warning(
    result <- transform_interest(
      make_transform_data(),
      baseline = c("2020-01-01", "2020-12-31")
    ),
    "Transformation unavailable"
  )

  expect_true(all(is.na(result$hits_transformed)))
  expect_false(any(result$transformation_valid))
  expect_true(all(is.na(result$baseline_start)))
  expect_true(all(is.na(result$baseline_end)))
})
