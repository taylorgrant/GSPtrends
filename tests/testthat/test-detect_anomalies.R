make_anomaly_data <- function() {
  remainder <- rep(
    c(-2, -1, 0, 1, 2),
    times = 20
  )

  remainder[25] <- 20
  remainder[75] <- -20

  tibble::tibble(
    date = seq(
      as.Date("2024-01-07"),
      by = "week",
      length.out = length(remainder)
    ),
    keyword = "BMW",
    trend = 50,
    seasonal = 5,
    remainder = remainder,
    observed = trend + seasonal + remainder
  )
}

test_that("anomaly detection returns the expected output schema", {
  data <- make_anomaly_data()

  result <- detect_anomalies(data)

  expect_named(
    result,
    c(
      names(data),
      "expected",
      "remainder_median",
      "remainder_mad",
      "anomaly_score",
      "anomaly",
      "anomaly_direction",
      "relative_deviation"
    )
  )

  expect_equal(nrow(result), nrow(data))
  expect_equal(result$expected, rep(55, nrow(data)))
})


test_that("robust anomaly scores match their analytical definition", {
  data <- make_anomaly_data()

  result <- detect_anomalies(data)

  center <- stats::median(data$remainder)
  dispersion <- stats::mad(data$remainder)

  expected <- (data$remainder - center) / dispersion

  expect_equal(
    result$remainder_median,
    rep(center, nrow(data))
  )

  expect_equal(
    result$remainder_mad,
    rep(dispersion, nrow(data))
  )

  expect_equal(result$anomaly_score, expected)
})


test_that("known positive and negative anomalies are identified", {
  result <- detect_anomalies(
    make_anomaly_data()
  )

  expect_equal(which(result$anomaly), c(25L, 75L))

  expect_equal(
    result$anomaly_direction[c(25, 75)],
    c("positive", "negative")
  )

  expect_true(
    all(result$anomaly_direction[-c(25, 75)] == "none")
  )
})


test_that("relative deviations match observed over expected interest", {
  data <- make_anomaly_data()

  result <- detect_anomalies(data)

  expect_equal(
    result$relative_deviation,
    data$observed / (data$trend + data$seasonal) - 1
  )

  expect_equal(
    result$relative_deviation[c(25, 75)],
    c(20 / 55, -20 / 55)
  )
})

test_that("anomaly thresholds are inclusive", {
  data <- make_anomaly_data()

  score <- abs(
    detect_anomalies(data)$anomaly_score[25]
  )

  result <- detect_anomalies(
    data,
    threshold = score
  )

  expect_true(result$anomaly[25])

  negative_score <- abs(
    detect_anomalies(data)$anomaly_score[75]
  )

  result <- detect_anomalies(
    data,
    threshold = negative_score
  )

  expect_true(result$anomaly[75])
})


test_that("higher thresholds cannot increase anomaly counts", {
  data <- make_anomaly_data()

  low <- detect_anomalies(data, threshold = 1)
  medium <- detect_anomalies(data, threshold = 3.5)
  high <- detect_anomalies(data, threshold = 20)

  expect_true(sum(low$anomaly) >= sum(medium$anomaly))
  expect_true(sum(medium$anomaly) >= sum(high$anomaly))

  expect_equal(sum(high$anomaly), 0)
})


test_that("input columns cannot mask the threshold argument", {
  data <- make_anomaly_data()

  data$threshold <- 100

  result <- detect_anomalies(
    data,
    threshold = 3.5
  )

  expect_equal(sum(result$anomaly), 2)
  expect_true(all(result$threshold == 100))
})

test_that("zero remainder dispersion produces undefined classifications", {
  data <- make_anomaly_data()

  data$remainder[] <- 0

  result <- detect_anomalies(data)

  expect_true(all(result$remainder_mad == 0))
  expect_true(all(is.na(result$anomaly_score)))
  expect_true(all(is.na(result$anomaly)))
  expect_true(all(is.na(result$anomaly_direction)))
})


test_that("isolated deviations do not override zero MAD", {
  data <- make_anomaly_data()

  data$remainder[] <- 0
  data$remainder[25] <- 20

  result <- detect_anomalies(data)

  expect_true(all(result$remainder_mad == 0))
  expect_true(all(is.na(result$anomaly_score)))
  expect_true(all(is.na(result$anomaly)))
})


test_that("non-finite remainders are excluded from robust estimation", {
  data <- make_anomaly_data()

  data$remainder[1:4] <- c(
    NA_real_,
    Inf,
    -Inf,
    NaN
  )

  result <- detect_anomalies(data)

  finite <- data$remainder[
    is.finite(data$remainder)
  ]

  expect_equal(
    unique(result$remainder_median),
    stats::median(finite)
  )

  expect_equal(
    unique(result$remainder_mad),
    stats::mad(finite)
  )

  expect_true(all(is.na(result$anomaly_score[1:4])))
  expect_true(all(is.na(result$anomaly[1:4])))

  expect_true(result$anomaly[25])
  expect_true(result$anomaly[75])
})


test_that("entirely missing remainders are handled without warnings", {
  data <- make_anomaly_data()

  data$remainder[] <- NA_real_

  expect_no_warning(
    result <- detect_anomalies(data)
  )

  expect_true(all(is.na(result$remainder_median)))
  expect_true(all(is.na(result$remainder_mad)))
  expect_true(all(is.na(result$anomaly_score)))
  expect_true(all(is.na(result$anomaly)))
})


test_that("invalid expected interest produces undefined relative deviations", {
  data <- make_anomaly_data()

  data$trend[1:5] <- c(
    -5,
    -10,
    NA_real_,
    Inf,
    -Inf
  )

  result <- detect_anomalies(data)

  expect_true(
    all(is.na(result$relative_deviation[1:5]))
  )

  expect_true(
    all(is.finite(result$relative_deviation[-(1:5)]))
  )
})


test_that("non-finite observed interest invalidates relative deviations", {
  data <- make_anomaly_data()

  data$observed[1:3] <- c(
    NA_real_,
    Inf,
    -Inf
  )

  result <- detect_anomalies(data)

  expect_true(
    all(is.na(result$relative_deviation[1:3]))
  )
})

test_that("anomaly scores are estimated independently by keyword", {
  bmw <- make_anomaly_data()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      remainder = remainder * 3,
      observed = trend + seasonal + remainder
    )

  result <- detect_anomalies(
    dplyr::bind_rows(bmw, audi)
  )

  expect_equal(
    result |>
      dplyr::filter(keyword == "BMW"),
    detect_anomalies(bmw)
  )

  expect_equal(
    result |>
      dplyr::filter(keyword == "Audi"),
    detect_anomalies(audi)
  )
})


test_that("anomaly scores and relative deviations are scale invariant", {
  data <- make_anomaly_data()

  scaled <- data |>
    dplyr::mutate(
      dplyr::across(
        c(observed, trend, seasonal, remainder),
        ~ .x * 5
      )
    )

  original <- detect_anomalies(data)
  transformed <- detect_anomalies(scaled)

  expect_equal(
    original$anomaly_score,
    transformed$anomaly_score
  )

  expect_equal(
    original$relative_deviation,
    transformed$relative_deviation
  )

  expect_identical(
    original$anomaly,
    transformed$anomaly
  )

  expect_identical(
    original$anomaly_direction,
    transformed$anomaly_direction
  )
})


test_that("input ordering and grouping do not affect anomaly detection", {
  data <- make_anomaly_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(date)

  expect_equal(
    detect_anomalies(reversed),
    detect_anomalies(data)
  )
})


test_that("missing timestamps do not prevent anomaly detection", {
  data <- make_anomaly_data()[-10, ]

  result <- detect_anomalies(data)

  expect_equal(nrow(result), nrow(data))
  expect_equal(sum(result$anomaly), 2)
})


test_that("anomalies can be recalculated using another threshold", {
  data <- make_anomaly_data()

  result <- data |>
    detect_anomalies(threshold = 1) |>
    detect_anomalies(threshold = 3.5)

  expect_equal(
    result,
    detect_anomalies(data, threshold = 3.5)
  )
})

test_that("invalid thresholds are rejected", {
  data <- make_anomaly_data()

  for (threshold in list(
    0,
    -1,
    Inf,
    NA_real_,
    numeric(),
    "3.5",
    c(2, 3)
  )) {
    expect_error(
      detect_anomalies(data, threshold = threshold),
      "Threshold must be a positive number"
    )
  }
})


test_that("invalid decomposition datasets are rejected", {
  data <- make_anomaly_data()

  expect_error(
    detect_anomalies(list()),
    "data must be a data frame"
  )

  expect_error(
    detect_anomalies(
      dplyr::select(data, -remainder)
    ),
    "Missing required decomposition columns"
  )

  expect_error(
    detect_anomalies(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per keyword per timestamp"
  )

  invalid <- data
  invalid$remainder <- as.character(invalid$remainder)

  expect_error(
    detect_anomalies(invalid),
    "Decomposition components must be numeric"
  )

  invalid <- data
  invalid$date <- as.character(invalid$date)

  expect_error(
    detect_anomalies(invalid),
    "Date or POSIXct"
  )

  invalid <- data
  invalid$date[1] <- NA

  expect_error(
    detect_anomalies(invalid),
    "valid and non-missing"
  )

  invalid <- data
  invalid$keyword[1] <- NA_character_

  expect_error(
    detect_anomalies(invalid),
    "valid and non-missing"
  )
})


test_that("empty datasets retain the anomaly output schema", {
  data <- make_anomaly_data()

  result <- detect_anomalies(data[0, ])

  populated <- detect_anomalies(data)

  expect_equal(nrow(result), 0L)
  expect_named(result, names(populated))
})


test_that("single observations have undefined anomaly scores", {
  result <- detect_anomalies(
    make_anomaly_data()[1, ]
  )

  expect_equal(nrow(result), 1L)
  expect_equal(result$remainder_mad, 0)
  expect_true(is.na(result$anomaly_score))
  expect_true(is.na(result$anomaly))
})

test_that("STL decomposition output supports anomaly detection", {
  t <- seq_len(156)

  data <- tibble::tibble(
    date = seq(
      as.Date("2022-01-02"),
      by = "week",
      length.out = length(t)
    ),
    keyword = "BMW",
    hits_calibrated = 50 +
      0.1 * t +
      5 * sin(2 * pi * t / 52) +
      cos(2 * pi * t / 4)
  )

  decomposition <- decompose_trends(data)

  result <- detect_anomalies(decomposition)

  expect_equal(nrow(result), nrow(decomposition))

  expect_equal(
    result$expected,
    decomposition$trend + decomposition$seasonal
  )

  expect_lt(
    max(
      abs(
        result$observed -
          result$expected -
          result$remainder
      )
    ),
    1e-10
  )

  expect_true(all(is.finite(result$anomaly_score)))
})
