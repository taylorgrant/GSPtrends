make_decomposition_summary_data <- function(n = 156L) {
  t <- seq_len(n)

  tibble::tibble(
    date = seq(
      as.Date("2022-01-02"),
      by = "week",
      length.out = n
    ),
    keyword = "BMW",
    trend = 50 + 0.1 * t,
    seasonal = 5 * sin(2 * pi * t / 52),
    remainder = cos(2 * pi * t / 4)
  )
}

test_that("weekly decomposition summaries use default horizons", {
  result <- decomposition_summary(
    make_decomposition_summary_data()
  )

  expect_named(
    result,
    c(
      "keyword",
      "trend_strength",
      "seasonal_strength",
      "trend_change",
      "momentum_4",
      "momentum_13",
      "momentum_26",
      "momentum_52"
    )
  )

  expect_equal(nrow(result), 1)
  expect_equal(result$keyword, "BMW")
})


test_that("custom horizons are sorted and deduplicated", {
  result <- decomposition_summary(
    make_decomposition_summary_data(),
    horizons = c(26, 4, 13, 4)
  )

  expect_named(
    result,
    c(
      "keyword",
      "trend_strength",
      "seasonal_strength",
      "trend_change",
      "momentum_4",
      "momentum_13",
      "momentum_26"
    )
  )
})

test_that("component strengths match their analytical definitions", {
  data <- make_decomposition_summary_data()

  result <- decomposition_summary(data)

  expected_trend <- max(
    0,
    1 -
      var(data$remainder) /
        var(data$trend + data$remainder)
  )

  expected_seasonal <- max(
    0,
    1 -
      var(data$remainder) /
        var(data$seasonal + data$remainder)
  )

  expect_equal(
    result$trend_strength,
    expected_trend
  )

  expect_equal(
    result$seasonal_strength,
    expected_seasonal
  )
})


test_that("component strengths are bounded between zero and one", {
  result <- decomposition_summary(
    make_decomposition_summary_data()
  )

  strengths <- c(
    result$trend_strength,
    result$seasonal_strength
  )

  expect_true(all(strengths >= 0))
  expect_true(all(strengths <= 1))
})


test_that("nonconstant components without remainder have perfect strength", {
  data <- make_decomposition_summary_data()
  data$remainder[] <- 0

  result <- decomposition_summary(data)

  expect_equal(result$trend_strength, 1)
  expect_equal(result$seasonal_strength, 1)
})


test_that("constant components with varying remainder have zero strength", {
  data <- make_decomposition_summary_data()

  data$trend[] <- 50
  data$seasonal[] <- 0

  result <- decomposition_summary(data)

  expect_equal(result$trend_strength, 0)
  expect_equal(result$seasonal_strength, 0)
})


test_that("negative unbounded strength estimates are truncated at zero", {
  data <- make_decomposition_summary_data()

  data$seasonal <- -0.5 * data$remainder

  result <- decomposition_summary(data)

  expect_equal(result$seasonal_strength, 0)
})


test_that("zero denominator variance produces undefined strength", {
  data <- make_decomposition_summary_data()

  data$trend[] <- 50
  data$seasonal[] <- 0
  data$remainder[] <- 0

  result <- decomposition_summary(data)

  expect_true(is.na(result$trend_strength))
  expect_true(is.na(result$seasonal_strength))

  expect_equal(result$trend_change, 0)
  expect_equal(result$momentum_13, 0)
})

test_that("trend change compares the final and first trend estimates", {
  data <- make_decomposition_summary_data()

  result <- decomposition_summary(data)

  expected <- tail(data$trend, 1) /
    head(data$trend, 1) -
    1

  expect_equal(result$trend_change, expected)
})


test_that("momentum compares trend estimates at the requested lag", {
  data <- make_decomposition_summary_data()

  horizons <- c(1, 4, 13, 26, 52)

  result <- decomposition_summary(
    data,
    horizons = horizons
  )

  n <- nrow(data)

  for (h in horizons) {
    expected <- data$trend[n] /
      data$trend[n - h] -
      1

    expect_equal(
      result[[paste0("momentum_", h)]],
      expected
    )
  }
})


test_that("maximum available horizon equals full-period trend change", {
  data <- make_decomposition_summary_data()

  h <- nrow(data) - 1L

  result <- decomposition_summary(
    data,
    horizons = h
  )

  expect_equal(
    result[[paste0("momentum_", h)]],
    result$trend_change
  )
})


test_that("unavailable horizons return missing momentum", {
  data <- make_decomposition_summary_data(n = 20)

  result <- decomposition_summary(
    data,
    horizons = c(4, 19, 20, 52)
  )

  expect_true(is.finite(result$momentum_4))
  expect_true(is.finite(result$momentum_19))

  expect_true(is.na(result$momentum_20))
  expect_true(is.na(result$momentum_52))
})


test_that("nonpositive reference trends invalidate growth metrics", {
  data <- make_decomposition_summary_data()

  data$trend[1] <- 0

  data$trend[nrow(data) - 13] <- -1

  result <- decomposition_summary(data)

  expect_true(is.na(result$trend_change))
  expect_true(is.na(result$momentum_13))

  expect_true(is.finite(result$momentum_4))
})


test_that("declining trends produce negative momentum", {
  data <- make_decomposition_summary_data()

  data$trend <- rev(data$trend)

  result <- decomposition_summary(data)

  expect_lt(result$trend_change, 0)
  expect_lt(result$momentum_4, 0)
  expect_lt(result$momentum_13, 0)
  expect_lt(result$momentum_26, 0)
  expect_lt(result$momentum_52, 0)
})

test_that("keywords are summarized independently", {
  bmw <- make_decomposition_summary_data()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      trend = rev(trend)
    )

  combined <- decomposition_summary(
    dplyr::bind_rows(bmw, audi)
  )

  expect_equal(nrow(combined), 2)

  expect_equal(
    combined |>
      dplyr::filter(keyword == "BMW"),
    decomposition_summary(bmw)
  )

  expect_equal(
    combined |>
      dplyr::filter(keyword == "Audi"),
    decomposition_summary(audi)
  )
})


test_that("summary metrics are invariant to common positive scaling", {
  data <- make_decomposition_summary_data()

  scaled <- data |>
    dplyr::mutate(
      dplyr::across(
        c(trend, seasonal, remainder),
        ~ .x * 5
      )
    )

  expect_equal(
    decomposition_summary(data),
    decomposition_summary(scaled),
    tolerance = 1e-10
  )
})


test_that("input ordering and grouping do not affect summaries", {
  data <- make_decomposition_summary_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(date)

  expect_equal(
    decomposition_summary(reversed),
    decomposition_summary(data)
  )
})

test_that("default horizons reflect input sampling frequency", {
  cases <- list(
    list(
      by = "month",
      horizons = c(1, 3, 6, 12)
    ),
    list(
      by = "week",
      horizons = c(4, 13, 26, 52)
    ),
    list(
      by = "day",
      horizons = c(7, 14, 28, 90)
    ),
    list(
      by = "hour",
      horizons = c(6, 12, 24, 48)
    ),
    list(
      by = "min",
      horizons = c(5, 15, 30, 60)
    ),
    list(
      by = 30,
      horizons = c(2, 10, 30, 60)
    )
  )

  for (case in cases) {
    data <- make_decomposition_summary_data()

    data$date <- seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = case$by,
      length.out = nrow(data)
    )

    result <- decomposition_summary(data)

    expect_named(
      result,
      c(
        "keyword",
        "trend_strength",
        "seasonal_strength",
        "trend_change",
        paste0("momentum_", case$horizons)
      )
    )
  }
})


test_that("intraday horizons are expressed in observation intervals", {
  data <- make_decomposition_summary_data()

  data$date <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    by = 300,
    length.out = nrow(data)
  )

  result <- decomposition_summary(data)

  expect_named(
    result,
    c(
      "keyword",
      "trend_strength",
      "seasonal_strength",
      "trend_change",
      "momentum_1",
      "momentum_3",
      "momentum_6",
      "momentum_12"
    )
  )
})


test_that("irregular timestamps are rejected", {
  data <- make_decomposition_summary_data()[-10, ]

  expect_error(
    decomposition_summary(data),
    "require regular timestamps"
  )
})


test_that("keyword-specific gaps are rejected", {
  bmw <- make_decomposition_summary_data()

  audi <- bmw[-10, ] |>
    dplyr::mutate(keyword = "Audi")

  expect_error(
    decomposition_summary(
      dplyr::bind_rows(bmw, audi)
    ),
    "Incomplete decomposition for keyword: Audi"
  )
})

test_that("non-finite decomposition components are rejected", {
  for (component in c("trend", "seasonal", "remainder")) {
    for (invalid in c(NA_real_, Inf, -Inf, NaN)) {
      data <- make_decomposition_summary_data()

      data[[component]][10] <- invalid

      expect_error(
        decomposition_summary(data),
        "Incomplete decomposition for keyword: BMW"
      )
    }
  }
})


test_that("decomposition components must be numeric", {
  for (component in c("trend", "seasonal", "remainder")) {
    data <- make_decomposition_summary_data()

    data[[component]] <- as.character(
      data[[component]]
    )

    expect_error(
      decomposition_summary(data),
      "Decomposition components must be numeric"
    )
  }
})


test_that("duplicate keyword-date observations are rejected", {
  data <- make_decomposition_summary_data()

  expect_error(
    decomposition_summary(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per keyword per timestamp"
  )
})


test_that("invalid horizons are rejected", {
  data <- make_decomposition_summary_data()

  for (h in list(
    0,
    -1,
    1.5,
    Inf,
    NA_real_,
    numeric(),
    "13",
    .Machine$integer.max + 1
  )) {
    expect_error(
      decomposition_summary(data, horizons = h),
      "horizons must contain positive integers"
    )
  }
})


test_that("invalid datasets are rejected", {
  data <- make_decomposition_summary_data()

  expect_error(
    decomposition_summary(list()),
    "data must be a data frame"
  )

  expect_error(
    decomposition_summary(data[0, ]),
    "No decomposition observations available"
  )

  expect_error(
    decomposition_summary(
      dplyr::select(data, -trend)
    ),
    "Missing required columns"
  )

  invalid <- data
  invalid$date <- as.character(invalid$date)

  expect_error(
    decomposition_summary(invalid),
    "Date or POSIXct"
  )

  invalid <- data
  invalid$date[1] <- NA

  expect_error(
    decomposition_summary(invalid),
    "valid and non-missing"
  )

  invalid <- data
  invalid$keyword[1] <- NA_character_

  expect_error(
    decomposition_summary(invalid),
    "valid and non-missing"
  )
})

test_that("STL output can be summarized directly", {
  data <- make_decomposition_summary_data() |>
    dplyr::mutate(
      hits_calibrated = trend + seasonal + remainder
    )

  decomposition <- decompose_trends(data)

  result <- decomposition_summary(decomposition)

  expect_equal(nrow(result), 1)

  expect_true(is.finite(result$trend_strength))
  expect_true(is.finite(result$seasonal_strength))
  expect_true(is.finite(result$trend_change))
  expect_true(is.finite(result$momentum_52))

  expect_equal(
    result$momentum_13,
    tail(decomposition$trend, 1) /
      decomposition$trend[nrow(decomposition) - 13] -
      1
  )
})
