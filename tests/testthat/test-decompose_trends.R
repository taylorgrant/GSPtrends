make_decomposition_data <- function(n = 156L) {
  t <- seq_len(n)

  trend <- 50 + 0.1 * t

  seasonal <- 5 * sin(2 * pi * t / 52)

  tibble::tibble(
    date = seq(
      as.Date("2022-01-02"),
      by = "week",
      length.out = n
    ),
    keyword = "BMW",
    hits_calibrated = trend + seasonal,
    true_trend = trend,
    true_seasonal = seasonal
  )
}

test_that("decomposition returns the expected output schema", {
  data <- make_decomposition_data()

  result <- decompose_trends(
    data,
    exclude_last = FALSE
  )

  expect_named(
    result,
    c(
      "date",
      "keyword",
      "observed",
      "trend",
      "seasonal",
      "remainder",
      "seasonally_adjusted",
      "frequency",
      "seasonal_period"
    )
  )

  expect_equal(nrow(result), nrow(data))
  expect_equal(result$date, data$date)
  expect_s3_class(result$date, "Date")
  expect_equal(result$observed, data$hits_calibrated)

  expect_true(all(result$frequency == "weekly"))
  expect_true(all(result$seasonal_period == 52L))
})


test_that("additive decomposition reconstructs the observed series", {
  result <- decompose_trends(
    make_decomposition_data(),
    exclude_last = FALSE
  )

  expect_equal(
    result$observed,
    result$trend + result$seasonal + result$remainder,
    tolerance = 1e-10
  )
})


test_that("seasonally adjusted values satisfy decomposition identities", {
  result <- decompose_trends(
    make_decomposition_data(),
    exclude_last = FALSE
  )

  expect_equal(
    result$seasonally_adjusted,
    result$observed - result$seasonal,
    tolerance = 1e-10
  )

  expect_equal(
    result$seasonally_adjusted,
    result$trend + result$remainder,
    tolerance = 1e-10
  )
})


test_that("STL recovers known synthetic trend and seasonal components", {
  data <- make_decomposition_data()

  result <- decompose_trends(
    data,
    robust = FALSE,
    exclude_last = FALSE
  )

  seasonal_amplitude <- 5

  trend_rmse <- sqrt(mean(
    (result$trend - data$true_trend)^2
  ))

  seasonal_rmse <- sqrt(mean(
    (result$seasonal - data$true_seasonal)^2
  ))

  remainder_rmse <- sqrt(mean(
    result$remainder^2
  ))

  expect_lt(trend_rmse / seasonal_amplitude, 0.10)
  expect_lt(seasonal_rmse / seasonal_amplitude, 0.10)
  expect_lt(remainder_rmse / seasonal_amplitude, 0.10)
})


test_that("results agree with a direct stats STL implementation", {
  data <- make_decomposition_data()

  expected <- stats::stl(
    stats::ts(
      data$hits_calibrated,
      frequency = 52
    ),
    s.window = "periodic",
    robust = TRUE
  )$time.series

  result <- decompose_trends(
    data,
    exclude_last = FALSE
  )

  expect_equal(
    result$trend,
    as.numeric(expected[, "trend"])
  )

  expect_equal(
    result$seasonal,
    as.numeric(expected[, "seasonal"])
  )

  expect_equal(
    result$remainder,
    as.numeric(expected[, "remainder"])
  )
})

test_that("keywords are decomposed independently", {
  bmw <- make_decomposition_data()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      hits_calibrated = hits_calibrated * 0.5
    )

  combined <- decompose_trends(
    dplyr::bind_rows(bmw, audi),
    exclude_last = FALSE
  )

  separate <- decompose_trends(
    bmw,
    exclude_last = FALSE
  )

  expect_equal(
    combined |>
      dplyr::filter(keyword == "BMW"),
    separate
  )
})


test_that("decomposition components scale with the observed series", {
  data <- make_decomposition_data()

  scaled <- data |>
    dplyr::mutate(
      hits_calibrated = hits_calibrated * 5
    )

  original <- decompose_trends(
    data,
    robust = FALSE,
    exclude_last = FALSE
  )

  transformed <- decompose_trends(
    scaled,
    robust = FALSE,
    exclude_last = FALSE
  )

  components <- c(
    "observed",
    "trend",
    "seasonal",
    "remainder",
    "seasonally_adjusted"
  )

  for (component in components) {
    expect_equal(
      transformed[[component]],
      original[[component]] * 5,
      tolerance = 1e-8
    )
  }
})


test_that("constant series can be decomposed", {
  data <- make_decomposition_data()
  data$hits_calibrated[] <- 50

  result <- decompose_trends(
    data,
    robust = FALSE,
    exclude_last = FALSE
  )

  expect_equal(
    result$trend,
    rep(50, nrow(data)),
    tolerance = 1e-8
  )

  expect_equal(
    result$seasonal,
    rep(0, nrow(data)),
    tolerance = 1e-8
  )

  expect_equal(
    result$remainder,
    rep(0, nrow(data)),
    tolerance = 1e-8
  )
})


test_that("negative observed values are supported", {
  data <- make_decomposition_data() |>
    dplyr::mutate(
      hits_calibrated = hits_calibrated - 100
    )

  result <- decompose_trends(
    data,
    exclude_last = FALSE
  )

  expect_true(all(result$observed < 0))

  expect_equal(
    result$observed,
    result$trend + result$seasonal + result$remainder,
    tolerance = 1e-10
  )
})

test_that("default seasonal periods reflect sampling frequency", {
  cases <- list(
    list(by = "month", frequency = "monthly", p = 12),
    list(by = "week", frequency = "weekly", p = 52),
    list(by = "day", frequency = "daily", p = 7),
    list(by = "hour", frequency = "hourly", p = 24)
  )

  for (case in cases) {
    t <- seq_len(3 * case$p)

    data <- tibble::tibble(
      date = seq(
        as.POSIXct("2024-01-01", tz = "UTC"),
        by = case$by,
        length.out = length(t)
      ),
      keyword = "BMW",
      hits_calibrated = 50 + 0.1 * t + 5 * sin(2 * pi * t / case$p)
    )

    result <- decompose_trends(
      data,
      exclude_last = FALSE
    )

    expect_true(
      all(result$frequency == case$frequency)
    )

    expect_true(
      all(result$seasonal_period == case$p)
    )

    expect_equal(nrow(result), nrow(data))
  }
})


test_that("custom seasonal periods are supported for minute data", {
  t <- seq_len(180)

  data <- tibble::tibble(
    date = seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = "min",
      length.out = length(t)
    ),
    keyword = "BMW",
    hits_calibrated = 50 + 0.1 * t + 5 * sin(2 * pi * t / 60)
  )

  result <- decompose_trends(
    data,
    seasonal_period = 60,
    exclude_last = FALSE
  )

  expect_true(all(result$frequency == "minute"))
  expect_true(all(result$seasonal_period == 60L))

  expect_equal(
    result$observed,
    result$trend + result$seasonal + result$remainder,
    tolerance = 1e-10
  )
})


test_that("default intraday seasonality requires sufficient history", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = "min",
      length.out = 180
    ),
    keyword = "BMW",
    hits_calibrated = seq_len(180)
  )

  expect_error(
    decompose_trends(data),
    "more than 2880 observations"
  )
})


test_that("unaligned timestamps are rejected", {
  data <- make_decomposition_data()

  data$date[10] <- data$date[10] + 1

  expect_error(
    decompose_trends(data),
    "do not align"
  )
})

test_that("the final timestamp is excluded by default", {
  data <- make_decomposition_data()

  result <- decompose_trends(data)

  expect_equal(nrow(result), nrow(data) - 1L)

  expect_equal(
    max(result$date),
    data$date[nrow(data) - 1L]
  )
})


test_that("STL requires more than two seasonal cycles", {
  for (n in c(103, 104)) {
    expect_error(
      decompose_trends(
        make_decomposition_data(n),
        exclude_last = FALSE
      ),
      "more than 104 observations"
    )
  }

  expect_no_error(
    decompose_trends(
      make_decomposition_data(105),
      exclude_last = FALSE
    )
  )
})


test_that("history requirements are evaluated after endpoint exclusion", {
  expect_error(
    decompose_trends(
      make_decomposition_data(105),
      exclude_last = TRUE
    ),
    "more than 104 observations"
  )

  expect_no_error(
    decompose_trends(
      make_decomposition_data(106),
      exclude_last = TRUE
    )
  )
})


test_that("endpoint exclusion preserves the original sampling grid", {
  data <- tibble::tibble(
    date = as.Date("2024-01-01") + c(0, 14, 21),
    keyword = "BMW",
    hits_calibrated = c(10, 30, 40)
  )

  expect_error(
    decompose_trends(
      data,
      seasonal_period = 2
    ),
    "3 observations, 1 missing"
  )
})


test_that("keywords cannot silently disappear after endpoint exclusion", {
  bmw <- make_decomposition_data()

  audi <- bmw[nrow(bmw), ] |>
    dplyr::mutate(keyword = "Audi")

  expect_error(
    decompose_trends(
      dplyr::bind_rows(bmw, audi)
    ),
    "Audi: 155 observations, 155 missing"
  )
})

test_that("explicit missing observations invalidate decomposition", {
  data <- make_decomposition_data()
  data$hits_calibrated[10] <- NA_real_

  expect_error(
    decompose_trends(data),
    "BMW: 155 observations, 1 missing"
  )
})


test_that("infinite observations invalidate decomposition", {
  data <- make_decomposition_data()
  data$hits_calibrated[10] <- Inf

  expect_error(
    decompose_trends(data),
    "1 missing or non-finite"
  )
})


test_that("absent timestamps invalidate decomposition", {
  data <- make_decomposition_data()[-10, ]

  expect_error(
    decompose_trends(data),
    "BMW: 155 observations, 1 missing"
  )
})


test_that("keyword-specific gaps are detected", {
  bmw <- make_decomposition_data()

  audi <- bmw[-10, ] |>
    dplyr::mutate(keyword = "Audi")

  expect_error(
    decompose_trends(
      dplyr::bind_rows(bmw, audi)
    ),
    "Audi: 155 observations, 1 missing"
  )
})


test_that("missing excluded endpoints do not invalidate decomposition", {
  data <- make_decomposition_data()

  data$hits_calibrated[nrow(data)] <- NA_real_

  expect_no_error(
    decompose_trends(
      data,
      exclude_last = TRUE
    )
  )

  expect_error(
    decompose_trends(
      data,
      exclude_last = FALSE
    ),
    "1 missing or non-finite"
  )
})

test_that("numeric seasonal and trend windows are supported", {
  data <- make_decomposition_data()

  result <- decompose_trends(
    data,
    s.window = 7,
    t.window = 53,
    robust = FALSE,
    exclude_last = FALSE
  )

  expected <- stats::stl(
    stats::ts(
      data$hits_calibrated,
      frequency = 52
    ),
    s.window = 7,
    t.window = 53,
    robust = FALSE
  )$time.series

  expect_equal(
    result$trend,
    as.numeric(expected[, "trend"])
  )

  expect_equal(
    result$seasonal,
    as.numeric(expected[, "seasonal"])
  )
})


test_that("periodic seasonality repeats across seasonal cycles", {
  result <- decompose_trends(
    make_decomposition_data(),
    s.window = "periodic",
    exclude_last = FALSE
  )

  expect_equal(
    result$seasonal[1:52],
    result$seasonal[53:104],
    tolerance = 1e-8
  )

  expect_equal(
    result$seasonal[1:52],
    result$seasonal[105:156],
    tolerance = 1e-8
  )
})


test_that("robust STL reduces trend distortion from isolated spikes", {
  data <- make_decomposition_data()

  data$hits_calibrated[80] <-
    data$hits_calibrated[80] + 100

  robust_fit <- decompose_trends(
    data,
    robust = TRUE,
    exclude_last = FALSE
  )

  ordinary_fit <- decompose_trends(
    data,
    robust = FALSE,
    exclude_last = FALSE
  )

  robust_rmse <- sqrt(mean(
    (robust_fit$trend - data$true_trend)^2
  ))

  ordinary_rmse <- sqrt(mean(
    (ordinary_fit$trend - data$true_trend)^2
  ))

  expect_lt(robust_rmse, ordinary_rmse)

  expect_equal(
    robust_fit$observed,
    data$hits_calibrated
  )
})

test_that("alternative numeric value columns are supported", {
  data <- make_decomposition_data() |>
    dplyr::mutate(
      alternative = hits_calibrated * 2
    )

  result <- decompose_trends(
    data,
    value = "alternative",
    exclude_last = FALSE
  )

  expect_equal(
    result$observed,
    data$alternative
  )
})


test_that("input ordering and grouping do not affect decomposition", {
  data <- make_decomposition_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(date)

  expect_equal(
    decompose_trends(reversed),
    decompose_trends(data)
  )
})


test_that("duplicate observations are rejected", {
  data <- make_decomposition_data()

  expect_error(
    decompose_trends(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per keyword per timestamp"
  )
})


test_that("invalid seasonal periods are rejected", {
  data <- make_decomposition_data()

  for (p in list(
    0,
    1,
    -1,
    2.5,
    Inf,
    NA_real_,
    numeric(),
    c(7, 52),
    "52",
    .Machine$integer.max + 1
  )) {
    expect_error(
      decompose_trends(
        data,
        seasonal_period = p
      ),
      "seasonal_period must be"
    )
  }
})


test_that("invalid seasonal smoothing windows are rejected", {
  data <- make_decomposition_data()

  for (x in list(
    0,
    3,
    5,
    8,
    7.5,
    Inf,
    NA_real_,
    NULL,
    "invalid",
    c(7, 9)
  )) {
    expect_error(
      decompose_trends(
        data,
        s.window = x
      ),
      "s.window must be"
    )
  }
})


test_that("invalid trend smoothing windows are rejected", {
  data <- make_decomposition_data()

  for (x in list(
    0,
    1,
    2,
    4,
    3.5,
    Inf,
    NA_real_,
    "53",
    c(3, 5)
  )) {
    expect_error(
      decompose_trends(
        data,
        t.window = x
      ),
      "t.window must be"
    )
  }
})


test_that("invalid logical arguments are rejected", {
  data <- make_decomposition_data()

  for (x in list(NA, 1, "TRUE", c(TRUE, FALSE))) {
    expect_error(
      decompose_trends(data, robust = x),
      "robust must be TRUE or FALSE"
    )

    expect_error(
      decompose_trends(data, exclude_last = x),
      "exclude_last must be TRUE or FALSE"
    )
  }
})


test_that("invalid datasets are rejected", {
  data <- make_decomposition_data()

  expect_error(
    decompose_trends(data[0, ]),
    "No observations available"
  )

  expect_error(
    decompose_trends(data, value = "missing"),
    "Missing required columns"
  )

  expect_error(
    decompose_trends(data, value = "keyword"),
    "must be numeric"
  )

  expect_error(
    decompose_trends(data, value = c("x", "y")),
    "non-empty column name"
  )

  invalid <- data
  invalid$date[1] <- NA

  expect_error(
    decompose_trends(invalid),
    "valid and non-missing"
  )

  invalid <- data
  invalid$date <- as.character(invalid$date)

  expect_error(
    decompose_trends(invalid),
    "Date or POSIXct"
  )

  invalid <- data
  invalid$keyword[1] <- NA_character_

  expect_error(
    decompose_trends(invalid),
    "valid and non-missing"
  )
})
