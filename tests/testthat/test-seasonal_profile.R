make_seasonal_data <- function() {
  dates <- seq(
    as.Date("2022-01-01"),
    by = "month",
    length.out = 36
  )

  seasonal <- rep(
    c(-10, -8, -4, 0, 4, 8, 10, 8, 4, 0, -4, -8),
    times = 3
  )

  tibble::tibble(
    date = dates,
    keyword = "BMW",
    observed = 50 + seasonal,
    trend = 50,
    seasonal = seasonal
  )
}

test_that("monthly profiles return the expected output schema", {
  result <- seasonal_profile(
    make_seasonal_data()
  )

  expect_named(
    result,
    c(
      "keyword",
      "period",
      "n",
      "seasonal_effect",
      "mean_trend",
      "relative_effect",
      "seasonal_index",
      "frequency",
      "method",
      "period_label",
      "input_frequency",
      "interval_seconds",
      "timezone"
    )
  )

  expect_equal(nrow(result), 12L)
  expect_equal(result$period, 1:12)
  expect_equal(result$n, rep(3, 12))
  expect_equal(result$period_label, month.abb)

  expect_true(all(result$frequency == "monthly"))
  expect_true(all(result$input_frequency == "monthly"))
  expect_true(all(result$timezone == "UTC"))
})


test_that("known seasonal effects are recovered exactly", {
  data <- make_seasonal_data()

  expected <- data$seasonal[1:12]

  median_profile <- seasonal_profile(
    data,
    method = "median"
  )

  stl_profile <- seasonal_profile(
    data,
    method = "stl"
  )

  expect_equal(
    median_profile$seasonal_effect,
    expected
  )

  expect_equal(
    stl_profile$seasonal_effect,
    expected
  )

  expect_equal(
    median_profile$relative_effect,
    expected / 50
  )

  expect_equal(
    median_profile$seasonal_index,
    100 * (1 + expected / 50)
  )
})


test_that("seasonal indices use the overall mean trend", {
  data <- make_seasonal_data()

  data$trend <- seq(
    40,
    60,
    length.out = nrow(data)
  )

  data$observed <- data$trend + data$seasonal

  result <- seasonal_profile(data)

  expect_equal(
    result$mean_trend,
    rep(mean(data$trend), 12)
  )

  expect_equal(
    result$relative_effect,
    result$seasonal_effect / mean(data$trend)
  )
})

test_that("median profiles resist isolated observed spikes", {
  data <- make_seasonal_data()

  original <- seasonal_profile(data)

  data$observed[1] <- data$observed[1] + 100

  modified <- seasonal_profile(data)

  expect_equal(
    modified$seasonal_effect,
    original$seasonal_effect
  )
})


test_that("STL profiles use the supplied seasonal component", {
  data <- make_seasonal_data()

  original <- seasonal_profile(
    data,
    method = "stl"
  )

  data$observed <- data$observed + 100

  modified <- seasonal_profile(
    data,
    method = "stl"
  )

  expect_equal(original, modified)
})


test_that("median and STL methods estimate different quantities", {
  data <- make_seasonal_data()

  data$observed <- data$observed + 5

  median_profile <- seasonal_profile(
    data,
    method = "median"
  )

  stl_profile <- seasonal_profile(
    data,
    method = "stl"
  )

  expect_equal(
    median_profile$seasonal_effect,
    stl_profile$seasonal_effect + 5
  )
})


test_that("seasonal profiles are not forcibly centered", {
  data <- make_seasonal_data()

  data$observed <- data$trend + 5

  result <- seasonal_profile(
    data,
    method = "median"
  )

  expect_equal(
    result$seasonal_effect,
    rep(5, 12)
  )

  expect_equal(
    result$seasonal_index,
    rep(110, 12)
  )
})

test_that("weekly profiles use ISO week numbering", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2020-12-21"),
      by = "week",
      length.out = 4
    ),
    keyword = "BMW",
    observed = 50,
    trend = 50,
    seasonal = 0
  )

  result <- seasonal_profile(data)

  expect_equal(
    result$period,
    c(1, 2, 52, 53)
  )

  expect_equal(
    result$period_label,
    c("W01", "W02", "W52", "W53")
  )
})


test_that("daily profiles preserve calendar alignment across leap years", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2023-01-01"),
      as.Date("2024-12-31"),
      by = "day"
    ),
    keyword = "BMW",
    observed = 50,
    trend = 50,
    seasonal = 0
  )

  result <- seasonal_profile(
    data,
    frequency = "daily"
  )

  expect_equal(nrow(result), 366L)

  # February 28
  expect_equal(
    result$n[result$period == 59],
    2
  )

  # February 29
  expect_equal(
    result$n[result$period == 60],
    1
  )

  # March 1
  expect_equal(
    result$n[result$period == 61],
    2
  )

  expect_equal(
    result$n[result$period == 366],
    2
  )
})


test_that("day-of-week profiles begin on Monday", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2024-01-01"),
      by = "day",
      length.out = 28
    ),
    keyword = "BMW",
    observed = 50,
    trend = 50,
    seasonal = 0
  )

  result <- seasonal_profile(data)

  expect_equal(result$period, 1:7)
  expect_equal(result$n, rep(4, 7))

  expect_equal(
    result$period_label,
    c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
  )
})

make_hourly_seasonal_data <- function(n = 168L) {
  dates <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    by = "hour",
    length.out = n
  )

  seasonal <- 5 *
    sin(
      2 * pi * lubridate::hour(dates) / 24
    )

  tibble::tibble(
    date = dates,
    keyword = "BMW",
    observed = 50 + seasonal,
    trend = 50,
    seasonal = seasonal
  )
}


test_that("hourly observations default to hour-of-day profiles", {
  result <- seasonal_profile(
    make_hourly_seasonal_data()
  )

  expect_equal(nrow(result), 24L)
  expect_equal(result$period, 0:23)
  expect_equal(result$n, rep(7, 24))

  expect_equal(
    result$period_label,
    sprintf("%02d:00", 0:23)
  )

  expect_equal(
    result$interval_seconds,
    rep(3600, 24)
  )
})


test_that("hour-of-week profiles use Monday midnight as period zero", {
  result <- seasonal_profile(
    make_hourly_seasonal_data(),
    frequency = "hour_of_week"
  )

  expect_equal(nrow(result), 168L)
  expect_equal(result$period, 0:167)
  expect_true(all(result$n == 1))

  expect_equal(
    result$period_label[1],
    "Mon 00:00"
  )

  expect_equal(
    result$period_label[168],
    "Sun 23:00"
  )
})


test_that("minute profiles use sampling-interval clock-time bins", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = 300,
      length.out = 576
    ),
    keyword = "BMW",
    observed = 50,
    trend = 50,
    seasonal = 0
  )

  result <- seasonal_profile(data)

  expect_equal(nrow(result), 288L)
  expect_equal(result$period, 0:287)
  expect_true(all(result$n == 2))

  expect_equal(
    result$period_label[c(1, 2, 288)],
    c("00:00:00", "00:05:00", "23:55:00")
  )
})


test_that("subminute profiles retain second-level labels", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = 30,
      length.out = 4
    ),
    keyword = "BMW",
    observed = 50,
    trend = 50,
    seasonal = 0
  )

  result <- seasonal_profile(data)

  expect_equal(result$period, 0:3)

  expect_equal(
    result$period_label,
    c(
      "00:00:00",
      "00:00:30",
      "00:01:00",
      "00:01:30"
    )
  )
})

test_that("intraday profiles respect the requested timezone", {
  data <- make_hourly_seasonal_data()

  utc <- seasonal_profile(
    data,
    tz = "UTC",
    method = "stl"
  )

  local <- seasonal_profile(
    data,
    tz = "America/Los_Angeles",
    method = "stl"
  )

  # January: midnight UTC corresponds to 16:00 PST

  expect_equal(
    utc$seasonal_effect[utc$period == 0],
    local$seasonal_effect[local$period == 16]
  )

  expect_true(
    all(local$timezone == "America/Los_Angeles")
  )

  expect_equal(sum(local$n), nrow(data))
})


test_that("non-intraday profiles always use UTC", {
  data <- make_seasonal_data()

  expect_equal(
    seasonal_profile(data, tz = "UTC"),
    seasonal_profile(
      data,
      tz = "America/Los_Angeles"
    )
  )
})


test_that("spring daylight saving transition omits the skipped hour", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct(
        "2024-03-10 08:00:00",
        tz = "UTC"
      ),
      by = "hour",
      length.out = 23
    ),
    keyword = "BMW",
    observed = 50,
    trend = 50,
    seasonal = 0
  )

  result <- seasonal_profile(
    data,
    tz = "America/Los_Angeles"
  )

  expect_equal(nrow(result), 23L)
  expect_false(2 %in% result$period)
  expect_equal(sum(result$n), 23)
})


test_that("autumn daylight saving transition combines repeated hours", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct(
        "2024-11-03 07:00:00",
        tz = "UTC"
      ),
      by = "hour",
      length.out = 25
    ),
    keyword = "BMW",
    observed = 50,
    trend = 50,
    seasonal = 0
  )

  result <- seasonal_profile(
    data,
    tz = "America/Los_Angeles"
  )

  expect_equal(nrow(result), 24L)

  expect_equal(
    result$n[result$period == 1],
    2
  )

  expect_equal(sum(result$n), 25)
})

test_that("missing seasonal observations reduce contributing counts", {
  data <- make_seasonal_data()

  data$observed[1] <- NA_real_

  result <- seasonal_profile(data)

  expect_equal(result$n[1], 2)

  expect_equal(
    result$seasonal_effect[1],
    -10
  )
})


test_that("periods with no finite seasonal values return missing effects", {
  data <- make_seasonal_data()

  data$observed[c(1, 13, 25)] <- NA_real_

  result <- seasonal_profile(data)

  expect_equal(result$n[1], 0)

  expect_true(is.na(result$seasonal_effect[1]))
  expect_true(is.na(result$relative_effect[1]))
  expect_true(is.na(result$seasonal_index[1]))
})


test_that("absent observations are not imputed", {
  data <- make_seasonal_data()[-13, ]

  result <- seasonal_profile(data)

  expect_equal(result$n[1], 2)
  expect_equal(sum(result$n), nrow(data))
})


test_that("nonpositive mean trend invalidates relative effects", {
  for (reference in c(0, -10)) {
    data <- make_seasonal_data()

    data$trend[] <- reference

    result <- seasonal_profile(
      data,
      method = "stl"
    )

    expect_true(
      all(is.finite(result$seasonal_effect))
    )

    expect_true(all(is.na(result$relative_effect)))
    expect_true(all(is.na(result$seasonal_index)))
  }
})


test_that("missing trend references invalidate normalization", {
  data <- make_seasonal_data()

  data$trend[] <- NA_real_

  result <- seasonal_profile(
    data,
    method = "stl"
  )

  expect_true(
    all(is.finite(result$seasonal_effect))
  )

  expect_true(all(is.na(result$mean_trend)))
  expect_true(all(is.na(result$relative_effect)))
  expect_true(all(is.na(result$seasonal_index)))
})

test_that("relative seasonal effects are scale invariant", {
  data <- make_seasonal_data()

  scaled <- data |>
    dplyr::mutate(
      dplyr::across(
        c(observed, trend, seasonal),
        ~ .x * 5
      )
    )

  original <- seasonal_profile(data)
  transformed <- seasonal_profile(scaled)

  expect_equal(
    transformed$seasonal_effect,
    original$seasonal_effect * 5
  )

  expect_equal(
    transformed$mean_trend,
    original$mean_trend * 5
  )

  expect_equal(
    transformed$relative_effect,
    original$relative_effect
  )

  expect_equal(
    transformed$seasonal_index,
    original$seasonal_index
  )
})


test_that("keywords are profiled independently", {
  bmw <- make_seasonal_data()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      observed = trend - seasonal,
      seasonal = -seasonal
    )

  combined <- seasonal_profile(
    dplyr::bind_rows(bmw, audi)
  )

  expect_equal(nrow(combined), 24L)

  expect_equal(
    combined |>
      dplyr::filter(keyword == "BMW"),
    seasonal_profile(bmw)
  )

  expect_equal(
    combined |>
      dplyr::filter(keyword == "Audi"),
    seasonal_profile(audi)
  )
})


test_that("input ordering and grouping do not affect profiles", {
  data <- make_seasonal_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(date)

  expect_equal(
    seasonal_profile(reversed),
    seasonal_profile(data)
  )
})


test_that("unrelated metadata cannot mask function arguments", {
  data <- make_seasonal_data()

  metadata <- data |>
    dplyr::mutate(
      method = "stl",
      frequency = "weekly",
      interval = 1,
      tz = "invalid",
      intraday = TRUE
    )

  expect_equal(
    seasonal_profile(metadata),
    seasonal_profile(data)
  )
})

test_that("unsupported profile resolutions are rejected", {
  monthly <- make_seasonal_data()

  expect_error(
    seasonal_profile(
      monthly,
      frequency = "weekly"
    ),
    "Weekly profiles cannot"
  )

  expect_error(
    seasonal_profile(
      monthly,
      frequency = "day_of_week"
    ),
    "Daily profiles require"
  )

  expect_error(
    seasonal_profile(
      monthly,
      frequency = "hour_of_day"
    ),
    "Intraday profiles require"
  )

  hourly <- make_hourly_seasonal_data()

  two_hourly <- hourly[
    seq(1, nrow(hourly), by = 2),
  ]

  expect_error(
    seasonal_profile(
      two_hourly,
      frequency = "hour_of_day"
    ),
    "Hourly profiles require"
  )
})


test_that("unaligned timestamps are rejected", {
  data <- make_hourly_seasonal_data()

  data$date[10] <- data$date[10] + 60

  expect_error(
    seasonal_profile(data),
    "do not align"
  )
})


test_that("invalid timezones are rejected", {
  data <- make_seasonal_data()

  for (zone in list(
    "invalid",
    NA_character_,
    NULL,
    1,
    c("UTC", "America/Los_Angeles")
  )) {
    expect_error(
      seasonal_profile(data, tz = zone),
      "Invalid timezone"
    )
  }
})


test_that("invalid datasets are rejected", {
  data <- make_seasonal_data()

  expect_error(
    seasonal_profile(list()),
    "data must be a data frame"
  )

  expect_error(
    seasonal_profile(data[0, ]),
    "No decomposition observations available"
  )

  expect_error(
    seasonal_profile(
      dplyr::select(data, -seasonal)
    ),
    "Missing required columns"
  )

  expect_error(
    seasonal_profile(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per keyword per timestamp"
  )

  invalid <- data
  invalid$trend <- as.character(invalid$trend)

  expect_error(
    seasonal_profile(invalid),
    "Decomposition components must be numeric"
  )

  invalid <- data
  invalid$date <- as.character(invalid$date)

  expect_error(
    seasonal_profile(invalid),
    "Date or POSIXct"
  )

  invalid <- data
  invalid$keyword[1] <- NA_character_

  expect_error(
    seasonal_profile(invalid),
    "valid and non-missing"
  )
})

test_that("STL decomposition can be profiled directly", {
  t <- seq_len(156)

  data <- tibble::tibble(
    date = seq(
      as.Date("2022-01-02"),
      by = "week",
      length.out = length(t)
    ),
    keyword = "BMW",
    hits_calibrated = 50 + 0.1 * t + 5 * sin(2 * pi * t / 52)
  )

  decomposition <- decompose_trends(data)

  result <- seasonal_profile(
    decomposition,
    method = "stl"
  )

  expect_true(all(result$frequency == "weekly"))

  expect_equal(
    sum(result$n),
    nrow(decomposition)
  )

  expect_true(
    all(is.finite(result$seasonal_index))
  )

  expect_equal(
    result$mean_trend,
    rep(
      mean(decomposition$trend),
      nrow(result)
    )
  )
})
