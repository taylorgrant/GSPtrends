test_that("standard sampling frequencies are identified", {
  cases <- list(
    list(by = "month", frequency = "monthly", period = 12L),
    list(by = "week", frequency = "weekly", period = 52L),
    list(by = "day", frequency = "daily", period = 7L),
    list(by = "hour", frequency = "hourly", period = 24L),
    list(by = "min", frequency = "minute", period = 1440L),
    list(by = "30 sec", frequency = "subminute", period = 2880L)
  )

  for (case in cases) {
    data <- tibble::tibble(
      date = seq(
        as.POSIXct("2024-01-01", tz = "UTC"),
        by = case$by,
        length.out = 120
      )
    )

    info <- infer_frequency(data)

    expect_identical(info$frequency, case$frequency)
    expect_identical(info$seasonal_period, case$period)
    expect_true(info$regular)
    expect_true(info$aligned)
    expect_equal(info$n_observations, 120)
    expect_equal(info$n_expected, 120)
    expect_equal(info$n_missing, 0)
    expect_equal(info$coverage, 1)
  }
})


test_that("multiple keywords do not inflate timestamp counts", {
  dates <- seq(
    as.Date("2024-01-01"),
    by = "week",
    length.out = 156
  )

  data <- tidyr::expand_grid(
    keyword = c("BMW", "Audi", "Lexus"),
    date = dates
  )

  info <- infer_frequency(data)

  expect_equal(info$n_observations, 156)
  expect_equal(info$n_expected, 156)
  expect_true(info$stl_eligible)
})


test_that("timestamp ordering does not affect inference", {
  dates <- seq(
    as.Date("2024-01-01"),
    by = "week",
    length.out = 156
  )

  expect_equal(
    infer_frequency(tibble::tibble(date = dates)),
    infer_frequency(tibble::tibble(date = rev(dates)))
  )
})


test_that("missing timestamps are identified on aligned grids", {
  dates <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    by = "hour",
    length.out = 100
  )

  data <- tibble::tibble(date = dates[-c(10, 20, 30)])

  info <- infer_frequency(data)

  expect_identical(info$frequency, "hourly")
  expect_false(info$regular)
  expect_true(info$aligned)
  expect_equal(info$n_expected, 100)
  expect_equal(info$n_missing, 3)
  expect_equal(info$coverage, 0.97)
  expect_false(info$stl_eligible)
})


test_that("missing calendar months are identified", {
  dates <- seq(
    as.Date("2024-01-01"),
    by = "month",
    length.out = 36
  )

  data <- tibble::tibble(date = dates[-c(5, 10)])

  info <- infer_frequency(data)

  expect_identical(info$frequency, "monthly")
  expect_false(info$regular)
  expect_true(info$aligned)
  expect_equal(info$n_expected, 36)
  expect_equal(info$n_missing, 2)
  expect_true(is.na(info$interval_seconds))
})


test_that("unaligned timestamps do not produce a valid grid", {
  data <- tibble::tibble(
    date = as.POSIXct("2024-01-01", tz = "UTC") +
      c(0, 3600, 7200, 10800, 12600)
  )

  info <- infer_frequency(data)

  expect_identical(info$frequency, "hourly")
  expect_false(info$regular)
  expect_false(info$aligned)
  expect_true(is.na(info$n_expected))
  expect_true(is.na(info$coverage))
  expect_false(info$stl_eligible)
})


test_that("frequency inference uses UTC timestamps", {
  dates <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    by = "month",
    length.out = 36
  )

  local_dates <- lubridate::with_tz(
    dates,
    "America/Los_Angeles"
  )

  expect_equal(
    infer_frequency(tibble::tibble(date = dates)),
    infer_frequency(tibble::tibble(date = local_dates))
  )
})


test_that("modal interval ties favor the shorter interval", {
  data <- tibble::tibble(
    date = as.POSIXct("2024-01-01", tz = "UTC") +
      c(0, 3600, 10800)
  )

  info <- infer_frequency(data)

  expect_equal(info$interval_seconds, 3600)
  expect_true(info$aligned)
  expect_false(info$regular)
})


test_that("STL eligibility requires more than two cycles", {
  for (n in c(103, 104, 105)) {
    data <- tibble::tibble(
      date = seq(
        as.Date("2024-01-01"),
        by = "week",
        length.out = n
      )
    )

    expect_identical(
      infer_frequency(data)$stl_eligible,
      n > 104
    )
  }
})


test_that("unsupported sampling frequencies are identified", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2024-01-01"),
      by = "2 days",
      length.out = 20
    )
  )

  info <- infer_frequency(data)

  expect_identical(info$frequency, "other")
  expect_true(info$regular)
  expect_true(info$aligned)
  expect_false(info$stl_eligible)
})


test_that("invalid timestamp inputs are rejected", {
  expect_error(
    infer_frequency(tibble::tibble(x = 1)),
    "date column"
  )

  expect_error(
    infer_frequency(tibble::tibble(date = c("2024-01-01"))),
    "Date or POSIXct"
  )

  expect_error(
    infer_frequency(tibble::tibble(
      date = as.Date(c("2024-01-01", NA))
    )),
    "cannot be missing"
  )

  expect_error(
    infer_frequency(tibble::tibble(
      date = as.Date("2024-01-01")
    )),
    "At least two"
  )

  expect_error(
    infer_frequency(tibble::tibble(
      date = as.Date(c(0, Inf), origin = "1970-01-01")
    )),
    "must be finite"
  )
})

test_that("NULL baselines are supported", {
  data <- tibble::tibble(
    date = as.Date("2024-01-01")
  )

  expect_null(parse_baseline(NULL))
  expect_identical(filter_baseline(data, NULL), data)
})


test_that("date-only end boundaries include the entire day", {
  bounds <- parse_baseline(
    c("2024-01-01", "2024-01-31")
  )

  expect_equal(
    bounds$start,
    as.POSIXct("2024-01-01", tz = "UTC")
  )

  expect_equal(
    bounds$end,
    as.POSIXct("2024-02-01", tz = "UTC")
  )

  expect_false(bounds$end_inclusive)
})


test_that("Date vectors produce date-only boundaries", {
  expect_equal(
    parse_baseline(as.Date(c("2024-01-01", "2024-01-31"))),
    parse_baseline(c("2024-01-01", "2024-01-31"))
  )
})


test_that("explicit datetime boundaries are inclusive", {
  bounds <- parse_baseline(
    c("2024-01-01 06:00:00", "2024-01-01 18:00:00")
  )

  expect_equal(
    bounds$end,
    as.POSIXct("2024-01-01 18:00:00", tz = "UTC")
  )

  expect_true(bounds$end_inclusive)
})


test_that("mixed date and datetime boundaries are supported", {
  bounds <- parse_baseline(
    c("2024-01-01", "2024-01-02 18:30:00")
  )

  expect_equal(
    bounds$end,
    as.POSIXct("2024-01-02 18:30:00", tz = "UTC")
  )

  expect_true(bounds$end_inclusive)
})


test_that("calendar-day boundaries account for daylight saving", {
  bounds <- parse_baseline(
    c("2024-03-10", "2024-03-10"),
    tz = "America/Los_Angeles"
  )

  expect_equal(
    as.numeric(difftime(
      bounds$end,
      bounds$start,
      units = "hours"
    )),
    23
  )
})


test_that("baseline filtering preserves the complete end day", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = "hour",
      length.out = 72
    )
  )

  result <- filter_baseline(
    data,
    c("2024-01-02", "2024-01-02")
  )

  expect_equal(nrow(result), 24)

  expect_equal(
    max(result$date),
    as.POSIXct("2024-01-02 23:00:00", tz = "UTC")
  )
})


test_that("baseline filtering includes explicit endpoint timestamps", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = "hour",
      length.out = 24
    )
  )

  result <- filter_baseline(
    data,
    c("2024-01-01 06:00:00", "2024-01-01 18:00:00")
  )

  expect_equal(nrow(result), 13)
})


test_that("baseline filtering preserves Date class", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2024-01-01"),
      by = "day",
      length.out = 31
    )
  )

  result <- filter_baseline(
    data,
    c("2024-01-10", "2024-01-20")
  )

  expect_s3_class(result$date, "Date")
  expect_equal(nrow(result), 11)
})


test_that("invalid baselines are rejected", {
  expect_error(
    parse_baseline("2024-01-01"),
    "valid start and end"
  )

  expect_error(
    parse_baseline(c("2024-02-01", "2024-01-01")),
    "Invalid baseline"
  )

  expect_error(
    parse_baseline(c("invalid", "2024-01-01")),
    "Invalid baseline"
  )

  expect_error(
    parse_baseline(c(1, 2)),
    "valid start and end"
  )

  expect_error(
    parse_baseline(
      c("2024-01-01", "2024-02-01"),
      tz = "invalid"
    ),
    "Invalid timezone"
  )
})

test_that("calendar frequencies return appropriate default windows", {
  expect_identical(
    default_windows(list(frequency = "monthly")),
    c(1L, 3L, 6L, 12L)
  )

  expect_identical(
    default_windows(list(frequency = "weekly")),
    c(4L, 13L, 26L, 52L)
  )

  expect_identical(
    default_windows(list(frequency = "daily")),
    c(7L, 14L, 28L, 90L)
  )
})


test_that("intraday windows reflect the sampling interval", {
  expect_identical(
    default_windows(list(
      frequency = "hourly",
      interval_seconds = 3600
    )),
    c(6L, 12L, 24L, 48L)
  )

  expect_identical(
    default_windows(list(
      frequency = "minute",
      interval_seconds = 300
    )),
    c(1L, 3L, 6L, 12L)
  )

  expect_identical(
    default_windows(list(
      frequency = "subminute",
      interval_seconds = 30
    )),
    c(2L, 10L, 30L, 60L)
  )
})


test_that("fractional observation windows are excluded", {
  expect_identical(
    default_windows(list(
      frequency = "minute",
      interval_seconds = 120
    )),
    c(15L, 30L)
  )
})


test_that("unsupported frequencies reject default windows", {
  expect_error(
    default_windows(list(frequency = "other")),
    "Unsupported frequency"
  )
})


test_that("annual periods reflect the sampling frequency", {
  expect_identical(
    default_annual_period(list(frequency = "monthly")),
    12L
  )

  expect_identical(
    default_annual_period(list(frequency = "weekly")),
    52L
  )

  expect_identical(
    default_annual_period(list(frequency = "daily")),
    365L
  )

  expect_identical(
    default_annual_period(list(
      frequency = "hourly",
      interval_seconds = 3600
    )),
    8760L
  )

  expect_identical(
    default_annual_period(list(
      frequency = "minute",
      interval_seconds = 60
    )),
    525600L
  )
})

test_that("expected grids restore missing weekly observations", {
  dates <- seq(
    as.Date("2024-01-01"),
    by = "week",
    length.out = 20
  )

  data <- tibble::tibble(date = dates[-c(5, 10)])

  expect_equal(expected_timestamps(data), dates)
  expect_s3_class(expected_timestamps(data), "Date")
})


test_that("expected grids restore missing calendar months", {
  dates <- seq(
    as.Date("2024-01-01"),
    by = "month",
    length.out = 36
  )

  data <- tibble::tibble(date = dates[-c(5, 10)])

  expect_equal(expected_timestamps(data), dates)
})


test_that("expected grids restore missing intraday observations", {
  dates <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    by = "hour",
    length.out = 100
  )

  data <- tibble::tibble(date = dates[-c(5, 10)])

  expect_equal(expected_timestamps(data), dates)
  expect_s3_class(expected_timestamps(data), "POSIXct")
})


test_that("precomputed frequency metadata can be reused", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2024-01-01"),
      by = "week",
      length.out = 20
    )
  )

  info <- infer_frequency(data)

  expect_equal(
    expected_timestamps(data, info),
    expected_timestamps(data)
  )
})


test_that("unaligned timestamp grids are rejected", {
  data <- tibble::tibble(
    date = as.POSIXct("2024-01-01", tz = "UTC") +
      c(0, 3600, 7200, 10800, 12600)
  )

  expect_error(
    expected_timestamps(data),
    "do not align"
  )
})

test_that("calendar windows are formatted correctly", {
  expect_identical(
    format_window(13, list(frequency = "weekly")),
    "13-week"
  )

  expect_identical(
    format_window(3, list(frequency = "monthly")),
    "3-month"
  )

  expect_identical(
    format_window(7, list(frequency = "daily")),
    "7-day"
  )
})


test_that("intraday windows use meaningful duration units", {
  expect_identical(
    format_window(
      24,
      list(
        frequency = "hourly",
        interval_seconds = 3600
      )
    ),
    "1-day"
  )

  expect_identical(
    format_window(
      12,
      list(
        frequency = "minute",
        interval_seconds = 300
      )
    ),
    "1-hour"
  )

  expect_identical(
    format_window(
      5,
      list(
        frequency = "minute",
        interval_seconds = 60
      )
    ),
    "5-minute"
  )

  expect_identical(
    format_window(
      1,
      list(
        frequency = "subminute",
        interval_seconds = 30
      )
    ),
    "30-second"
  )
})


test_that("regular smoothing labels use temporal units", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2024-01-01"),
      by = "week",
      length.out = 20
    )
  )

  expect_identical(
    smoothing_label(data, 13, "trailing"),
    "13-week trailing moving average"
  )

  expect_identical(
    smoothing_label(data, 13),
    "13-week moving average"
  )
})


test_that("irregular smoothing labels use observation units", {
  dates <- seq(
    as.Date("2024-01-01"),
    by = "week",
    length.out = 20
  )

  data <- tibble::tibble(date = dates[-5])

  expect_identical(
    smoothing_label(data, 13, "centered"),
    "13-observation centered moving average"
  )
})


test_that("smoothing labels tolerate insufficient timestamps", {
  data <- tibble::tibble(
    date = as.Date("2024-01-01")
  )

  expect_identical(
    smoothing_label(data, 13),
    "13-observation moving average"
  )
})
