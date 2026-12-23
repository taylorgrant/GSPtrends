make_event_data <- function() {
  dates <- seq(
    as.Date("2024-01-01"),
    by = "day",
    length.out = 30
  )

  interest <- rep(50, 30)

  interest[11:13] <- c(75, 100, 75)
  interest[14:18] <- 60

  tibble::tibble(
    date = dates,
    keyword = "BMW",
    hits_calibrated = interest
  )
}


run_test_event <- function(
  data = make_event_data(),
  ...
) {
  event_analysis(
    data,
    event_start = "2024-01-11",
    event_end = "2024-01-13",
    pre_periods = 5,
    post_periods = 5,
    ...
  )
}

test_that("event analysis returns the expected list structure", {
  result <- run_test_event()

  expect_named(
    result,
    c("summary", "data", "config")
  )

  expect_equal(nrow(result$summary), 1L)
  expect_equal(nrow(result$data), 13L)

  expect_equal(result$config$pre_periods, 5L)
  expect_equal(result$config$event_periods, 3L)
  expect_equal(result$config$post_periods, 5L)
})


test_that("event metrics match known analytical results", {
  result <- run_test_event()$summary

  expect_equal(result$baseline_mean, 50)
  expect_equal(result$event_mean, 250 / 3)
  expect_equal(result$post_mean, 60)

  expect_equal(result$event_lift, 2 / 3)
  expect_equal(result$peak_lift, 1)
  expect_equal(result$post_lift, 0.2)
  expect_equal(result$retained_lift, 0.3)

  expect_equal(result$cumulative_observed, 250)
  expect_equal(result$cumulative_expected, 150)
  expect_equal(result$cumulative_excess, 100)
  expect_equal(result$relative_excess, 2 / 3)
})


test_that("event peak timing is calculated correctly", {
  result <- run_test_event()$summary

  expect_equal(result$peak_interest, 100)

  expect_equal(
    result$peak_date,
    as.POSIXct("2024-01-12", tz = "UTC")
  )

  expect_equal(result$time_to_peak, 1)
  expect_equal(result$time_to_peak_hours, 24)
  expect_equal(result$time_to_peak_periods, 1)
})


test_that("event panel metrics are internally consistent", {
  result <- run_test_event()$data

  expect_equal(
    result$relative_period,
    -5:7
  )

  expect_equal(
    result$excess,
    result$observed - result$expected
  )

  expect_equal(
    result$relative_deviation,
    result$observed / result$expected - 1
  )

  expect_true(all(result$expected == 50))
})


test_that("event lift equals relative cumulative excess", {
  result <- run_test_event()$summary

  expect_equal(
    result$event_lift,
    result$relative_excess
  )
})

test_that("competitive share uses the complete keyword universe", {
  bmw <- make_event_data()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      hits_calibrated = 50
    )

  result <- run_test_event(
    dplyr::bind_rows(bmw, audi)
  )

  bmw_summary <- result$summary |>
    dplyr::filter(keyword == "BMW")

  expected_event_share <- mean(
    c(75 / 125, 100 / 150, 75 / 125)
  )

  expect_equal(bmw_summary$baseline_share, 0.5)

  expect_equal(
    bmw_summary$event_share,
    expected_event_share
  )

  expect_equal(
    bmw_summary$event_share_change,
    expected_event_share - 0.5
  )

  share_totals <- result$data |>
    dplyr::group_by(date) |>
    dplyr::summarise(
      total = sum(share),
      .groups = "drop"
    )

  expect_true(
    all(abs(share_totals$total - 1) < 1e-10)
  )
})


test_that("missing competitors invalidate share but not interest", {
  bmw <- make_event_data()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      hits_calibrated = 50
    )

  audi <- audi[-12, ]

  expect_warning(
    result <- run_test_event(
      dplyr::bind_rows(bmw, audi)
    ),
    "incomplete observations"
  )

  bmw_summary <- result$summary |>
    dplyr::filter(keyword == "BMW")

  expect_true(bmw_summary$event_complete)
  expect_false(bmw_summary$event_share_complete)

  expect_equal(bmw_summary$event_lift, 2 / 3)
  expect_true(is.na(bmw_summary$event_share))
})

test_that("weekly events align to the observed weekly grid", {
  data <- make_event_data()

  data$date <- seq(
    as.Date("2024-01-07"),
    by = "week",
    length.out = nrow(data)
  )

  result <- event_analysis(
    data,
    event_start = "2024-02-14",
    event_end = "2024-02-16",
    pre_periods = 3,
    post_periods = 3
  )

  expect_equal(result$config$frequency, "weekly")
  expect_equal(result$config$event_periods, 1L)

  expect_equal(
    result$config$event_period_start,
    as.POSIXct("2024-02-11", tz = "UTC")
  )
})


test_that("monthly events align to calendar months", {
  data <- make_event_data()

  data$date <- seq(
    as.Date("2023-01-01"),
    by = "month",
    length.out = nrow(data)
  )

  result <- event_analysis(
    data,
    event_start = "2023-06-15",
    event_end = "2023-07-10",
    pre_periods = 3,
    post_periods = 3
  )

  expect_equal(result$config$frequency, "monthly")
  expect_equal(result$config$event_periods, 2L)

  expect_equal(
    result$config$event_period_start,
    as.POSIXct("2023-06-01", tz = "UTC")
  )

  expect_equal(
    result$config$event_period_end,
    as.POSIXct("2023-07-01", tz = "UTC")
  )
})


test_that("date-only hourly events include the entire day", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = "hour",
      length.out = 120
    ),
    keyword = "BMW",
    hits_calibrated = 50
  )

  result <- event_analysis(
    data,
    event_start = "2024-01-03",
    pre_periods = 24,
    post_periods = 24
  )

  expect_equal(result$config$frequency, "hourly")
  expect_equal(result$config$event_periods, 24L)

  expect_equal(
    result$config$event_period_end,
    as.POSIXct("2024-01-03 23:00:00", tz = "UTC")
  )
})


test_that("explicit datetime boundaries include the final period", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = "hour",
      length.out = 120
    ),
    keyword = "BMW",
    hits_calibrated = 50
  )

  result <- event_analysis(
    data,
    event_start = "2024-01-03 12:30:00",
    event_end = "2024-01-03 14:30:00",
    pre_periods = 3,
    post_periods = 3
  )

  expect_equal(result$config$event_periods, 3L)

  event_rows <- result$data |>
    dplyr::filter(period == "event")

  expect_equal(
    event_rows$relative_hour,
    c(-0.5, 0.5, 1.5)
  )

  expect_equal(
    event_rows$relative_period,
    0:2
  )
})


test_that("intraday defaults reflect the sampling interval", {
  for (interval in c(30, 300, 3600)) {
    default_n <- if (interval == 3600) {
      24
    } else {
      3600 / interval
    }

    data <- tibble::tibble(
      date = seq(
        as.POSIXct("2024-01-01", tz = "UTC"),
        by = interval,
        length.out = 5 * default_n
      ),
      keyword = "BMW",
      hits_calibrated = 50
    )

    result <- event_analysis(
      data,
      event_start = data$date[2 * default_n]
    )

    expect_equal(result$config$pre_periods, default_n)
    expect_equal(result$config$post_periods, default_n)
    expect_equal(result$config$event_periods, 1L)
  }
})

test_that("incomplete pre-event windows invalidate the baseline", {
  data <- make_event_data()[-8, ]

  expect_warning(
    result <- run_test_event(data),
    "incomplete observations"
  )

  summary <- result$summary

  expect_false(summary$pre_complete)
  expect_equal(summary$pre_coverage, 0.8)

  expect_true(is.na(summary$baseline_mean))
  expect_true(is.na(summary$event_lift))
  expect_true(is.na(summary$cumulative_excess))

  expect_equal(summary$event_mean, 250 / 3)
})


test_that("incomplete event windows invalidate event metrics", {
  data <- make_event_data()[-12, ]

  expect_warning(
    result <- run_test_event(data),
    "incomplete observations"
  )

  summary <- result$summary

  expect_false(summary$event_complete)
  expect_equal(summary$event_coverage, 2 / 3)

  expect_true(is.na(summary$event_mean))
  expect_true(is.na(summary$peak_interest))
  expect_true(is.na(summary$event_lift))
  expect_true(is.na(summary$cumulative_observed))

  expect_equal(summary$baseline_mean, 50)
  expect_equal(summary$post_lift, 0.2)
})


test_that("incomplete post-event windows preserve event metrics", {
  data <- make_event_data()[-16, ]

  expect_warning(
    result <- run_test_event(data),
    "incomplete observations"
  )

  summary <- result$summary

  expect_false(summary$post_complete)
  expect_true(is.na(summary$post_mean))
  expect_true(is.na(summary$retained_lift))

  expect_equal(summary$event_lift, 2 / 3)
})


test_that("excluded final observations reduce window coverage", {
  data <- make_event_data()[1:18, ]

  expect_warning(
    excluded <- run_test_event(
      data,
      exclude_last = TRUE
    ),
    "incomplete observations"
  )

  included <- run_test_event(
    data,
    exclude_last = FALSE
  )

  expect_equal(excluded$summary$post_coverage, 0.8)
  expect_equal(included$summary$post_coverage, 1)

  expect_true(is.na(excluded$summary$post_lift))
  expect_equal(included$summary$post_lift, 0.2)
})


test_that("zero baselines invalidate relative lift", {
  data <- make_event_data()

  data$hits_calibrated[6:10] <- 0

  expect_warning(
    result <- run_test_event(data),
    "incomplete share coverage"
  )

  summary <- result$summary

  expect_equal(summary$baseline_mean, 0)
  expect_true(is.na(summary$event_lift))
  expect_true(is.na(summary$relative_excess))
  expect_true(is.na(summary$retained_lift))

  expect_equal(summary$cumulative_excess, 250)
})


test_that("nonpositive event lift invalidates retained lift", {
  data <- make_event_data()

  data$hits_calibrated[11:13] <- 40

  result <- run_test_event(data)$summary

  expect_equal(result$event_lift, -0.2)
  expect_true(is.na(result$retained_lift))
})

test_that("relative event metrics are invariant to positive scaling", {
  data <- make_event_data()

  scaled <- data |>
    dplyr::mutate(
      hits_calibrated = hits_calibrated * 5
    )

  original <- run_test_event(data)$summary
  transformed <- run_test_event(scaled)$summary

  relative_metrics <- c(
    "event_lift",
    "peak_lift",
    "post_lift",
    "retained_lift",
    "relative_excess",
    "event_share_change",
    "post_share_change"
  )

  expect_equal(
    original[relative_metrics],
    transformed[relative_metrics]
  )

  expect_equal(
    transformed$cumulative_excess,
    original$cumulative_excess * 5
  )
})


test_that("event names are normalized and preserved", {
  default <- run_test_event()

  named <- run_test_event(
    event_name = "Campaign Launch"
  )

  expect_equal(default$config$event_name, "Event")

  expect_equal(
    named$config$event_name,
    "Campaign Launch"
  )

  expect_true(
    all(named$data$event_name == "Campaign Launch")
  )
})


test_that("input ordering and grouping do not affect results", {
  data <- make_event_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(date)

  expect_equal(
    run_test_event(reversed),
    run_test_event(data)
  )
})


test_that("invalid event inputs are rejected", {
  data <- make_event_data()

  expect_error(
    run_test_event(list()),
    "data must be a data frame"
  )

  expect_error(
    run_test_event(data[0, ]),
    "data cannot be empty"
  )

  expect_error(
    run_test_event(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per keyword per timestamp"
  )

  expect_error(
    run_test_event(data, frequency = "weekly"),
    "does not match"
  )

  expect_error(
    run_test_event(data, exclude_last = NA),
    "exclude_last must be TRUE or FALSE"
  )

  expect_error(
    run_test_event(data, event_name = ""),
    "non-empty character string"
  )

  expect_error(
    event_analysis(
      data,
      event_start = "invalid"
    ),
    "Invalid event timestamp"
  )

  expect_error(
    event_analysis(
      data,
      event_start = "2024-01-15",
      event_end = "2024-01-10"
    ),
    "must not precede"
  )

  expect_error(
    event_analysis(
      data,
      event_start = "2024-01-11",
      pre_periods = 1.5
    ),
    "must be positive integers"
  )
})
