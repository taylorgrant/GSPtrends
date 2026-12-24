make_period_data <- function() {
  dates <- seq(
    as.Date("2023-01-01"),
    by = "month",
    length.out = 24
  )

  tibble::tibble(
    date = rep(dates, 2),
    keyword = rep(c("BMW", "Audi"), each = 24),
    hits_calibrated = c(
      seq_len(24) * 10,
      seq_len(24) * 5
    )
  )
}

test_that("monthly observations aggregate correctly into quarters", {
  result <- period_summary(
    make_period_data(),
    period = "quarterly",
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_equal(nrow(result), 8)

  expect_equal(
    result$mean_interest,
    seq(20, 230, by = 30)
  )

  expect_equal(
    result$median_interest,
    result$mean_interest
  )

  expect_true(all(result$n_periods == 3))
  expect_true(all(result$n_observed == 3))
  expect_true(all(result$complete_period))
  expect_true(all(result$coverage == 1))
  expect_true(all(result$share_coverage == 1))
})


test_that("annual aggregation uses all twelve monthly observations", {
  result <- period_summary(
    make_period_data(),
    period = "annual",
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_equal(result$period_label, c("2023", "2024"))
  expect_equal(result$n_periods, c(12, 12))
  expect_equal(result$mean_interest, c(65, 185))

  expect_equal(
    result$period_change,
    c(NA_real_, 185 / 65 - 1)
  )

  expect_equal(
    result$period_change,
    result$yoy_change
  )
})


test_that("monthly aggregation preserves monthly observations", {
  result <- period_summary(
    make_period_data(),
    period = "monthly",
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_equal(nrow(result), 24)
  expect_true(all(result$n_periods == 1))

  expect_equal(
    result$mean_interest,
    seq_len(24) * 10
  )
})


test_that("calendar boundaries are left-inclusive and right-exclusive", {
  result <- period_summary(
    make_period_data(),
    period = "quarterly",
    exclude_last = FALSE
  ) |>
    dplyr::filter(
      keyword == "BMW",
      period_label == "2023 Q1"
    )

  expect_equal(
    result$period_start,
    as.POSIXct("2023-01-01", tz = "UTC")
  )

  expect_equal(
    result$period_end,
    as.POSIXct("2023-04-01", tz = "UTC")
  )

  expect_equal(result$n_periods, 3)
})

test_that("quarterly growth uses adjacent calendar quarters", {
  result <- period_summary(
    make_period_data(),
    period = "quarterly",
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_true(is.na(result$period_change[1]))

  expect_equal(
    result$period_change[2],
    50 / 20 - 1
  )

  expect_equal(
    result$period_change[3],
    80 / 50 - 1
  )
})


test_that("quarterly annual comparisons use four-quarter offsets", {
  result <- period_summary(
    make_period_data(),
    period = "quarterly",
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_true(all(is.na(result$yoy_change[1:4])))

  expect_equal(
    result$yoy_change[5],
    140 / 20 - 1
  )

  expect_equal(
    result$yoy_change[8],
    230 / 110 - 1
  )
})


test_that("monthly annual comparisons use twelve-month offsets", {
  result <- period_summary(
    make_period_data(),
    period = "monthly",
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_true(all(is.na(result$yoy_change[1:12])))

  expect_equal(
    result$yoy_change[13],
    130 / 10 - 1
  )
})

test_that("endpoint exclusion makes the final calendar period incomplete", {
  result <- period_summary(
    make_period_data(),
    period = "quarterly",
    complete_only = FALSE
  ) |>
    dplyr::filter(
      keyword == "BMW",
      period_label == "2024 Q4"
    )

  expect_equal(result$n_periods, 3)
  expect_equal(result$n_observed, 2)
  expect_equal(result$coverage, 2 / 3)
  expect_equal(result$mean_interest, 225)

  expect_false(result$complete_period)

  expect_true(is.na(result$period_change))
  expect_true(is.na(result$yoy_change))
})


test_that("incomplete periods are excluded by default", {
  result <- period_summary(
    make_period_data(),
    period = "quarterly"
  )

  expect_equal(nrow(result), 14)
  expect_true(all(result$complete_period))

  expect_false(
    "2024 Q4" %in% result$period_label
  )
})


test_that("missing timestamps contribute to expected observation counts", {
  data <- make_period_data() |>
    dplyr::filter(
      date != as.Date("2023-02-01")
    )

  result <- period_summary(
    data,
    period = "quarterly",
    exclude_last = FALSE,
    complete_only = FALSE
  ) |>
    dplyr::filter(
      keyword == "BMW",
      period_label == "2023 Q1"
    )

  expect_equal(result$n_periods, 3)
  expect_equal(result$n_observed, 2)
  expect_equal(result$coverage, 2 / 3)
  expect_false(result$complete_period)
})


test_that("comparisons do not skip incomplete calendar periods", {
  data <- make_period_data() |>
    dplyr::filter(
      date != as.Date("2023-05-01")
    )

  result <- period_summary(
    data,
    period = "quarterly",
    exclude_last = FALSE
  ) |>
    dplyr::filter(
      keyword == "BMW",
      period_label == "2023 Q3"
    )

  expect_true(result$complete_period)
  expect_true(is.na(result$period_change))
})


test_that("annual comparisons require complete reference periods", {
  data <- make_period_data() |>
    dplyr::filter(
      date != as.Date("2023-02-01")
    )

  result <- period_summary(
    data,
    period = "quarterly",
    exclude_last = FALSE
  ) |>
    dplyr::filter(
      keyword == "BMW",
      period_label == "2024 Q1"
    )

  expect_true(result$complete_period)
  expect_true(is.na(result$yoy_change))
})


test_that("keywords are preserved after endpoint exclusion", {
  data <- make_period_data() |>
    dplyr::filter(
      keyword == "BMW" |
        date == max(date)
    )

  result <- period_summary(
    data,
    period = "quarterly",
    complete_only = FALSE
  )

  audi <- result |>
    dplyr::filter(keyword == "Audi")

  expect_equal(nrow(audi), 8)
  expect_true(all(audi$n_observed == 0))
  expect_true(all(is.na(audi$mean_interest)))
  expect_true(all(is.na(result$mean_share)))
})

test_that("period share is calculated across all keywords", {
  result <- period_summary(
    make_period_data(),
    period = "quarterly",
    exclude_last = FALSE
  )

  expect_equal(
    result$mean_share[result$keyword == "BMW"],
    rep(2 / 3, 8)
  )

  expect_equal(
    result$mean_share[result$keyword == "Audi"],
    rep(1 / 3, 8)
  )
})


test_that("period share is the arithmetic mean of observation shares", {
  data <- make_period_data()

  data$hits_calibrated[
    data$keyword == "Audi"
  ] <- 20

  result <- period_summary(
    data,
    period = "quarterly",
    exclude_last = FALSE
  ) |>
    dplyr::filter(
      keyword == "BMW",
      period_label == "2023 Q1"
    )

  expected <- mean(
    c(10 / 30, 20 / 40, 30 / 50)
  )

  expect_equal(result$mean_share, expected)

  expect_false(
    isTRUE(all.equal(
      result$mean_share,
      60 / 120
    ))
  )
})


test_that("missing competitors reduce share coverage for every keyword", {
  data <- make_period_data() |>
    dplyr::filter(
      !(keyword == "Audi" &
        date == as.Date("2023-02-01"))
    )

  result <- period_summary(
    data,
    period = "quarterly",
    exclude_last = FALSE,
    complete_only = FALSE
  ) |>
    dplyr::filter(period_label == "2023 Q1")

  bmw <- result |>
    dplyr::filter(keyword == "BMW")

  expect_equal(bmw$coverage, 1)
  expect_equal(bmw$share_coverage, 2 / 3)

  expect_false(any(result$complete_period))
  expect_equal(result$n_share_observed, c(2, 2))
})


test_that("zero total interest invalidates competitive share", {
  data <- make_period_data()
  data$hits_calibrated[] <- 0

  result <- period_summary(
    data,
    period = "quarterly",
    exclude_last = FALSE,
    complete_only = FALSE
  )

  expect_true(all(result$coverage == 1))
  expect_true(all(result$share_coverage == 0))
  expect_true(all(is.na(result$mean_share)))
  expect_false(any(result$complete_period))
})


test_that("share changes are expressed as absolute proportions", {
  data <- make_period_data()

  data$hits_calibrated[
    data$keyword == "Audi"
  ] <- 20

  result <- period_summary(
    data,
    period = "quarterly",
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_equal(
    result$share_change[2],
    result$mean_share[2] - result$mean_share[1]
  )

  expect_equal(
    result$share_yoy[5],
    result$mean_share[5] - result$mean_share[1]
  )
})

test_that("baseline indices use observation-level reference means", {
  result <- period_summary(
    make_period_data(),
    period = "quarterly",
    baseline = c("2023-01-01", "2023-12-31"),
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_true(all(result$baseline_n == 12))
  expect_true(all(result$baseline_mean == 65))

  expect_equal(
    result$interest_index,
    100 * result$mean_interest / 65
  )

  expect_equal(
    result$share_baseline_change,
    rep(0, 8)
  )
})


test_that("unavailable baselines produce missing indices", {
  result <- period_summary(
    make_period_data(),
    period = "quarterly",
    baseline = c("2020-01-01", "2020-12-31"),
    exclude_last = FALSE
  )

  expect_true(all(result$baseline_n == 0))
  expect_true(all(is.na(result$baseline_mean)))
  expect_true(all(is.na(result$interest_index)))
  expect_true(all(is.na(result$share_baseline_change)))
})


test_that("baseline metrics remain available for incomplete periods", {
  result <- period_summary(
    make_period_data(),
    period = "quarterly",
    baseline = c("2023-01-01", "2023-12-31"),
    complete_only = FALSE
  ) |>
    dplyr::filter(
      keyword == "BMW",
      period_label == "2024 Q4"
    )

  expect_false(result$complete_period)
  expect_equal(result$interest_index, 100 * 225 / 65)
  expect_true(is.na(result$period_change))
})

test_that("daily observations account for leap-year February", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2024-01-01"),
      as.Date("2024-03-31"),
      by = "day"
    ),
    keyword = "BMW",
    hits_calibrated = 50
  )

  result <- period_summary(
    data,
    period = "monthly",
    exclude_last = FALSE
  )

  expect_equal(result$n_periods, c(31, 29, 31))
  expect_true(all(result$complete_period))
})


test_that("daily observations account for partial calendar boundaries", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2024-01-15"),
      as.Date("2024-02-20"),
      by = "day"
    ),
    keyword = "BMW",
    hits_calibrated = 50
  )

  result <- period_summary(
    data,
    period = "monthly",
    exclude_last = FALSE,
    complete_only = FALSE
  )

  expect_equal(result$n_periods, c(31, 29))
  expect_equal(result$n_observed, c(17, 20))

  expect_equal(
    result$coverage,
    c(17 / 31, 20 / 29)
  )
})


test_that("hourly observations aggregate into complete UTC days", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = "hour",
      length.out = 48
    ),
    keyword = "BMW",
    hits_calibrated = seq_len(48)
  )

  result <- period_summary(
    data,
    period = "daily",
    exclude_last = FALSE
  )

  expect_equal(result$n_periods, c(24, 24))
  expect_equal(result$mean_interest, c(12.5, 36.5))
  expect_true(all(result$complete_period))
})


test_that("minute observations aggregate into complete hours", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = "min",
      length.out = 120
    ),
    keyword = "BMW",
    hits_calibrated = seq_len(120)
  )

  result <- period_summary(
    data,
    period = "hourly",
    exclude_last = FALSE
  )

  expect_equal(result$n_periods, c(60, 60))
  expect_equal(result$mean_interest, c(30.5, 90.5))
  expect_true(all(result$complete_period))
})


test_that("subminute observations aggregate into complete hours", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = 30,
      length.out = 240
    ),
    keyword = "BMW",
    hits_calibrated = seq_len(240)
  )

  result <- period_summary(
    data,
    period = "hourly",
    exclude_last = FALSE
  )

  expect_equal(result$n_periods, c(120, 120))
  expect_equal(result$mean_interest, c(60.5, 180.5))
})


test_that("weekly aggregation respects the specified week start", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2024-01-01"),
      by = "day",
      length.out = 14
    ),
    keyword = "BMW",
    hits_calibrated = seq_len(14)
  )

  result <- period_summary(
    data,
    period = "weekly",
    week_start = 1,
    exclude_last = FALSE
  )

  expect_equal(
    result$period_label,
    c("2024-01-01", "2024-01-08")
  )

  expect_equal(result$n_periods, c(7, 7))
  expect_equal(result$mean_interest, c(4, 11))
})


test_that("sampling-grid offsets are preserved", {
  data <- tibble::tibble(
    date = seq(
      as.POSIXct("2024-01-01 00:15:00", tz = "UTC"),
      by = "hour",
      length.out = 48
    ),
    keyword = "BMW",
    hits_calibrated = seq_len(48)
  )

  result <- period_summary(
    data,
    period = "daily",
    exclude_last = FALSE
  )

  expect_equal(result$n_periods, c(24, 24))
  expect_true(all(result$complete_period))
  expect_equal(result$mean_interest, c(12.5, 36.5))
})


test_that("weekly sampling is preserved across monthly boundaries", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2024-01-07"),
      as.Date("2024-03-31"),
      by = "week"
    ),
    keyword = "BMW",
    hits_calibrated = 50
  )

  result <- period_summary(
    data,
    period = "monthly",
    exclude_last = FALSE
  )

  expect_equal(result$n_periods, c(4, 4, 5))
  expect_true(all(result$complete_period))
})

test_that("relative metrics are invariant to common positive scaling", {
  data <- make_period_data()

  scaled <- data |>
    dplyr::mutate(
      hits_calibrated = hits_calibrated * 5
    )

  original <- period_summary(
    data,
    exclude_last = FALSE
  )

  transformed <- period_summary(
    scaled,
    exclude_last = FALSE
  )

  invariant_cols <- c(
    "mean_share",
    "period_change",
    "yoy_change",
    "share_change",
    "share_yoy",
    "coverage",
    "share_coverage"
  )

  expect_equal(
    original[invariant_cols],
    transformed[invariant_cols]
  )

  expect_equal(
    transformed$mean_interest,
    original$mean_interest * 5
  )
})


test_that("alternative numeric value columns are supported", {
  data <- make_period_data() |>
    dplyr::mutate(alternative = hits_calibrated * 2)

  result <- period_summary(
    data,
    value = "alternative",
    exclude_last = FALSE
  )

  expected <- period_summary(
    data,
    exclude_last = FALSE
  )

  expect_equal(
    result$mean_interest,
    expected$mean_interest * 2
  )

  expect_equal(
    result$mean_share,
    expected$mean_share
  )
})


test_that("internal column names do not overwrite the supplied value", {
  data <- make_period_data() |>
    dplyr::mutate(
      summary_share = hits_calibrated,
      period_start = hits_calibrated,
      total_interest = hits_calibrated
    )

  expected <- period_summary(
    data,
    exclude_last = FALSE
  )

  for (value in c(
    "summary_share",
    "period_start",
    "total_interest"
  )) {
    expect_equal(
      period_summary(
        data,
        value = value,
        exclude_last = FALSE
      ),
      expected
    )
  }
})


test_that("input ordering and grouping do not affect results", {
  data <- make_period_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(date)

  expect_equal(
    period_summary(reversed),
    period_summary(data)
  )
})


test_that("no complete periods produces a typed empty result", {
  data <- make_period_data() |>
    dplyr::filter(
      date %in%
        as.Date(c(
          "2023-02-01",
          "2023-03-01"
        ))
    )

  result <- period_summary(
    data,
    period = "quarterly",
    exclude_last = FALSE
  )

  expect_equal(nrow(result), 0)
  expect_type(result$mean_interest, "double")
  expect_type(result$complete_period, "logical")
  expect_s3_class(result$period_start, "POSIXct")
})

test_that("aggregation to finer temporal resolution is rejected", {
  expect_error(
    period_summary(
      make_period_data(),
      period = "daily"
    ),
    "finer resolution"
  )
})


test_that("explicit frequency must match inferred frequency", {
  expect_error(
    period_summary(
      make_period_data(),
      frequency = "weekly"
    ),
    "does not match inferred frequency"
  )
})


test_that("duplicate keyword-date observations are rejected", {
  data <- make_period_data()

  expect_error(
    period_summary(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per keyword per timestamp"
  )
})


test_that("negative and infinite interest values are rejected", {
  data <- make_period_data()
  data$hits_calibrated[1] <- -1

  expect_error(
    period_summary(data),
    "cannot be negative"
  )

  data$hits_calibrated[1] <- Inf

  expect_error(
    period_summary(data),
    "cannot be infinite"
  )
})


test_that("invalid week start arguments are rejected", {
  for (x in list(0, 8, NA, 1.5, "7", c(1, 7))) {
    expect_error(
      period_summary(
        make_period_data(),
        week_start = x
      ),
      "week_start must be"
    )
  }
})


test_that("invalid logical arguments are rejected", {
  for (x in list(NA, 1, "TRUE", c(TRUE, FALSE))) {
    expect_error(
      period_summary(
        make_period_data(),
        exclude_last = x
      ),
      "exclude_last must be TRUE or FALSE"
    )

    expect_error(
      period_summary(
        make_period_data(),
        complete_only = x
      ),
      "complete_only must be TRUE or FALSE"
    )
  }
})


test_that("invalid datasets are rejected", {
  data <- make_period_data()

  expect_error(
    period_summary(data[0, ]),
    "No observations available"
  )

  expect_error(
    period_summary(data, value = "missing"),
    "Missing required columns"
  )

  expect_error(
    period_summary(data, value = "keyword"),
    "must be numeric"
  )

  expect_error(
    period_summary(data, value = c("x", "y")),
    "non-empty column name"
  )

  data$date[1] <- NA

  expect_error(
    period_summary(data),
    "valid and non-missing"
  )
})
