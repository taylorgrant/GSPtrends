make_summary_data <- function() {
  dates <- seq(
    as.Date("2024-01-01"),
    by = "week",
    length.out = 8
  )

  tibble::tibble(
    date = rep(dates, 2),
    keyword = rep(c("BMW", "Audi"), each = 8),
    hits_calibrated = c(
      seq(10, 80, by = 10),
      seq(5, 40, by = 5)
    )
  )
}

test_that("descriptive statistics are calculated correctly", {
  result <- query_summary(
    make_summary_data(),
    windows = 2,
    annual_period = 4,
    exclude_last = FALSE
  )

  bmw <- result |>
    dplyr::filter(keyword == "BMW")

  expect_equal(bmw$n_periods, 8)
  expect_equal(bmw$n_observed, 8)

  expect_equal(bmw$mean_interest, 45)
  expect_equal(bmw$median_interest, 45)
  expect_equal(bmw$min_interest, 10)
  expect_equal(bmw$max_interest, 80)
  expect_equal(bmw$latest_interest, 80)

  expect_equal(
    bmw$peak_date,
    as.Date("2024-02-19")
  )

  expect_equal(
    bmw$sd_interest,
    stats::sd(seq(10, 80, by = 10))
  )

  expect_equal(
    bmw$cv_interest,
    stats::sd(seq(10, 80, by = 10)) / 45
  )

  expect_equal(bmw$pct_missing, 0)
  expect_equal(bmw$pct_zero, 0)
})


test_that("results contain one row per keyword ordered by interest", {
  result <- query_summary(
    make_summary_data(),
    exclude_last = FALSE
  )

  expect_equal(nrow(result), 2)
  expect_identical(result$keyword, c("BMW", "Audi"))
})


test_that("peak date identifies the first occurrence of a tied maximum", {
  data <- make_summary_data() |>
    dplyr::filter(keyword == "BMW")

  data$hits_calibrated[7:8] <- 80

  result <- query_summary(
    data,
    exclude_last = FALSE
  )

  expect_equal(result$peak_date, data$date[7])
})

test_that("rolling interest comparisons are calculated correctly", {
  result <- query_summary(
    make_summary_data(),
    windows = 2,
    annual_period = 4,
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  # Recent window: 70, 80
  # Previous window: 50, 60
  # Annual comparison window: 30, 40

  expect_equal(result$recent_mean_2, 75)

  expect_equal(
    result$period_change_2,
    75 / 55 - 1
  )

  expect_equal(
    result$yoy_change_2,
    75 / 35 - 1
  )
})


test_that("multiple windows generate the expected metric columns", {
  result <- query_summary(
    make_summary_data(),
    windows = c(4, 2, 2),
    exclude_last = FALSE
  )

  metrics <- c(
    "recent_mean",
    "recent_share",
    "period_change",
    "yoy_change",
    "share_change",
    "share_yoy"
  )

  expected <- c(
    paste0(metrics, "_2"),
    paste0(metrics, "_4")
  )

  expect_true(all(expected %in% names(result)))
  expect_false(anyDuplicated(names(result)) > 0L)
})


test_that("insufficient history produces missing comparison metrics", {
  result <- query_summary(
    make_summary_data(),
    windows = c(5, 10),
    annual_period = 52,
    exclude_last = FALSE
  )

  expect_true(all(is.finite(result$recent_mean_5)))
  expect_true(all(is.na(result$period_change_5)))
  expect_true(all(is.na(result$yoy_change_5)))

  expect_true(all(is.na(result$recent_mean_10)))
  expect_true(all(is.na(result$period_change_10)))
})


test_that("rolling windows require complete finite observations", {
  data <- make_summary_data()
  data$hits_calibrated[7] <- NA_real_

  result <- query_summary(
    data,
    windows = 2,
    annual_period = 4,
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_true(is.na(result$recent_mean_2))
  expect_true(is.na(result$period_change_2))
  expect_true(is.na(result$yoy_change_2))

  expect_equal(result$n_observed, 7)
  expect_equal(result$pct_missing, 1 / 8)
})


test_that("non-positive comparison denominators invalidate growth", {
  data <- make_summary_data() |>
    dplyr::filter(keyword == "BMW")

  data$hits_calibrated[5:6] <- 0

  result <- query_summary(
    data,
    windows = 2,
    annual_period = 4,
    exclude_last = FALSE
  )

  expect_equal(result$recent_mean_2, 75)
  expect_true(is.na(result$period_change_2))
})

test_that("share is calculated across the complete keyword universe", {
  result <- query_summary(
    make_summary_data(),
    windows = 2,
    annual_period = 4,
    exclude_last = FALSE
  )

  expect_equal(result$mean_share, c(2 / 3, 1 / 3))
  expect_equal(result$latest_share, c(2 / 3, 1 / 3))
  expect_equal(result$recent_share_2, c(2 / 3, 1 / 3))

  expect_equal(result$share_change_2, c(0, 0))
  expect_equal(result$share_yoy_2, c(0, 0))
})


test_that("share changes are absolute differences in proportions", {
  data <- make_summary_data()

  data$hits_calibrated[
    data$keyword == "Audi"
  ] <- 20

  result <- query_summary(
    data,
    windows = 2,
    annual_period = 4,
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  recent <- mean(c(70 / 90, 80 / 100))
  previous <- mean(c(50 / 70, 60 / 80))
  year_ago <- mean(c(30 / 50, 40 / 60))

  expect_equal(result$recent_share_2, recent)

  expect_equal(
    result$share_change_2,
    recent - previous
  )

  expect_equal(
    result$share_yoy_2,
    recent - year_ago
  )
})


test_that("mean share is the mean of periodic shares", {
  data <- make_summary_data()

  data$hits_calibrated[
    data$keyword == "Audi"
  ] <- 20

  result <- query_summary(
    data,
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  bmw <- seq(10, 80, by = 10)

  expect_equal(
    result$mean_share,
    mean(bmw / (bmw + 20))
  )

  expect_false(
    isTRUE(all.equal(
      result$mean_share,
      sum(bmw) / sum(bmw + 20)
    ))
  )
})


test_that("missing competitors invalidate share for affected timestamps", {
  data <- make_summary_data()[-16, ]

  result <- query_summary(
    data,
    windows = 2,
    exclude_last = FALSE
  )

  expect_true(all(is.na(result$latest_share)))
  expect_true(all(is.na(result$recent_share_2)))

  expect_equal(
    result$mean_share,
    c(2 / 3, 1 / 3)
  )
})


test_that("zero total interest produces missing share", {
  data <- make_summary_data()
  data$hits_calibrated[] <- 0

  result <- query_summary(
    data,
    exclude_last = FALSE
  )

  expect_true(all(is.na(result$mean_share)))
  expect_true(all(is.na(result$latest_share)))
  expect_true(all(is.na(result$cv_interest)))
  expect_equal(result$pct_zero, c(1, 1))
})


test_that("negative values invalidate share but not descriptive statistics", {
  data <- make_summary_data() |>
    dplyr::mutate(
      alternative = hits_calibrated - 100
    )

  result <- query_summary(
    data,
    value = "alternative",
    exclude_last = FALSE
  )

  expect_true(all(is.finite(result$mean_interest)))
  expect_true(all(result$mean_interest < 0))
  expect_true(all(is.na(result$mean_share)))
})

test_that("the final timestamp is excluded by default", {
  result <- query_summary(
    make_summary_data(),
    windows = 2
  )

  expect_equal(result$n_periods, c(7, 7))
  expect_equal(result$latest_interest, c(70, 35))

  expect_equal(
    result$end_date,
    rep(as.Date("2024-02-12"), 2)
  )
})


test_that("absent timestamps are restored to the analytical grid", {
  data <- make_summary_data()

  data <- data |>
    dplyr::filter(
      date != as.Date("2024-01-15")
    )

  result <- query_summary(
    data,
    exclude_last = FALSE
  )

  expect_equal(result$n_periods, c(8, 8))
  expect_equal(result$n_observed, c(7, 7))
  expect_equal(result$pct_missing, c(1 / 8, 1 / 8))
})


test_that("endpoint exclusion preserves the original sampling grid", {
  data <- tibble::tibble(
    date = as.Date("2024-01-01") + c(0, 14, 21),
    keyword = "BMW",
    hits_calibrated = c(10, 30, 40)
  )

  result <- query_summary(
    data,
    windows = 1,
    exclude_last = TRUE
  )

  expect_equal(result$n_periods, 3)
  expect_equal(result$n_observed, 2)
  expect_equal(result$pct_missing, 1 / 3)
  expect_equal(result$latest_interest, 30)
})


test_that("two timestamps can be summarized after endpoint exclusion", {
  data <- make_summary_data() |>
    dplyr::filter(
      date <= as.Date("2024-01-08")
    )

  result <- query_summary(
    data,
    windows = 1,
    exclude_last = TRUE
  )

  expect_equal(result$n_periods, c(1, 1))
  expect_equal(result$latest_interest, c(10, 5))
  expect_true(all(is.na(result$sd_interest)))
})


test_that("keywords are preserved after endpoint exclusion", {
  data <- make_summary_data() |>
    dplyr::filter(
      keyword == "BMW" |
        date == max(date)
    )

  result <- query_summary(
    data,
    windows = 2,
    exclude_last = TRUE
  )

  expect_equal(nrow(result), 2)
  expect_true(all(is.na(result$mean_share)))

  audi <- result |>
    dplyr::filter(keyword == "Audi")

  expect_equal(audi$n_periods, 7)
  expect_equal(audi$n_observed, 0)
  expect_equal(audi$pct_missing, 1)
  expect_true(is.na(audi$mean_interest))
  expect_true(is.na(audi$peak_date))
})


test_that("unaligned timestamps are rejected", {
  data <- tibble::tibble(
    date = as.POSIXct("2024-01-01", tz = "UTC") +
      c(0, 3600, 7200, 10800, 12600),
    keyword = "BMW",
    hits_calibrated = seq_len(5)
  )

  expect_error(
    query_summary(data),
    "do not align"
  )
})

test_that("baseline indices use the specified reference period", {
  result <- query_summary(
    make_summary_data(),
    windows = 2,
    baseline = c("2024-01-01", "2024-01-22"),
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_equal(result$baseline_n, 4)
  expect_equal(result$baseline_mean, 25)
  expect_equal(result$latest_index, 320)
  expect_equal(result$recent_index_2, 300)
})


test_that("missing baseline observations produce undefined indices", {
  result <- query_summary(
    make_summary_data(),
    windows = 2,
    baseline = c("2020-01-01", "2020-12-31"),
    exclude_last = FALSE
  )

  expect_equal(result$baseline_n, c(0, 0))
  expect_true(all(is.na(result$baseline_mean)))
  expect_true(all(is.na(result$latest_index)))
  expect_true(all(is.na(result$recent_index_2)))
})


test_that("baseline statistics exclude non-finite observations", {
  data <- make_summary_data()
  data$hits_calibrated[1] <- NA_real_

  result <- query_summary(
    data,
    baseline = c("2024-01-01", "2024-01-22"),
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  expect_equal(result$baseline_n, 3)
  expect_equal(result$baseline_mean, 30)
})

test_that("measurement quality is attached when available", {
  data <- make_summary_data() |>
    dplyr::mutate(
      hits = hits_calibrated,
      hits_status = "observed",
      query = "q1"
    )

  result <- query_summary(
    data,
    exclude_last = FALSE
  )

  expected <- assess_quality(data)

  bmw <- result |>
    dplyr::filter(keyword == "BMW")

  expected_bmw <- expected |>
    dplyr::filter(keyword == "BMW")

  expect_equal(bmw$query, "q1")
  expect_equal(bmw$n_distinct_hits, 8)

  expect_equal(
    bmw$relative_quantization_rmse,
    expected_bmw$relative_quantization_rmse
  )

  expect_equal(bmw$quality, expected_bmw$quality)

  expect_equal(
    bmw$needs_refinement,
    expected_bmw$needs_refinement
  )
})


test_that("reported zeros and censored observations remain distinct", {
  data <- make_summary_data() |>
    dplyr::filter(keyword == "BMW")

  data$hits_calibrated[1:2] <- c(0, 0.5)

  data <- data |>
    dplyr::mutate(
      hits = hits_calibrated,
      hits_status = dplyr::case_when(
        hits == 0 ~ "reported_zero",
        hits < 1 ~ "censored",
        TRUE ~ "observed"
      ),
      query = "q1"
    )

  result <- query_summary(
    data,
    exclude_last = FALSE
  )

  expect_equal(result$pct_zero, 1 / 8)
  expect_equal(result$pct_reported_zero, 1 / 8)
  expect_equal(result$pct_censored, 1 / 8)
})


test_that("temporal gaps do not create artificial source measurements", {
  data <- make_summary_data() |>
    dplyr::mutate(
      hits = hits_calibrated,
      hits_status = "observed",
      query = "q1"
    )

  data <- data[-3, ]

  result <- query_summary(
    data,
    exclude_last = FALSE
  ) |>
    dplyr::filter(keyword == "BMW")

  expected <- assess_quality(data) |>
    dplyr::filter(keyword == "BMW")

  expect_equal(result$pct_missing, 1 / 8)
  expect_equal(result$n_distinct_hits, 7)

  expect_equal(
    result$relative_quantization_rmse,
    expected$relative_quantization_rmse
  )
})


test_that("multiple measurement sources per keyword are rejected", {
  data <- make_summary_data() |>
    dplyr::mutate(
      hits = hits_calibrated,
      hits_status = "observed",
      query = "q1"
    )

  data$query[1] <- "q2"

  expect_error(
    query_summary(
      data,
      exclude_last = FALSE
    ),
    "one query per keyword"
  )
})


test_that("missing source identifiers do not cause quality errors", {
  data <- make_summary_data() |>
    dplyr::mutate(
      hits = hits_calibrated,
      hits_status = "observed",
      query = NA_character_
    )

  expect_no_warning(
    result <- query_summary(
      data,
      exclude_last = FALSE
    )
  )

  expect_true(all(is.na(result$quality)))
  expect_true(all(is.na(result$needs_refinement)))
})

test_that("zero prevalence uses finite observations as its denominator", {
  data <- make_summary_data() |>
    dplyr::filter(keyword == "BMW")

  data$hits_calibrated[1:3] <- c(0, NA_real_, Inf)

  result <- query_summary(
    data,
    exclude_last = FALSE
  )

  expect_equal(result$n_observed, 6)
  expect_equal(result$pct_missing, 2 / 8)
  expect_equal(result$pct_zero, 1 / 6)
})


test_that("entirely missing series produce valid missing summaries", {
  data <- make_summary_data()

  data$hits_calibrated[
    data$keyword == "BMW"
  ] <- NA_real_

  expect_no_warning(
    result <- query_summary(
      data,
      exclude_last = FALSE
    )
  )

  bmw <- result |>
    dplyr::filter(keyword == "BMW")

  expect_equal(bmw$n_observed, 0)
  expect_equal(bmw$pct_missing, 1)
  expect_true(is.na(bmw$mean_interest))
  expect_true(is.na(bmw$peak_date))
  expect_true(is.na(bmw$pct_zero))
})


test_that("relative performance is invariant to common scaling", {
  data <- make_summary_data()

  scaled <- data |>
    dplyr::mutate(
      hits_calibrated = hits_calibrated * 5
    )

  original <- query_summary(
    data,
    windows = 2,
    annual_period = 4,
    exclude_last = FALSE
  )

  transformed <- query_summary(
    scaled,
    windows = 2,
    annual_period = 4,
    exclude_last = FALSE
  )

  invariant_cols <- c(
    "mean_share",
    "latest_share",
    "cv_interest",
    "recent_share_2",
    "period_change_2",
    "yoy_change_2",
    "share_change_2",
    "share_yoy_2"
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


test_that("summary shares agree with calculate_share", {
  data <- make_summary_data()

  expected <- data |>
    calculate_share() |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      mean_share = mean(share),
      .groups = "drop"
    ) |>
    dplyr::arrange(keyword)

  result <- query_summary(
    data,
    exclude_last = FALSE
  ) |>
    dplyr::select(keyword, mean_share) |>
    dplyr::arrange(keyword)

  expect_equal(result, expected)
})

test_that("default windows reflect the inferred temporal resolution", {
  cases <- list(
    list(by = "month", windows = c(1, 3, 6, 12)),
    list(by = "week", windows = c(4, 13, 26, 52)),
    list(by = "day", windows = c(7, 14, 28, 90)),
    list(by = "hour", windows = c(6, 12, 24, 48)),
    list(by = "min", windows = c(5, 15, 30, 60))
  )

  for (case in cases) {
    data <- tibble::tibble(
      date = seq(
        as.POSIXct("2024-01-01", tz = "UTC"),
        by = case$by,
        length.out = 120
      ),
      keyword = "BMW",
      hits_calibrated = seq_len(120)
    )

    result <- query_summary(
      data,
      exclude_last = FALSE
    )

    expected <- paste0(
      "recent_mean_",
      case$windows
    )

    expect_true(all(expected %in% names(result)))
    expect_equal(result$n_periods, 120)
  }
})

test_that("input grouping and ordering do not affect results", {
  data <- make_summary_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(date)

  expect_equal(
    query_summary(reversed),
    query_summary(data)
  )
})


test_that("data columns do not mask rolling window arguments", {
  data <- make_summary_data() |>
    dplyr::mutate(
      w = 100,
      annual_period = 100,
      n_keywords = 100
    )

  expect_equal(
    query_summary(
      data,
      windows = 2,
      annual_period = 4
    ),
    query_summary(
      make_summary_data(),
      windows = 2,
      annual_period = 4
    )
  )
})


test_that("duplicate observations are rejected", {
  data <- make_summary_data()

  expect_error(
    query_summary(dplyr::bind_rows(data, data[1, ])),
    "one observation per keyword per date"
  )
})


test_that("invalid windows are rejected", {
  data <- make_summary_data()

  for (windows in list(
    0,
    -1,
    1.5,
    Inf,
    NA_real_,
    numeric(),
    "4",
    .Machine$integer.max + 1
  )) {
    expect_error(
      query_summary(data, windows = windows),
      "windows must contain positive integers"
    )
  }
})


test_that("invalid annual periods are rejected", {
  data <- make_summary_data()

  for (annual_period in list(
    0,
    -1,
    1.5,
    Inf,
    NA_real_,
    c(1, 2),
    "52",
    .Machine$integer.max + 1
  )) {
    expect_error(
      query_summary(
        data,
        annual_period = annual_period
      ),
      "annual_period must be a positive integer"
    )
  }
})


test_that("invalid endpoint exclusion arguments are rejected", {
  data <- make_summary_data()

  for (x in list(NA, 1, "TRUE", c(TRUE, FALSE))) {
    expect_error(
      query_summary(data, exclude_last = x),
      "exclude_last must be TRUE or FALSE"
    )
  }
})


test_that("empty and invalid datasets are rejected", {
  data <- make_summary_data()

  expect_error(
    query_summary(data[0, ]),
    "No observations available"
  )

  expect_error(
    query_summary(data, value = "missing"),
    "Missing required columns"
  )

  expect_error(
    query_summary(data, value = "keyword"),
    "must be numeric"
  )

  expect_error(
    query_summary(data, value = c("x", "y")),
    "non-empty column name"
  )

  data$date[1] <- NA

  expect_error(
    query_summary(data),
    "valid and non-missing"
  )
})
