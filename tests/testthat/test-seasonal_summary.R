make_seasonal_summary_data <- function() {
  effects <- c(
    -10,
    -8,
    -4,
    0,
    4,
    8,
    10,
    8,
    4,
    0,
    -4,
    -8
  )

  tibble::tibble(
    keyword = "BMW",
    period = 1:12,
    n = rep(5L, 12),
    seasonal_effect = effects,
    mean_trend = 50,
    relative_effect = effects / 50,
    seasonal_index = 100 * (1 + effects / 50),
    frequency = "monthly",
    method = "median",
    period_label = month.abb,
    input_frequency = "monthly",
    interval_seconds = NA_real_,
    timezone = "UTC"
  )
}

test_that("seasonal summaries return the expected schema", {
  result <- seasonal_summary(
    make_seasonal_summary_data()
  )

  expect_named(
    result,
    c(
      "keyword",
      "frequency",
      "method",
      "peak_period",
      "peak_label",
      "peak_effect",
      "peak_index",
      "trough_period",
      "trough_label",
      "trough_effect",
      "trough_index",
      "amplitude",
      "seasonal_sd",
      "mean_abs_effect",
      "n_periods",
      "min_n",
      "median_n",
      "max_n"
    )
  )

  expect_equal(nrow(result), 1L)
})


test_that("known seasonal peaks and troughs are identified", {
  result <- seasonal_summary(
    make_seasonal_summary_data()
  )

  expect_equal(result$peak_period, 7)
  expect_equal(result$peak_label, "Jul")
  expect_equal(result$peak_effect, 0.2)
  expect_equal(result$peak_index, 120)

  expect_equal(result$trough_period, 1)
  expect_equal(result$trough_label, "Jan")
  expect_equal(result$trough_effect, -0.2)
  expect_equal(result$trough_index, 80)

  expect_equal(result$amplitude, 0.4)
})


test_that("dispersion measures match their analytical definitions", {
  data <- make_seasonal_summary_data()

  result <- seasonal_summary(data)

  expect_equal(
    result$amplitude,
    diff(range(data$relative_effect))
  )

  expect_equal(
    result$seasonal_sd,
    stats::sd(data$relative_effect)
  )

  expect_equal(
    result$mean_abs_effect,
    mean(abs(data$relative_effect))
  )
})


test_that("observation counts are summarized correctly", {
  data <- make_seasonal_summary_data()

  data$n <- 1:12

  result <- seasonal_summary(data)

  expect_equal(result$n_periods, 12L)
  expect_equal(result$min_n, 1)
  expect_equal(result$median_n, 6.5)
  expect_equal(result$max_n, 12)
})


test_that("dispersion measures weight calendar periods equally", {
  data <- make_seasonal_summary_data()

  modified <- data
  modified$n <- seq_len(nrow(data)) * 100

  original <- seasonal_summary(data)
  updated <- seasonal_summary(modified)

  metrics <- c(
    "amplitude",
    "seasonal_sd",
    "mean_abs_effect"
  )

  expect_equal(
    original[metrics],
    updated[metrics]
  )
})

test_that("tied extremes select the earliest calendar period", {
  data <- make_seasonal_summary_data()

  data$relative_effect[c(6, 7)] <- 0.2
  data$relative_effect[c(1, 2)] <- -0.2

  data$seasonal_index <-
    100 * (1 + data$relative_effect)

  result <- seasonal_summary(data)

  expect_equal(result$peak_period, 6)
  expect_equal(result$trough_period, 1)
})


test_that("flat seasonal profiles have zero dispersion", {
  data <- make_seasonal_summary_data()

  data$seasonal_effect[] <- 0
  data$relative_effect[] <- 0
  data$seasonal_index[] <- 100

  result <- seasonal_summary(data)

  expect_equal(result$amplitude, 0)
  expect_equal(result$seasonal_sd, 0)
  expect_equal(result$mean_abs_effect, 0)

  expect_equal(result$peak_period, 1)
  expect_equal(result$trough_period, 1)
})


test_that("constant nonzero profiles retain mean absolute effects", {
  data <- make_seasonal_summary_data()

  data$seasonal_effect[] <- 5
  data$relative_effect[] <- 0.1
  data$seasonal_index[] <- 110

  result <- seasonal_summary(data)

  expect_equal(result$amplitude, 0)
  expect_equal(result$seasonal_sd, 0)
  expect_equal(result$mean_abs_effect, 0.1)
})


test_that("single-period profiles have undefined standard deviation", {
  data <- make_seasonal_summary_data()[1, ]

  result <- seasonal_summary(data)

  expect_equal(result$n_periods, 1L)
  expect_equal(result$amplitude, 0)
  expect_true(is.na(result$seasonal_sd))

  expect_equal(result$peak_period, 1)
  expect_equal(result$trough_period, 1)
})

test_that("non-finite relative effects are excluded", {
  data <- make_seasonal_summary_data()

  data$relative_effect[c(1, 7)] <- NA_real_
  data$relative_effect[2] <- Inf

  result <- seasonal_summary(data)

  expect_equal(result$n_periods, 9L)
  expect_equal(result$peak_effect, 0.16)
  expect_equal(result$trough_effect, -0.16)
  expect_equal(result$amplitude, 0.32)
})


test_that("observation diagnostics exclude invalid periods", {
  data <- make_seasonal_summary_data()

  data$n[1] <- 0
  data$n[7] <- 100

  data$relative_effect[c(1, 7)] <- NA_real_

  result <- seasonal_summary(data)

  expect_equal(result$n_periods, 10L)
  expect_equal(result$min_n, 5)
  expect_equal(result$median_n, 5)
  expect_equal(result$max_n, 5)
})


test_that("profiles without valid effects retain their group", {
  data <- make_seasonal_summary_data()

  data$relative_effect[] <- NA_real_
  data$seasonal_index[] <- NA_real_

  result <- seasonal_summary(data)

  expect_equal(nrow(result), 1L)
  expect_equal(result$keyword, "BMW")
  expect_equal(result$n_periods, 0L)

  missing_metrics <- c(
    "peak_period",
    "peak_label",
    "peak_effect",
    "peak_index",
    "trough_period",
    "trough_label",
    "trough_effect",
    "trough_index",
    "amplitude",
    "seasonal_sd",
    "mean_abs_effect",
    "min_n",
    "median_n",
    "max_n"
  )

  expect_true(
    all(is.na(result[missing_metrics]))
  )
})


test_that("partial calendar profiles are not expanded", {
  data <- make_seasonal_summary_data()[1:6, ]

  result <- seasonal_summary(data)

  expect_equal(result$n_periods, 6L)
  expect_equal(result$peak_period, 6)
  expect_equal(result$trough_period, 1)
})


test_that("empty profiles return a typed empty summary", {
  data <- make_seasonal_summary_data()

  result <- seasonal_summary(data[0, ])

  populated <- seasonal_summary(data)

  expect_equal(nrow(result), 0L)
  expect_named(result, names(populated))

  expect_equal(
    vapply(result, typeof, character(1)),
    vapply(populated, typeof, character(1))
  )
})

test_that("keywords are summarized independently", {
  bmw <- make_seasonal_summary_data()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      seasonal_effect = seasonal_effect * 0.5,
      relative_effect = relative_effect * 0.5,
      seasonal_index = 100 * (1 + relative_effect)
    )

  result <- seasonal_summary(
    dplyr::bind_rows(bmw, audi)
  )

  expect_equal(nrow(result), 2L)
  expect_equal(result$keyword, c("BMW", "Audi"))
  expect_equal(result$amplitude, c(0.4, 0.2))
})


test_that("estimation methods are summarized separately", {
  median_profile <- make_seasonal_summary_data()

  stl_profile <- median_profile |>
    dplyr::mutate(method = "stl")

  result <- seasonal_summary(
    dplyr::bind_rows(
      median_profile,
      stl_profile
    )
  )

  expect_equal(nrow(result), 2L)

  expect_setequal(
    result$method,
    c("median", "stl")
  )

  expect_equal(result$amplitude, c(0.4, 0.4))
})


test_that("profile frequencies are summarized separately", {
  monthly <- make_seasonal_summary_data()

  weekly <- monthly |>
    dplyr::mutate(
      frequency = "weekly",
      input_frequency = "weekly",
      interval_seconds = 604800
    )

  result <- seasonal_summary(
    dplyr::bind_rows(monthly, weekly)
  )

  expect_equal(nrow(result), 2L)

  expect_setequal(
    result$frequency,
    c("monthly", "weekly")
  )
})


test_that("duplicate calendar periods are rejected", {
  data <- make_seasonal_summary_data()

  expect_error(
    seasonal_summary(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per"
  )
})


test_that("incompatible profile metadata is rejected", {
  for (column in c(
    "timezone",
    "input_frequency",
    "interval_seconds"
  )) {
    data <- make_seasonal_summary_data()

    data[[column]][1] <- switch(
      column,
      timezone = "America/Los_Angeles",
      input_frequency = "weekly",
      interval_seconds = 604800
    )

    expect_error(
      seasonal_summary(data),
      "must be summarized separately"
    )
  }
})


test_that("input ordering and grouping do not affect summaries", {
  data <- make_seasonal_summary_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(period)

  expect_equal(
    seasonal_summary(reversed),
    seasonal_summary(data)
  )
})


test_that("missing period labels default to numeric period labels", {
  data <- make_seasonal_summary_data() |>
    dplyr::select(-period_label)

  result <- seasonal_summary(data)

  expect_equal(result$peak_label, "7")
  expect_equal(result$trough_label, "1")
})

test_that("invalid observation counts are rejected", {
  for (x in c(-1, 1.5, NA_real_, Inf)) {
    data <- make_seasonal_summary_data()
    data$n[1] <- x

    expect_error(
      seasonal_summary(data),
      "n must contain finite"
    )
  }
})


test_that("invalid calendar periods are rejected", {
  for (x in c(-1, 1.5, NA_real_, Inf)) {
    data <- make_seasonal_summary_data()
    data$period[1] <- x

    expect_error(
      seasonal_summary(data),
      "period must contain finite"
    )
  }
})


test_that("required profile columns must be numeric", {
  for (column in c(
    "period",
    "n",
    "seasonal_effect",
    "relative_effect",
    "seasonal_index"
  )) {
    data <- make_seasonal_summary_data()

    data[[column]] <- as.character(data[[column]])

    expect_error(
      seasonal_summary(data),
      "Seasonal profile columns must be numeric"
    )
  }
})


test_that("missing grouping identifiers are rejected", {
  for (column in c(
    "keyword",
    "frequency",
    "method"
  )) {
    data <- make_seasonal_summary_data()

    data[[column]][1] <- NA_character_

    expect_error(
      seasonal_summary(data),
      "cannot be missing"
    )
  }
})


test_that("invalid datasets are rejected", {
  data <- make_seasonal_summary_data()

  expect_error(
    seasonal_summary(list()),
    "data must be a data frame"
  )

  expect_error(
    seasonal_summary(
      dplyr::select(data, -relative_effect)
    ),
    "Missing required columns"
  )
})

test_that("seasonal profile output can be summarized directly", {
  dates <- seq(
    as.Date("2022-01-01"),
    by = "month",
    length.out = 36
  )

  effects <- rep(
    c(
      -10,
      -8,
      -4,
      0,
      4,
      8,
      10,
      8,
      4,
      0,
      -4,
      -8
    ),
    times = 3
  )

  data <- tibble::tibble(
    date = dates,
    keyword = "BMW",
    observed = 50 + effects,
    trend = 50,
    seasonal = effects
  )

  result <- data |>
    seasonal_profile() |>
    seasonal_summary()

  expect_equal(result$peak_label, "Jul")
  expect_equal(result$trough_label, "Jan")
  expect_equal(result$amplitude, 0.4)
  expect_equal(result$n_periods, 12L)
  expect_equal(result$min_n, 3)
  expect_equal(result$max_n, 3)
})


test_that("relative seasonal summaries are invariant to positive scaling", {
  t <- seq_len(156)

  data <- tibble::tibble(
    date = seq(
      as.Date("2022-01-02"),
      by = "week",
      length.out = length(t)
    ),
    keyword = "BMW",
    trend = 50 + 0.1 * t,
    seasonal = 5 * sin(2 * pi * t / 52)
  ) |>
    dplyr::mutate(
      observed = trend + seasonal
    )

  scaled <- data |>
    dplyr::mutate(
      dplyr::across(
        c(observed, trend, seasonal),
        ~ .x * 5
      )
    )

  original <- data |>
    seasonal_profile() |>
    seasonal_summary()

  transformed <- scaled |>
    seasonal_profile() |>
    seasonal_summary()

  expect_equal(
    original,
    transformed,
    tolerance = 1e-10
  )
})
