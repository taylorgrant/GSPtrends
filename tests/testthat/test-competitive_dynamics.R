make_competitive_data <- function() {
  t <- seq_len(156)

  dates <- seq(
    as.Date("2022-01-02"),
    by = "week",
    length.out = length(t)
  )

  common <- sin(2 * pi * t / 52)

  dplyr::bind_rows(
    tibble::tibble(
      date = dates,
      keyword = "BMW",
      hits_calibrated = 60 +
        8 * common +
        2 * cos(2 * pi * t / 13)
    ),
    tibble::tibble(
      date = dates,
      keyword = "Audi",
      hits_calibrated = 35 +
        5 * common +
        sin(2 * pi * t / 8)
    ),
    tibble::tibble(
      date = dates,
      keyword = "Lexus",
      hits_calibrated = 40 +
        4 * common +
        3 * cos(2 * pi * t / 26)
    )
  )
}


run_test_competitive <- function(
  data = make_competitive_data(),
  ...
) {
  competitive_dynamics(
    data,
    windows = c(4, 13),
    annual_period = 52,
    exclude_last = FALSE,
    ...
  )
}

test_that("competitive dynamics returns the expected structure", {
  result <- run_test_competitive()

  expect_named(
    result,
    c("summary", "data", "correlations", "config")
  )

  expect_equal(nrow(result$summary), 3L)
  expect_equal(nrow(result$data), 156L * 3L)

  expect_equal(
    dim(result$correlations),
    c(3L, 3L)
  )

  expect_equal(result$config$n_complete, 156L)
  expect_equal(result$config$coverage, 1)
})


test_that("standardization uses common complete observations", {
  result <- run_test_competitive()

  scaling <- result$data |>
    dplyr::filter(complete_date) |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      center = mean(standardized),
      dispersion = stats::sd(standardized),
      .groups = "drop"
    )

  expect_lt(max(abs(scaling$center)), 1e-10)

  expect_equal(
    scaling$dispersion,
    rep(1, 3)
  )
})


test_that("competitive benchmarks exclude the focal keyword", {
  result <- run_test_competitive()

  panel <- result$data

  bmw <- panel |>
    dplyr::filter(keyword == "BMW")

  benchmark <- panel |>
    dplyr::filter(keyword != "BMW") |>
    dplyr::group_by(date) |>
    dplyr::summarise(
      expected = mean(standardized),
      .groups = "drop"
    ) |>
    dplyr::arrange(date)

  expect_equal(
    bmw$competitive_benchmark,
    benchmark$expected
  )
})

test_that("competitive model metrics match direct OLS estimation", {
  result <- run_test_competitive()

  bmw <- result$data |>
    dplyr::filter(keyword == "BMW")

  model <- stats::lm(
    standardized ~ competitive_benchmark,
    data = bmw
  )

  expect_equal(
    unique(bmw$competitive_alpha),
    unname(stats::coef(model)[1])
  )

  expect_equal(
    unique(bmw$competitive_beta),
    unname(stats::coef(model)[2])
  )

  expect_equal(
    bmw$fitted_standardized,
    unname(stats::fitted(model))
  )

  expect_equal(
    bmw$residual,
    unname(stats::residuals(model))
  )

  expect_equal(
    unique(bmw$r_squared),
    summary(model)$r.squared
  )

  expect_equal(
    unique(bmw$residual_sd),
    stats::sd(stats::residuals(model))
  )
})


test_that("competitive residuals satisfy OLS invariants", {
  result <- run_test_competitive()

  diagnostics <- result$data |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      residual_mean = mean(residual),
      residual_benchmark_cov = stats::cov(
        residual,
        competitive_benchmark
      ),
      .groups = "drop"
    )

  expect_lt(
    max(abs(diagnostics$residual_mean)),
    1e-10
  )

  expect_lt(
    max(abs(diagnostics$residual_benchmark_cov)),
    1e-10
  )

  expect_lt(
    max(abs(result$summary$competitive_alpha)),
    1e-10
  )
})


test_that("original-scale residuals reconstruct observed interest", {
  panel <- run_test_competitive()$data

  expect_lt(
    max(
      abs(
        panel$observed -
          panel$fitted_interest -
          panel$residual_interest
      )
    ),
    1e-10
  )

  expect_lt(
    max(
      abs(
        panel$residual_interest -
          panel$residual * panel$sd_interest
      )
    ),
    1e-10
  )
})


test_that("R-squared equals squared competitive correlation", {
  summary <- run_test_competitive()$summary

  expect_equal(
    summary$r_squared,
    summary$competitive_correlation^2
  )

  expect_true(
    all(
      summary$r_squared >= 0 &
        summary$r_squared <= 1 + 1e-10
    )
  )
})

test_that("competitive model metrics match direct OLS estimation", {
  result <- run_test_competitive()

  bmw <- result$data |>
    dplyr::filter(keyword == "BMW")

  model <- stats::lm(
    standardized ~ competitive_benchmark,
    data = bmw
  )

  expect_equal(
    unique(bmw$competitive_alpha),
    unname(stats::coef(model)[1])
  )

  expect_equal(
    unique(bmw$competitive_beta),
    unname(stats::coef(model)[2])
  )

  expect_equal(
    bmw$fitted_standardized,
    unname(stats::fitted(model))
  )

  expect_equal(
    bmw$residual,
    unname(stats::residuals(model))
  )

  expect_equal(
    unique(bmw$r_squared),
    summary(model)$r.squared
  )

  expect_equal(
    unique(bmw$residual_sd),
    stats::sd(stats::residuals(model))
  )
})


test_that("competitive residuals satisfy OLS invariants", {
  result <- run_test_competitive()

  diagnostics <- result$data |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      residual_mean = mean(residual),
      residual_benchmark_cov = stats::cov(
        residual,
        competitive_benchmark
      ),
      .groups = "drop"
    )

  expect_lt(
    max(abs(diagnostics$residual_mean)),
    1e-10
  )

  expect_lt(
    max(abs(diagnostics$residual_benchmark_cov)),
    1e-10
  )

  expect_lt(
    max(abs(result$summary$competitive_alpha)),
    1e-10
  )
})


test_that("original-scale residuals reconstruct observed interest", {
  panel <- run_test_competitive()$data

  expect_lt(
    max(
      abs(
        panel$observed -
          panel$fitted_interest -
          panel$residual_interest
      )
    ),
    1e-10
  )

  expect_lt(
    max(
      abs(
        panel$residual_interest -
          panel$residual * panel$sd_interest
      )
    ),
    1e-10
  )
})


test_that("R-squared equals squared competitive correlation", {
  summary <- run_test_competitive()$summary

  expect_equal(
    summary$r_squared,
    summary$competitive_correlation^2
  )

  expect_true(
    all(
      summary$r_squared >= 0 &
        summary$r_squared <= 1 + 1e-10
    )
  )
})

test_that("residual momentum uses adjacent observation windows", {
  result <- run_test_competitive()

  bmw <- result$data |>
    dplyr::filter(keyword == "BMW")

  summary <- result$summary |>
    dplyr::filter(keyword == "BMW")

  x <- bmw$residual
  n <- length(x)
  w <- 13L

  recent <- mean(
    x[(n - w + 1):n]
  )

  previous <- mean(
    x[(n - 2 * w + 1):(n - w)]
  )

  year_ago <- mean(
    x[(n - 52 - w + 1):(n - 52)]
  )

  expect_equal(
    summary$recent_residual_13,
    recent
  )

  expect_equal(
    summary$residual_momentum_13,
    recent - previous
  )

  expect_equal(
    summary$residual_yoy_13,
    recent - year_ago
  )
})


test_that("insufficient history invalidates window comparisons", {
  result <- competitive_dynamics(
    make_competitive_data(),
    windows = c(4, 200),
    annual_period = 500,
    exclude_last = FALSE
  )

  expect_true(
    all(is.na(result$summary$recent_residual_200))
  )

  expect_true(
    all(is.na(result$summary$residual_momentum_200))
  )

  expect_true(
    all(is.na(result$summary$residual_yoy_4))
  )

  expect_true(
    all(is.finite(result$summary$recent_residual_4))
  )
})

test_that("correlation matrix matches observed interest correlations", {
  data <- make_competitive_data()

  result <- run_test_competitive(data)

  wide <- data |>
    tidyr::pivot_wider(
      names_from = keyword,
      values_from = hits_calibrated
    ) |>
    dplyr::select(
      dplyr::all_of(result$config$keywords)
    )

  expected <- stats::cor(
    as.matrix(wide)
  )

  expect_equal(
    result$correlations,
    expected
  )

  expect_equal(
    result$correlations,
    t(result$correlations)
  )

  expect_equal(
    unname(diag(result$correlations)),
    rep(1, 3)
  )
})


test_that("keyword names cannot collide with the date column", {
  data <- make_competitive_data() |>
    dplyr::mutate(
      keyword = dplyr::if_else(
        keyword == "BMW",
        "date",
        keyword
      )
    )

  result <- run_test_competitive(data)

  expect_true(
    "date" %in% colnames(result$correlations)
  )

  expect_equal(
    dim(result$correlations),
    c(3L, 3L)
  )
})

test_that("missing observations invalidate common timestamps", {
  data <- make_competitive_data()

  missing_date <- as.Date("2022-03-13")

  data <- data |>
    dplyr::filter(
      !(keyword == "BMW" & date == missing_date)
    )

  result <- run_test_competitive(data)

  missing_rows <- result$data |>
    dplyr::filter(date == missing_date)

  expect_equal(nrow(result$data), 156L * 3L)

  expect_equal(result$config$n_complete, 155L)

  expect_false(any(missing_rows$complete_date))

  expect_true(
    all(is.na(missing_rows$competitive_benchmark))
  )

  expect_true(
    all(is.na(missing_rows$residual))
  )

  expect_true(
    all(result$summary$n_model == 155L)
  )
})


test_that("missing final observations invalidate latest residuals", {
  data <- make_competitive_data()

  data <- data |>
    dplyr::filter(
      !(keyword == "BMW" & date == max(date))
    )

  result <- run_test_competitive(data)

  expect_true(
    all(is.na(result$summary$latest_residual))
  )

  expect_true(
    all(is.na(result$summary$recent_residual_4))
  )
})


test_that("excluding the final timestamp reduces the observation grid", {
  data <- make_competitive_data()

  result <- competitive_dynamics(
    data,
    windows = 4,
    annual_period = 52,
    exclude_last = TRUE
  )

  expect_equal(result$config$n_periods, 155L)
  expect_equal(result$config$n_complete, 155L)

  expect_equal(
    result$config$end_date,
    max(data$date) - 7
  )
})

test_that("constant keyword series are rejected", {
  data <- make_competitive_data() |>
    dplyr::mutate(
      hits_calibrated = dplyr::if_else(
        keyword == "BMW",
        50,
        hits_calibrated
      )
    )

  expect_error(
    run_test_competitive(data),
    "Cannot standardize constant or invalid series"
  )
})


test_that("constant competitive benchmarks return undefined models", {
  t <- seq_len(20)

  dates <- seq(
    as.Date("2024-01-07"),
    by = "week",
    length.out = length(t)
  )

  data <- dplyr::bind_rows(
    tibble::tibble(
      date = dates,
      keyword = "BMW",
      hits_calibrated = 50 + sin(t)
    ),
    tibble::tibble(
      date = dates,
      keyword = "Audi",
      hits_calibrated = 30 + t
    ),
    tibble::tibble(
      date = dates,
      keyword = "Lexus",
      hits_calibrated = 60 - t
    )
  )

  result <- run_test_competitive(data)

  bmw <- result$summary |>
    dplyr::filter(keyword == "BMW")

  expect_true(is.na(bmw$competitive_beta))
  expect_true(is.na(bmw$r_squared))
  expect_equal(bmw$n_residuals, 0L)

  expect_equal(nrow(result$summary), 3L)
})


test_that("perfect competitive relationships are handled without warnings", {
  t <- seq_len(30)

  dates <- seq(
    as.Date("2024-01-07"),
    by = "week",
    length.out = length(t)
  )

  data <- dplyr::bind_rows(
    tibble::tibble(
      date = dates,
      keyword = "BMW",
      hits_calibrated = 50 + t
    ),
    tibble::tibble(
      date = dates,
      keyword = "Audi",
      hits_calibrated = 30 + 2 * t
    ),
    tibble::tibble(
      date = dates,
      keyword = "Lexus",
      hits_calibrated = 40 + 3 * t
    )
  )

  expect_no_warning(
    result <- run_test_competitive(data)
  )

  expect_equal(
    result$summary$competitive_beta,
    rep(1, 3)
  )

  expect_equal(
    result$summary$r_squared,
    rep(1, 3)
  )

  expect_lt(
    max(abs(result$data$residual)),
    1e-10
  )
})

test_that("standardized competitive metrics are scale invariant", {
  data <- make_competitive_data()

  scaled <- data |>
    dplyr::mutate(
      hits_calibrated = dplyr::case_when(
        keyword == "BMW" ~ hits_calibrated * 5,
        keyword == "Audi" ~ hits_calibrated * 2,
        TRUE ~ hits_calibrated
      )
    )

  original <- run_test_competitive(data)
  transformed <- run_test_competitive(scaled)

  expect_equal(
    original$data$standardized,
    transformed$data$standardized
  )

  expect_equal(
    original$data$competitive_benchmark,
    transformed$data$competitive_benchmark
  )

  expect_equal(
    original$data$residual,
    transformed$data$residual
  )

  expect_equal(
    original$correlations,
    transformed$correlations
  )
})


test_that("input ordering and grouping do not affect results", {
  data <- make_competitive_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(date)

  expect_equal(
    run_test_competitive(reversed),
    run_test_competitive(data)
  )
})


test_that("alternative numeric interest columns are supported", {
  data <- make_competitive_data() |>
    dplyr::rename(
      alternative_interest = hits_calibrated
    )

  result <- run_test_competitive(
    data,
    value = "alternative_interest"
  )

  expect_equal(
    result$data,
    run_test_competitive()$data
  )
})

test_that("competitive models work across temporal resolutions", {
  data <- make_competitive_data()

  for (interval in c(30, 300, 3600, 86400, 604800)) {
    converted <- data |>
      dplyr::group_by(keyword) |>
      dplyr::mutate(
        date = as.POSIXct(
          "2024-01-01",
          tz = "UTC"
        ) +
          (dplyr::row_number() - 1) * interval
      ) |>
      dplyr::ungroup()

    result <- run_test_competitive(converted)

    expect_equal(result$config$n_complete, 156L)

    expect_equal(
      result$config$interval_seconds,
      interval
    )

    expect_true(
      all(is.finite(result$summary$competitive_beta))
    )
  }
})

test_that("invalid competitive analysis inputs are rejected", {
  data <- make_competitive_data()

  expect_error(
    run_test_competitive(list()),
    "data must be a data frame"
  )

  expect_error(
    run_test_competitive(data[0, ]),
    "data cannot be empty"
  )

  expect_error(
    run_test_competitive(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per keyword per timestamp"
  )

  expect_error(
    run_test_competitive(
      data,
      keywords = c("BMW", "Audi")
    ),
    "at least three keywords"
  )

  expect_error(
    run_test_competitive(
      data,
      keywords = c("BMW", "Audi", "Lexus", "Unknown")
    ),
    "Unknown keywords"
  )

  expect_error(
    competitive_dynamics(
      data,
      windows = c(4, 1.5)
    ),
    "windows must contain positive integers"
  )

  expect_error(
    competitive_dynamics(
      data,
      annual_period = 0
    ),
    "annual_period must be a positive integer"
  )

  expect_error(
    competitive_dynamics(
      data,
      exclude_last = NA
    ),
    "exclude_last must be TRUE or FALSE"
  )
})


test_that("insufficient common complete observations are rejected", {
  data <- make_competitive_data() |>
    dplyr::mutate(
      hits_calibrated = dplyr::if_else(
        keyword == "BMW" &
          date > min(date) + 7,
        NA_real_,
        hits_calibrated
      )
    )

  expect_error(
    run_test_competitive(data),
    "At least three common complete observations"
  )
})
