make_momentum_data <- function(n = 156L) {
  t <- seq_len(n)

  trend <- 50 + 0.1 * t
  seasonal <- 5 * sin(2 * pi * t / 52)
  remainder <- cos(2 * pi * t / 4)

  tibble::tibble(
    date = seq(
      as.Date("2022-01-02"),
      by = "week",
      length.out = n
    ),
    keyword = "BMW",
    observed = trend + seasonal + remainder,
    seasonally_adjusted = trend + remainder,
    trend = trend
  )
}

test_that("weekly momentum summaries use default windows", {
  result <- momentum_summary(
    make_momentum_data()
  )

  prefixes <- c(
    "observed_momentum_",
    "adjusted_momentum_",
    "trend_momentum_",
    "observed_yoy_",
    "adjusted_yoy_",
    "trend_yoy_",
    "recent_share_"
  )

  expected <- c(
    "keyword",
    "start_date",
    "end_date",
    unlist(
      lapply(
        c(4, 13, 26, 52),
        function(w) paste0(prefixes, w)
      ),
      use.names = FALSE
    )
  )

  expect_named(result, expected)
  expect_equal(nrow(result), 1L)
  expect_equal(ncol(result), 31L)
})


test_that("custom windows are sorted and deduplicated", {
  result <- momentum_summary(
    make_momentum_data(),
    windows = c(26, 4, 13, 4)
  )

  expect_equal(ncol(result), 24L)

  expect_equal(
    grep(
      "^observed_momentum_",
      names(result),
      value = TRUE
    ),
    c(
      "observed_momentum_4",
      "observed_momentum_13",
      "observed_momentum_26"
    )
  )
})

test_that("momentum matches adjacent-window growth for each component", {
  data <- make_momentum_data()

  w <- 13L
  n <- nrow(data)

  result <- momentum_summary(
    data,
    windows = w
  )

  components <- c(
    observed = "observed",
    adjusted = "seasonally_adjusted",
    trend = "trend"
  )

  recent <- (n - w + 1L):n

  previous <- (n - 2L * w + 1L):(n - w)

  for (prefix in names(components)) {
    x <- data[[components[[prefix]]]]

    expected <- mean(x[recent]) /
      mean(x[previous]) -
      1

    expect_equal(
      result[[paste0(prefix, "_momentum_", w)]],
      expected
    )
  }
})


test_that("annual growth matches the specified observation offset", {
  data <- make_momentum_data()

  w <- 13L
  annual <- 52L
  n <- nrow(data)

  result <- momentum_summary(
    data,
    windows = w,
    annual_period = annual
  )

  components <- c(
    observed = "observed",
    adjusted = "seasonally_adjusted",
    trend = "trend"
  )

  recent <- (n - w + 1L):n

  year_ago <- recent - annual

  for (prefix in names(components)) {
    x <- data[[components[[prefix]]]]

    expected <- mean(x[recent]) /
      mean(x[year_ago]) -
      1

    expect_equal(
      result[[paste0(prefix, "_yoy_", w)]],
      expected
    )
  }
})


test_that("custom annual periods are respected", {
  data <- make_momentum_data()

  result <- momentum_summary(
    data,
    windows = 4,
    annual_period = 26
  )

  n <- nrow(data)

  recent <- (n - 3L):n

  expected <- mean(data$trend[recent]) /
    mean(data$trend[recent - 26L]) -
    1

  expect_equal(
    result$trend_yoy_4,
    expected
  )
})


test_that("identical components produce identical growth metrics", {
  data <- make_momentum_data() |>
    dplyr::mutate(
      observed = trend,
      seasonally_adjusted = trend
    )

  result <- momentum_summary(data)

  for (w in c(4, 13, 26, 52)) {
    expect_equal(
      result[[paste0("observed_momentum_", w)]],
      result[[paste0("adjusted_momentum_", w)]]
    )

    expect_equal(
      result[[paste0("adjusted_momentum_", w)]],
      result[[paste0("trend_momentum_", w)]]
    )

    expect_equal(
      result[[paste0("observed_yoy_", w)]],
      result[[paste0("trend_yoy_", w)]]
    )
  }
})

test_that("recent share is calculated from observed interest only", {
  bmw <- make_momentum_data()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      observed = observed * 0.5,
      seasonally_adjusted = seasonally_adjusted * 2,
      trend = trend * 3
    )

  result <- momentum_summary(
    dplyr::bind_rows(bmw, audi)
  )

  bmw_result <- result |>
    dplyr::filter(keyword == "BMW")

  audi_result <- result |>
    dplyr::filter(keyword == "Audi")

  for (w in c(4, 13, 26, 52)) {
    expect_equal(
      bmw_result[[paste0("recent_share_", w)]],
      2 / 3
    )

    expect_equal(
      audi_result[[paste0("recent_share_", w)]],
      1 / 3
    )

    expect_equal(
      sum(result[[paste0("recent_share_", w)]]),
      1
    )
  }
})


test_that("component summaries are joined by keyword rather than row order", {
  bmw <- make_momentum_data()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      observed = observed * 0.5,
      seasonally_adjusted = seasonally_adjusted * 2,
      trend = rev(trend) * 3
    )

  combined <- momentum_summary(
    dplyr::bind_rows(bmw, audi)
  )

  growth_cols <- grep(
    "_momentum_|_yoy_",
    names(combined),
    value = TRUE
  )

  for (individual in list(bmw, audi)) {
    keyword_id <- unique(individual$keyword)

    separate <- momentum_summary(individual)

    matched <- combined |>
      dplyr::filter(keyword == keyword_id)

    expect_equal(
      matched[growth_cols],
      separate[growth_cols]
    )
  }
})


test_that("a single keyword has complete competitive share", {
  result <- momentum_summary(
    make_momentum_data()
  )

  expect_equal(result$recent_share_4, 1)
  expect_equal(result$recent_share_13, 1)
  expect_equal(result$recent_share_26, 1)
  expect_equal(result$recent_share_52, 1)
})

test_that("insufficient history returns missing comparison metrics", {
  data <- make_momentum_data(n = 20)

  result <- momentum_summary(
    data,
    windows = c(4, 13, 26)
  )

  expect_true(is.finite(result$observed_momentum_4))

  expect_true(is.na(result$observed_momentum_13))
  expect_true(is.na(result$observed_momentum_26))

  expect_true(is.na(result$observed_yoy_4))
  expect_true(is.na(result$trend_yoy_4))

  expect_equal(result$recent_share_13, 1)
  expect_true(is.na(result$recent_share_26))
})


test_that("missing component observations affect only relevant metrics", {
  data <- make_momentum_data()

  data$seasonally_adjusted[nrow(data)] <- NA_real_

  result <- momentum_summary(
    data,
    windows = 13
  )

  expect_true(is.na(result$adjusted_momentum_13))
  expect_true(is.na(result$adjusted_yoy_13))

  expect_true(is.finite(result$observed_momentum_13))
  expect_true(is.finite(result$trend_momentum_13))

  expect_equal(result$recent_share_13, 1)
})


test_that("missing competitor observations invalidate recent share", {
  bmw <- make_momentum_data()

  audi <- bmw |>
    dplyr::mutate(
      keyword = "Audi",
      observed = observed * 0.5
    )

  audi$observed[nrow(audi)] <- NA_real_

  result <- momentum_summary(
    dplyr::bind_rows(bmw, audi),
    windows = 13
  )

  expect_true(all(is.na(result$recent_share_13)))

  expect_true(
    is.finite(
      result$observed_momentum_13[
        result$keyword == "BMW"
      ]
    )
  )
})


test_that("nonpositive reference means invalidate relative growth", {
  data <- make_momentum_data()

  n <- nrow(data)

  data$trend[(n - 7L):(n - 4L)] <- 0

  result <- momentum_summary(
    data,
    windows = 4
  )

  expect_true(is.na(result$trend_momentum_4))

  expect_true(
    is.finite(result$observed_momentum_4)
  )
})


test_that("missing timestamps are not compressed into adjacent windows", {
  data <- make_momentum_data()

  data <- data[-(nrow(data) - 2L), ]

  result <- momentum_summary(
    data,
    windows = 4
  )

  expect_true(is.na(result$observed_momentum_4))
  expect_true(is.na(result$adjusted_momentum_4))
  expect_true(is.na(result$trend_momentum_4))
  expect_true(is.na(result$recent_share_4))
})

test_that("the final timestamp is retained by default", {
  data <- make_momentum_data()

  result <- momentum_summary(data)

  expect_equal(
    result$end_date,
    max(data$date)
  )
})


test_that("endpoint exclusion is passed to all component summaries", {
  data <- make_momentum_data()

  excluded <- momentum_summary(
    data,
    exclude_last = TRUE
  )

  trimmed <- momentum_summary(
    data[-nrow(data), ],
    exclude_last = FALSE
  )

  expect_equal(excluded, trimmed)
})


test_that("default windows reflect temporal resolution", {
  cases <- list(
    list(by = "month", windows = c(1, 3, 6, 12)),
    list(by = "week", windows = c(4, 13, 26, 52)),
    list(by = "day", windows = c(7, 14, 28, 90)),
    list(by = "hour", windows = c(6, 12, 24, 48)),
    list(by = "min", windows = c(5, 15, 30, 60)),
    list(by = 30, windows = c(2, 10, 30, 60))
  )

  for (case in cases) {
    data <- make_momentum_data()

    data$date <- seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = case$by,
      length.out = nrow(data)
    )

    result <- momentum_summary(data)

    expect_equal(
      grep(
        "^observed_momentum_",
        names(result),
        value = TRUE
      ),
      paste0(
        "observed_momentum_",
        case$windows
      )
    )
  }
})


test_that("unaligned timestamps are rejected", {
  data <- make_momentum_data()

  data$date[10] <- data$date[10] + 1

  expect_error(
    momentum_summary(data),
    "do not align"
  )
})

test_that("momentum and share are invariant to common positive scaling", {
  data <- make_momentum_data()

  scaled <- data |>
    dplyr::mutate(
      dplyr::across(
        c(observed, seasonally_adjusted, trend),
        ~ .x * 5
      )
    )

  expect_equal(
    momentum_summary(data),
    momentum_summary(scaled),
    tolerance = 1e-10
  )
})


test_that("input ordering and grouping do not affect momentum", {
  data <- make_momentum_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(date)

  expect_equal(
    momentum_summary(reversed),
    momentum_summary(data)
  )
})


test_that("irrelevant measurement metadata does not affect momentum", {
  data <- make_momentum_data()

  metadata <- data |>
    dplyr::mutate(
      hits = 100,
      hits_status = "observed",
      query = rep(
        c("q1", "q2"),
        length.out = dplyr::n()
      )
    )

  expect_equal(
    momentum_summary(metadata),
    momentum_summary(data)
  )
})

test_that("invalid windows are rejected", {
  data <- make_momentum_data()

  for (w in list(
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
      momentum_summary(data, windows = w),
      "windows must contain positive integers"
    )
  }
})


test_that("invalid annual periods are rejected", {
  data <- make_momentum_data()

  for (p in list(
    0,
    -1,
    1.5,
    Inf,
    NA_real_,
    numeric(),
    "52",
    c(26, 52),
    .Machine$integer.max + 1
  )) {
    expect_error(
      momentum_summary(data, annual_period = p),
      "annual_period must be a positive integer"
    )
  }
})


test_that("invalid datasets are rejected", {
  data <- make_momentum_data()

  expect_error(
    momentum_summary(list()),
    "data must be a data frame"
  )

  expect_error(
    momentum_summary(data[0, ]),
    "No decomposition observations available"
  )

  expect_error(
    momentum_summary(
      dplyr::select(data, -trend)
    ),
    "Missing required columns"
  )

  expect_error(
    momentum_summary(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per keyword per timestamp"
  )

  invalid <- data
  invalid$trend <- as.character(invalid$trend)

  expect_error(
    momentum_summary(invalid),
    "Decomposition components must be numeric"
  )

  invalid <- data
  invalid$date <- as.character(invalid$date)

  expect_error(
    momentum_summary(invalid),
    "Date or POSIXct"
  )

  invalid <- data
  invalid$keyword[1] <- NA_character_

  expect_error(
    momentum_summary(invalid),
    "valid and non-missing"
  )

  expect_error(
    momentum_summary(data, exclude_last = NA),
    "exclude_last must be TRUE or FALSE"
  )
})

test_that("STL output can be summarized directly", {
  data <- make_momentum_data() |>
    dplyr::mutate(
      hits_calibrated = observed
    )

  decomposition <- decompose_trends(data)

  result <- momentum_summary(decomposition)

  expect_equal(nrow(result), 1L)

  expect_equal(
    result$end_date,
    max(decomposition$date)
  )

  expect_true(is.finite(result$observed_momentum_13))
  expect_true(is.finite(result$adjusted_momentum_13))
  expect_true(is.finite(result$trend_momentum_13))

  expect_true(is.finite(result$observed_yoy_13))
  expect_true(is.finite(result$adjusted_yoy_13))
  expect_true(is.finite(result$trend_yoy_13))
})


test_that("momentum agrees with direct query summaries", {
  data <- make_momentum_data()

  result <- momentum_summary(
    data,
    windows = 13,
    annual_period = 52
  )

  components <- c(
    observed = "observed",
    adjusted = "seasonally_adjusted",
    trend = "trend"
  )

  for (prefix in names(components)) {
    expected <- query_summary(
      data,
      value = components[[prefix]],
      windows = 13,
      annual_period = 52,
      exclude_last = FALSE
    )

    expect_equal(
      result[[paste0(prefix, "_momentum_13")]],
      expected$period_change_13
    )

    expect_equal(
      result[[paste0(prefix, "_yoy_13")]],
      expected$yoy_change_13
    )
  }
})
