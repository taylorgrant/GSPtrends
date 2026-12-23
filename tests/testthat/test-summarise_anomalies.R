make_episode_data <- function() {
  scores <- c(
    0,
    4,
    6,
    5,
    -4,
    -7,
    0,
    4,
    5,
    0,
    6,
    0
  )

  remainder <- scores * 2

  tibble::tibble(
    date = seq(
      as.Date("2024-01-07"),
      by = "week",
      length.out = length(scores)
    ),
    keyword = "BMW",
    observed = 50 + remainder,
    expected = 50,
    remainder = remainder,
    anomaly_score = scores,
    anomaly = abs(scores) >= 3.5,
    anomaly_direction = dplyr::case_when(
      scores >= 3.5 ~ "positive",
      scores <= -3.5 ~ "negative",
      TRUE ~ "none"
    ),
    relative_deviation = remainder / 50
  )
}

test_that("contiguous anomalies form directional episodes", {
  result <- summarise_anomalies(
    make_episode_data()
  )

  expect_equal(nrow(result), 4L)

  expect_equal(
    result$episode_id,
    1:4
  )

  expect_equal(
    result$duration,
    c(3L, 2L, 2L, 1L)
  )

  expect_equal(
    result$anomaly_direction,
    c("positive", "negative", "positive", "positive")
  )
})


test_that("episode boundaries and peaks are correctly identified", {
  data <- make_episode_data()

  result <- summarise_anomalies(data)

  expect_equal(
    result$start_date,
    data$date[c(2, 5, 8, 11)]
  )

  expect_equal(
    result$end_date,
    data$date[c(4, 6, 9, 11)]
  )

  expect_equal(
    result$peak_date,
    data$date[c(3, 6, 9, 11)]
  )

  expect_equal(
    result$peak_score,
    c(6, -7, 5, 6)
  )
})


test_that("episode metrics match their analytical definitions", {
  data <- make_episode_data()

  result <- summarise_anomalies(data)

  first <- data[2:4, ]

  expect_equal(
    result$mean_observed[1],
    mean(first$observed)
  )

  expect_equal(
    result$mean_expected[1],
    mean(first$expected)
  )

  expect_equal(
    result$mean_deviation[1],
    mean(first$relative_deviation)
  )

  expect_equal(
    result$cumulative_observed[1],
    sum(first$observed)
  )

  expect_equal(
    result$cumulative_expected[1],
    sum(first$expected)
  )

  expect_equal(
    result$cumulative_excess[1],
    sum(first$remainder)
  )

  expect_equal(
    result$relative_excess[1],
    sum(first$remainder) / sum(first$expected)
  )

  expect_equal(
    result$cumulative_excess,
    c(30, -22, 18, 12)
  )
})


test_that("relative excess weights deviations by expected interest", {
  data <- make_episode_data()

  data$expected[2:4] <- c(20, 50, 100)

  data$observed <-
    data$expected + data$remainder

  data$relative_deviation <-
    data$remainder / data$expected

  result <- summarise_anomalies(data)

  first <- data[2:4, ]

  expect_equal(
    result$relative_excess[1],
    stats::weighted.mean(
      first$relative_deviation,
      first$expected
    )
  )
})


test_that("tied peak scores select the earliest timestamp", {
  data <- make_episode_data()

  data$anomaly_score[2:4] <- 6

  result <- summarise_anomalies(data)

  expect_equal(
    result$peak_date[1],
    data$date[2]
  )
})

test_that("missing timestamps split otherwise contiguous episodes", {
  data <- make_episode_data()[-3, ]

  result <- summarise_anomalies(data)

  expect_equal(nrow(result), 5L)

  expect_equal(
    result$duration,
    c(1L, 1L, 2L, 2L, 1L)
  )
})


test_that("undefined anomaly classifications break episodes", {
  data <- make_episode_data()

  data$anomaly[3] <- NA
  data$anomaly_score[3] <- NA_real_
  data$anomaly_direction[3] <- NA_character_

  result <- summarise_anomalies(data)

  expect_equal(nrow(result), 5L)

  expect_equal(
    result$duration,
    c(1L, 1L, 2L, 2L, 1L)
  )
})


test_that("episodes can begin at the first and end at the last observation", {
  data <- make_episode_data()

  data$anomaly[c(1, 12)] <- TRUE
  data$anomaly_direction[c(1, 12)] <- "positive"
  data$anomaly_score[c(1, 12)] <- 4

  result <- summarise_anomalies(data)

  expect_equal(nrow(result), 4L)

  expect_equal(
    result$start_date[1],
    min(data$date)
  )

  expect_equal(
    result$end_date[4],
    max(data$date)
  )

  expect_equal(
    result$duration,
    c(4L, 2L, 2L, 2L)
  )
})

test_that("weekly episode durations represent covered observation periods", {
  result <- summarise_anomalies(
    make_episode_data()
  )

  expect_true(all(result$frequency == "weekly"))

  expect_equal(
    result$interval_seconds,
    rep(604800, 4)
  )

  expect_equal(
    result$duration_days,
    result$duration * 7
  )

  expect_equal(
    result$duration_hours,
    result$duration * 168
  )
})


test_that("monthly episodes account for variable month lengths", {
  data <- make_episode_data()

  data$date <- seq(
    as.Date("2024-01-01"),
    by = "month",
    length.out = nrow(data)
  )

  result <- summarise_anomalies(data)

  expect_equal(nrow(result), 4L)
  expect_true(all(result$frequency == "monthly"))

  expect_equal(
    result$duration,
    c(3L, 2L, 2L, 1L)
  )

  expect_true(all(is.na(result$duration_seconds)))
  expect_true(all(is.na(result$duration_days)))
})


test_that("missing months break monthly episodes", {
  data <- make_episode_data()

  data$date <- seq(
    as.Date("2024-01-01"),
    by = "month",
    length.out = nrow(data)
  )

  result <- summarise_anomalies(
    data[-3, ]
  )

  expect_equal(nrow(result), 5L)
})


test_that("fixed-interval durations work across temporal resolutions", {
  for (interval in c(30, 300, 3600, 86400, 604800)) {
    data <- make_episode_data()

    data$date <- seq(
      as.POSIXct("2024-01-07", tz = "UTC"),
      by = interval,
      length.out = nrow(data)
    )

    result <- summarise_anomalies(data)

    expect_equal(nrow(result), 4L)

    expect_equal(
      result$duration_seconds,
      result$duration * interval
    )

    expect_equal(
      result$duration_minutes,
      result$duration * interval / 60
    )

    expect_equal(
      result$duration_hours,
      result$duration * interval / 3600
    )
  }
})

test_that("cumulative metrics require complete finite observations", {
  data <- make_episode_data()

  data$observed[3] <- NA_real_

  result <- summarise_anomalies(data)

  expect_true(is.na(result$cumulative_observed[1]))

  expect_equal(
    result$mean_observed[1],
    mean(data$observed[2:4], na.rm = TRUE)
  )

  expect_equal(result$cumulative_excess[1], 30)
})


test_that("missing remainder values invalidate cumulative excess", {
  data <- make_episode_data()

  data$remainder[3] <- NA_real_

  result <- summarise_anomalies(data)

  expect_true(is.na(result$cumulative_excess[1]))
  expect_true(is.na(result$relative_excess[1]))
})


test_that("nonpositive cumulative expected interest invalidates relative excess", {
  data <- make_episode_data()

  data$expected[2:4] <- 0

  result <- summarise_anomalies(data)

  expect_equal(result$cumulative_expected[1], 0)
  expect_true(is.na(result$relative_excess[1]))
})


test_that("datasets without anomalies return typed empty output", {
  data <- make_episode_data()

  populated <- summarise_anomalies(data)

  data$anomaly[] <- FALSE
  data$anomaly_direction[] <- "none"

  result <- summarise_anomalies(data)

  expect_equal(nrow(result), 0L)
  expect_named(result, names(populated))

  expect_equal(
    lapply(result, class),
    lapply(populated, class)
  )

  expect_s3_class(result$start_date, "Date")
})


test_that("empty datasets retain the episode output schema", {
  data <- make_episode_data()

  result <- summarise_anomalies(data[0, ])

  expect_equal(nrow(result), 0L)

  expect_named(
    result,
    names(summarise_anomalies(data))
  )
})

test_that("episode identifiers are independent across keywords", {
  bmw <- make_episode_data()

  audi <- bmw |>
    dplyr::mutate(keyword = "Audi")

  result <- summarise_anomalies(
    dplyr::bind_rows(bmw, audi)
  )

  expect_equal(nrow(result), 8L)

  expect_equal(
    result$episode_id,
    rep(1:4, 2)
  )
})


test_that("relative episode metrics are scale invariant", {
  data <- make_episode_data()

  scaled <- data |>
    dplyr::mutate(
      dplyr::across(
        c(observed, expected, remainder),
        ~ .x * 5
      )
    )

  original <- summarise_anomalies(data)
  transformed <- summarise_anomalies(scaled)

  expect_equal(
    transformed$cumulative_excess,
    original$cumulative_excess * 5
  )

  expect_equal(
    transformed$relative_excess,
    original$relative_excess
  )

  expect_equal(
    transformed$duration,
    original$duration
  )

  expect_equal(
    transformed$peak_score,
    original$peak_score
  )
})


test_that("input ordering and grouping do not affect episodes", {
  data <- make_episode_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(date)

  expect_equal(
    summarise_anomalies(reversed),
    summarise_anomalies(data)
  )
})

test_that("invalid anomaly classifications are rejected", {
  data <- make_episode_data()

  invalid <- data
  invalid$anomaly <- as.integer(invalid$anomaly)

  expect_error(
    summarise_anomalies(invalid),
    "anomaly must be logical"
  )

  invalid <- data
  invalid$anomaly_score[2] <- Inf

  expect_error(
    summarise_anomalies(invalid),
    "require finite scores"
  )

  invalid <- data
  invalid$anomaly_direction[2] <- "none"

  expect_error(
    summarise_anomalies(invalid),
    "valid anomaly directions"
  )

  invalid <- data
  invalid$anomaly_direction[2] <- "negative"

  expect_error(
    summarise_anomalies(invalid),
    "must agree with anomaly score signs"
  )
})


test_that("invalid observation grids are rejected", {
  data <- make_episode_data()

  invalid <- data
  invalid$date[3] <- invalid$date[3] + 1

  expect_error(
    summarise_anomalies(invalid),
    "do not align"
  )

  expect_error(
    summarise_anomalies(data[1, ]),
    "At least two distinct timestamps"
  )
})


test_that("invalid datasets are rejected", {
  data <- make_episode_data()

  expect_error(
    summarise_anomalies(list()),
    "data must be a data frame"
  )

  expect_error(
    summarise_anomalies(
      dplyr::select(data, -expected)
    ),
    "Missing required columns"
  )

  expect_error(
    summarise_anomalies(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per keyword per timestamp"
  )

  invalid <- data
  invalid$expected <- as.character(invalid$expected)

  expect_error(
    summarise_anomalies(invalid),
    "must be numeric"
  )
})

test_that("anomaly detection output supports episode aggregation", {
  remainder <- rep(
    c(-2, -1, 0, 1, 2),
    times = 20
  )

  remainder[25:27] <- c(15, 20, 12)
  remainder[75:76] <- c(-15, -20)

  data <- tibble::tibble(
    date = seq(
      as.Date("2024-01-07"),
      by = "week",
      length.out = length(remainder)
    ),
    keyword = "BMW",
    trend = 50,
    seasonal = 5,
    remainder = remainder,
    observed = trend + seasonal + remainder
  )

  anomalies <- detect_anomalies(data)

  result <- summarise_anomalies(anomalies)

  expect_equal(nrow(result), 2L)

  expect_equal(
    result$duration,
    c(3L, 2L)
  )

  expect_equal(
    result$cumulative_excess,
    c(47, -35)
  )

  expect_equal(
    sum(result$duration),
    sum(anomalies$anomaly, na.rm = TRUE)
  )
})
