make_anomaly_plot_data <- function() {
  t <- seq_len(52)

  dates <- seq(
    as.Date("2024-01-07"),
    by = "week",
    length.out = length(t)
  )

  dplyr::bind_rows(
    tibble::tibble(
      date = dates,
      keyword = "BMW",
      expected = 60 + 0.1 * t,
      remainder = replace(
        rep(0, length(t)),
        c(10, 30),
        c(20, -15)
      )
    ),
    tibble::tibble(
      date = dates,
      keyword = "Audi",
      expected = 35 + 0.05 * t,
      remainder = replace(
        rep(0, length(t)),
        c(15, 40),
        c(10, -8)
      )
    )
  ) |>
    dplyr::mutate(
      observed = expected + remainder,
      relative_deviation = observed / expected - 1,
      anomaly = remainder != 0,
      anomaly_direction = dplyr::case_when(
        remainder > 0 ~ "positive",
        remainder < 0 ~ "negative",
        TRUE ~ "none"
      )
    )
}


test_that("both anomaly plot modes build successfully", {
  data <- make_anomaly_plot_data()

  for (percent in c(FALSE, TRUE)) {
    p <- plot_anomalies(
      data,
      percent = percent
    )

    expect_s3_class(p, "ggplot")
    expect_equal(nrow(p$data), nrow(data))
    expect_length(p$layers, 3L)

    expect_equal(
      p$labels$title,
      "Search Interest Anomalies"
    )

    expect_no_error(ggplot2::ggplot_build(p))
  }
})


test_that("all flagged anomalies are highlighted by default", {
  p <- plot_anomalies(make_anomaly_plot_data())

  points <- p$layers[[3L]]$data

  expect_equal(nrow(points), 4L)
  expect_true(all(points$anomaly))

  expect_equal(
    sum(points$anomaly_direction == "positive"),
    2L
  )

  expect_equal(
    sum(points$anomaly_direction == "negative"),
    2L
  )
})


test_that("direction filtering only affects anomaly markers", {
  data <- make_anomaly_plot_data()

  for (direction in c("positive", "negative")) {
    for (percent in c(FALSE, TRUE)) {
      p <- plot_anomalies(
        data,
        direction = direction,
        percent = percent
      )

      points <- p$layers[[3L]]$data

      expect_equal(nrow(p$data), nrow(data))
      expect_equal(nrow(points), 2L)

      expect_true(
        all(points$anomaly_direction == direction)
      )
    }
  }
})


test_that("relative deviation mode uses a zero reference", {
  p <- plot_anomalies(
    make_anomaly_plot_data(),
    percent = TRUE
  )

  built <- ggplot2::ggplot_build(p)

  expect_equal(
    unique(built$data[[1L]]$yintercept),
    0
  )

  formatter <- p$scales$get_scales("y")$labels

  expect_equal(formatter(0.25), "25%")

  expect_equal(
    p$labels$y,
    "Deviation from expected interest"
  )
})


test_that("anomaly markers use the intended metric", {
  data <- make_anomaly_plot_data()

  for (percent in c(FALSE, TRUE)) {
    p <- plot_anomalies(
      data,
      percent = percent
    )

    points <- p$layers[[3L]]$data
    built <- ggplot2::ggplot_build(p)

    expected <- if (percent) {
      points$relative_deviation
    } else {
      points$observed
    }

    expect_equal(
      sort(built$data[[3L]]$y),
      sort(expected)
    )
  }
})


test_that("keyword panels have independent y-axis scales", {
  p <- plot_anomalies(make_anomaly_plot_data())

  layout <- ggplot2::ggplot_build(p)$layout$layout

  expect_equal(nrow(layout), 2L)

  expect_equal(
    dplyr::n_distinct(layout$SCALE_Y),
    2L
  )

  expect_equal(
    dplyr::n_distinct(layout$SCALE_X),
    1L
  )
})


test_that("keyword selection restricts panels and markers", {
  p <- plot_anomalies(
    make_anomaly_plot_data(),
    keywords = "BMW"
  )

  expect_equal(unique(p$data$keyword), "BMW")
  expect_equal(nrow(p$data), 52L)

  expect_equal(
    nrow(p$layers[[3L]]$data),
    2L
  )
})


test_that("series without anomalies can be plotted", {
  data <- make_anomaly_plot_data()

  data$anomaly <- FALSE
  data$anomaly_direction <- "none"

  for (percent in c(FALSE, TRUE)) {
    p <- plot_anomalies(
      data,
      percent = percent
    )

    expect_equal(
      nrow(p$layers[[3L]]$data),
      0L
    )

    expect_no_error(ggplot2::ggplot_build(p))
  }
})


test_that("missing anomaly classifications are not highlighted", {
  data <- make_anomaly_plot_data()

  flagged <- which(data$anomaly)[1L]

  data$anomaly[flagged] <- NA
  data$anomaly_direction[flagged] <- NA_character_

  p <- plot_anomalies(data)

  expect_equal(nrow(p$data), nrow(data))

  expect_equal(
    nrow(p$layers[[3L]]$data),
    3L
  )
})


test_that("undefined relative deviations suppress only affected markers", {
  data <- make_anomaly_plot_data()

  flagged <- which(data$anomaly)[1L]

  data$relative_deviation[flagged] <- NA_real_

  regular <- plot_anomalies(data)

  percent <- plot_anomalies(
    data,
    percent = TRUE
  )

  expect_equal(
    nrow(regular$layers[[3L]]$data),
    4L
  )

  expect_equal(
    nrow(percent$layers[[3L]]$data),
    3L
  )

  expect_equal(nrow(percent$data), nrow(data))
})


test_that("non-finite measurement values become missing", {
  data <- make_anomaly_plot_data()

  data$observed[1] <- Inf
  data$expected[2] <- -Inf
  data$relative_deviation[3] <- NaN

  p <- plot_anomalies(data)

  expect_equal(sum(is.na(p$data$observed)), 1L)
  expect_equal(sum(is.na(p$data$expected)), 1L)

  expect_equal(
    sum(is.na(p$data$relative_deviation)),
    1L
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("availability checks depend on plotting mode", {
  data <- make_anomaly_plot_data()

  data$relative_deviation <- NA_real_

  expect_no_error(
    ggplot2::ggplot_build(plot_anomalies(data))
  )

  expect_error(
    plot_anomalies(data, percent = TRUE),
    "No finite observations to plot"
  )
})


test_that("input ordering and grouping do not affect plot data", {
  data <- make_anomaly_plot_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(keyword)

  expect_equal(
    plot_anomalies(reversed)$data,
    plot_anomalies(data)$data
  )
})


test_that("intraday timestamps are supported", {
  data <- make_anomaly_plot_data()

  dates <- sort(unique(data$date))

  timestamps <- seq(
    as.POSIXct("2025-01-01", tz = "UTC"),
    by = "hour",
    length.out = length(dates)
  )

  data$date <- timestamps[
    match(data$date, dates)
  ]

  p <- plot_anomalies(data)

  expect_s3_class(p$data$date, "POSIXct")

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("invalid anomaly plot inputs are rejected", {
  data <- make_anomaly_plot_data()

  expect_error(
    plot_anomalies(list()),
    "data must be a data frame"
  )

  expect_error(
    plot_anomalies(data[0, ]),
    "No observations to plot"
  )

  expect_error(
    plot_anomalies(dplyr::select(data, -expected)),
    "Missing required columns"
  )

  expect_error(
    plot_anomalies(data, keywords = "unknown"),
    "Unknown keywords"
  )

  expect_error(
    plot_anomalies(data, percent = NA),
    "percent must be TRUE or FALSE"
  )

  expect_error(
    plot_anomalies(data, direction = "unknown")
  )

  expect_error(
    plot_anomalies(dplyr::bind_rows(data, data[1, ])),
    "one observation per keyword per timestamp"
  )

  invalid <- data
  invalid$anomaly <- as.integer(invalid$anomaly)

  expect_error(
    plot_anomalies(invalid),
    "anomaly must be logical"
  )

  invalid <- data
  invalid$anomaly_direction[1] <- "unknown"

  expect_error(
    plot_anomalies(invalid),
    "Invalid anomaly_direction values"
  )

  invalid <- data
  invalid$anomaly_direction[
    which(invalid$anomaly)[1L]
  ] <- "none"

  expect_error(
    plot_anomalies(invalid),
    "Flagged anomalies must have"
  )
})


test_that("detected anomalies can be plotted directly", {
  t <- seq_len(156)

  data <- tibble::tibble(
    date = seq(
      as.Date("2022-01-02"),
      by = "week",
      length.out = length(t)
    ),
    keyword = "BMW",
    hits_calibrated = 50 +
      0.1 * t +
      5 * sin(2 * pi * t / 52) +
      cos(2 * pi * t / 4)
  )

  data$hits_calibrated[100] <-
    data$hits_calibrated[100] + 20

  anomalies <- data |>
    decompose_trends() |>
    detect_anomalies()

  for (percent in c(FALSE, TRUE)) {
    p <- plot_anomalies(
      anomalies,
      percent = percent
    )

    expect_equal(
      nrow(p$data),
      nrow(anomalies)
    )

    expect_no_error(ggplot2::ggplot_build(p))
  }
})
