make_trend_plot_data <- function() {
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
      trend = 60 + 0.1 * t,
      seasonal = 5 * sin(2 * pi * t / 52),
      remainder = cos(2 * pi * t / 4)
    ),
    tibble::tibble(
      date = dates,
      keyword = "Audi",
      trend = 35 + 0.05 * t,
      seasonal = 3 * sin(2 * pi * t / 52),
      remainder = 0.5 * cos(2 * pi * t / 4)
    )
  ) |>
    dplyr::mutate(
      observed = trend + seasonal + remainder,
      seasonally_adjusted = observed - seasonal
    )
}


test_that("overlay plots build successfully", {
  data <- make_trend_plot_data()

  p <- plot_trend(data)

  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), nrow(data))
  expect_length(p$layers, 1L)

  expect_equal(
    p$labels$title,
    "Underlying Search Interest"
  )

  built <- ggplot2::ggplot_build(p)

  expect_equal(
    dplyr::n_distinct(built$data[[1L]]$group),
    2L
  )
})


test_that("overlay mode only requires trend values", {
  data <- make_trend_plot_data() |>
    dplyr::select(date, keyword, trend)

  p <- plot_trend(data)

  expect_s3_class(p, "ggplot")

  expect_no_error(ggplot2::ggplot_build(p))

  expect_error(
    plot_trend(data, mode = "components"),
    "Missing required columns"
  )
})


test_that("components mode displays all three series", {
  p <- plot_trend(
    make_trend_plot_data(),
    mode = "components"
  )

  expect_length(p$layers, 3L)

  built <- ggplot2::ggplot_build(p)

  expect_equal(
    nrow(built$layout$layout),
    2L
  )

  expect_equal(
    unique(built$data[[1L]]$colour),
    "grey65"
  )

  expect_equal(
    unique(built$data[[2L]]$colour),
    "#4682B4"
  )

  expect_equal(
    unique(built$data[[3L]]$colour),
    "#B22222"
  )
})


test_that("components mode uses common axis scales", {
  p <- plot_trend(
    make_trend_plot_data(),
    mode = "components"
  )

  layout <- ggplot2::ggplot_build(p)$layout$layout

  expect_equal(
    dplyr::n_distinct(layout$SCALE_Y),
    1L
  )

  expect_equal(
    dplyr::n_distinct(layout$SCALE_X),
    1L
  )
})


test_that("keyword selection works in both modes", {
  data <- make_trend_plot_data()

  for (mode in c("overlay", "components")) {
    p <- plot_trend(
      data,
      keywords = "BMW",
      mode = mode
    )

    expect_equal(
      unique(p$data$keyword),
      "BMW"
    )

    expect_equal(nrow(p$data), 52L)

    expect_no_error(ggplot2::ggplot_build(p))
  }
})


test_that("percentage formatting preserves component values", {
  data <- make_trend_plot_data() |>
    dplyr::mutate(
      dplyr::across(
        c(observed, seasonally_adjusted, trend),
        ~ .x / 100
      )
    )

  regular <- plot_trend(
    data,
    mode = "components"
  )

  percent <- plot_trend(
    data,
    mode = "components",
    percent = TRUE
  )

  expect_equal(percent$data, regular$data)

  expect_equal(
    percent$labels$title,
    "Underlying Share of Search"
  )

  expect_equal(
    percent$labels$y,
    "Share of Search"
  )

  formatter <- percent$scales$get_scales("y")$labels

  expect_equal(formatter(0.25), "25%")
})


test_that("percentage mode does not constrain component values", {
  data <- make_trend_plot_data() |>
    dplyr::mutate(trend = trend / 100)

  data$trend[1] <- -0.02
  data$trend[2] <- 1.02

  p <- plot_trend(
    data,
    percent = TRUE
  )

  expect_equal(min(p$data$trend), -0.02)
  expect_equal(max(p$data$trend), 1.02)

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("non-finite values are treated as missing", {
  data <- make_trend_plot_data()

  data$trend[10] <- Inf
  data$observed[20] <- NA_real_
  data$seasonally_adjusted[30] <- NaN

  p <- plot_trend(
    data,
    mode = "components"
  )

  expect_equal(nrow(p$data), nrow(data))

  expect_equal(sum(is.na(p$data$trend)), 1L)
  expect_equal(sum(is.na(p$data$observed)), 1L)

  expect_equal(
    sum(is.na(p$data$seasonally_adjusted)),
    1L
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("input ordering and grouping do not affect plot data", {
  data <- make_trend_plot_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(keyword)

  expect_equal(
    plot_trend(reversed)$data,
    plot_trend(data)$data
  )
})


test_that("intraday timestamps are supported", {
  data <- make_trend_plot_data()

  dates <- sort(unique(data$date))

  timestamps <- seq(
    as.POSIXct("2025-01-01", tz = "UTC"),
    by = "hour",
    length.out = length(dates)
  )

  data$date <- timestamps[
    match(data$date, dates)
  ]

  p <- plot_trend(data)

  expect_s3_class(p$data$date, "POSIXct")

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("invalid trend plot inputs are rejected", {
  data <- make_trend_plot_data()

  expect_error(
    plot_trend(list()),
    "data must be a data frame"
  )

  expect_error(
    plot_trend(data[0, ]),
    "No observations to plot"
  )

  expect_error(
    plot_trend(dplyr::select(data, -trend)),
    "Missing required columns"
  )

  expect_error(
    plot_trend(data, keywords = "unknown"),
    "Unknown keywords"
  )

  expect_error(
    plot_trend(data, percent = NA),
    "percent must be TRUE or FALSE"
  )

  expect_error(
    plot_trend(data, mode = "unknown")
  )

  expect_error(
    plot_trend(dplyr::bind_rows(data, data[1, ])),
    "one observation per keyword per timestamp"
  )

  invalid <- data
  invalid$trend <- as.character(invalid$trend)

  expect_error(
    plot_trend(invalid),
    "Trend components must be numeric"
  )

  missing <- data
  missing$trend <- NA_real_

  expect_error(
    plot_trend(missing),
    "No finite observations to plot"
  )
})


test_that("STL decomposition output can be plotted directly", {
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

  decomposition <- decompose_trends(data)

  for (mode in c("overlay", "components")) {
    p <- plot_trend(
      decomposition,
      mode = mode
    )

    expect_equal(
      nrow(p$data),
      nrow(decomposition)
    )

    expect_no_error(ggplot2::ggplot_build(p))
  }
})
