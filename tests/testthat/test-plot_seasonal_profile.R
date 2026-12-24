make_seasonal_plot_data <- function(
  frequency = "monthly",
  periods = 1:12,
  interval_seconds = NA_real_
) {
  effect <- 0.15 *
    sin(
      2 * pi * seq_along(periods) / length(periods)
    )

  dplyr::bind_rows(
    tibble::tibble(
      keyword = "BMW",
      period = periods,
      mean_trend = 60,
      relative_effect = effect
    ),
    tibble::tibble(
      keyword = "Audi",
      period = periods,
      mean_trend = 35,
      relative_effect = effect * 0.8
    )
  ) |>
    dplyr::mutate(
      seasonal_effect = relative_effect * mean_trend,
      seasonal_index = 100 * (1 + relative_effect),
      frequency = .env$frequency,
      method = "median",
      interval_seconds = .env$interval_seconds,
      timezone = "UTC",
      n = 5L
    )
}


test_that("line and heatmap plots build successfully", {
  data <- make_seasonal_plot_data()

  line <- plot_seasonal_profile(data)

  heatmap <- plot_seasonal_profile(
    data,
    type = "heatmap"
  )

  expect_s3_class(line, "ggplot")
  expect_s3_class(heatmap, "ggplot")

  expect_equal(nrow(line$data), 24L)
  expect_equal(nrow(heatmap$data), 24L)

  expect_no_error(ggplot2::ggplot_build(line))
  expect_no_error(ggplot2::ggplot_build(heatmap))
})


test_that("metric selection preserves the supplied values", {
  data <- make_seasonal_plot_data() |>
    dplyr::arrange(keyword, period)

  metric_columns <- c(
    relative = "relative_effect",
    absolute = "seasonal_effect",
    index = "seasonal_index"
  )

  for (metric in names(metric_columns)) {
    p <- plot_seasonal_profile(
      data,
      metric = metric
    )

    expect_equal(
      p$data$plot_value,
      data[[metric_columns[[metric]]]]
    )
  }
})


test_that("reference lines match the selected metric", {
  data <- make_seasonal_plot_data()

  references <- c(
    relative = 0,
    absolute = 0,
    index = 100
  )

  for (metric in names(references)) {
    p <- plot_seasonal_profile(
      data,
      metric = metric
    )

    built <- ggplot2::ggplot_build(p)

    expect_equal(
      unique(built$data[[1L]]$yintercept),
      unname(references[[metric]])
    )
  }
})


test_that("relative and index heatmaps use fixed color limits", {
  data <- make_seasonal_plot_data()

  relative <- plot_seasonal_profile(
    data,
    type = "heatmap"
  )

  index <- plot_seasonal_profile(
    data,
    type = "heatmap",
    metric = "index"
  )

  expect_equal(
    relative$scales$get_scales("fill")$limits,
    c(-0.25, 0.25)
  )

  expect_equal(
    index$scales$get_scales("fill")$limits,
    c(75, 125)
  )
})


test_that("absolute heatmaps use symmetric finite limits", {
  data <- make_seasonal_plot_data()

  data$seasonal_effect[1] <- Inf

  p <- plot_seasonal_profile(
    data,
    metric = "absolute",
    type = "heatmap"
  )

  limit <- max(
    abs(data$seasonal_effect[
      is.finite(data$seasonal_effect)
    ])
  )

  expect_equal(
    p$scales$get_scales("fill")$limits,
    c(-limit, limit)
  )

  expect_equal(sum(is.na(p$data$plot_value)), 1L)

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("flat absolute profiles have valid color limits", {
  data <- make_seasonal_plot_data()
  data$seasonal_effect <- 0

  p <- plot_seasonal_profile(
    data,
    metric = "absolute",
    type = "heatmap"
  )

  expect_equal(
    p$scales$get_scales("fill")$limits,
    c(-1, 1)
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("color saturation does not modify seasonal effects", {
  data <- make_seasonal_plot_data()

  data$relative_effect[1] <- 0.75

  p <- plot_seasonal_profile(
    data,
    type = "heatmap",
    color_limit = 0.10
  )

  expect_equal(
    p$scales$get_scales("fill")$limits,
    c(-0.10, 0.10)
  )

  expect_equal(
    max(p$data$plot_value),
    0.75
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("missing seasonal periods are completed", {
  data <- make_seasonal_plot_data() |>
    dplyr::filter(
      !(keyword == "BMW" & period == 6)
    )

  for (type in c("line", "heatmap")) {
    p <- plot_seasonal_profile(
      data,
      type = type
    )

    expect_equal(nrow(p$data), 24L)

    missing <- p$data |>
      dplyr::filter(
        keyword == "BMW",
        period == 6
      )

    expect_equal(nrow(missing), 1L)
    expect_true(is.na(missing$plot_value))
  }
})


test_that("all supported seasonal frequencies build", {
  configurations <- list(
    monthly = 1:12,
    weekly = 1:53,
    daily = 1:366,
    day_of_week = 1:7,
    hour_of_day = 0:23,
    hour_of_week = 0:167,
    time_of_day = 0:287
  )

  for (frequency in names(configurations)) {
    periods <- configurations[[frequency]]

    data <- make_seasonal_plot_data(
      frequency = frequency,
      periods = periods,
      interval_seconds = if (frequency == "time_of_day") {
        300
      } else {
        NA_real_
      }
    )

    for (type in c("line", "heatmap")) {
      p <- plot_seasonal_profile(
        data,
        type = type
      )

      expect_equal(
        nrow(p$data),
        2L * length(periods)
      )

      expect_no_error(ggplot2::ggplot_build(p))
    }
  }
})


test_that("intraday axes reflect the sampling interval", {
  data <- make_seasonal_plot_data(
    frequency = "time_of_day",
    periods = 0:287,
    interval_seconds = 300
  )

  p <- plot_seasonal_profile(data)

  x_scale <- p$scales$get_scales("x")

  expect_equal(
    x_scale$limits,
    c(0, 287)
  )

  expect_equal(
    x_scale$breaks,
    seq(0, 252, by = 36)
  )

  expect_equal(
    x_scale$labels,
    sprintf("%02d:00", seq(0, 21, by = 3))
  )
})


test_that("calendar plots map periods to the correct days and hours", {
  data <- make_seasonal_plot_data(
    frequency = "hour_of_week",
    periods = 0:167,
    interval_seconds = 3600
  )

  p <- plot_seasonal_profile(
    data,
    type = "calendar"
  )

  expect_equal(nrow(p$data), 336L)

  monday <- p$data |>
    dplyr::filter(period == 0)

  sunday <- p$data |>
    dplyr::filter(period == 167)

  expect_true(all(as.character(monday$day) == "Mon"))
  expect_true(all(monday$hour == 0))

  expect_true(all(as.character(sunday$day) == "Sun"))
  expect_true(all(sunday$hour == 23))

  built <- ggplot2::ggplot_build(p)

  expect_equal(nrow(built$layout$layout), 2L)
})


test_that("calendar plots require hour-of-week profiles", {
  expect_error(
    plot_seasonal_profile(
      make_seasonal_plot_data(),
      type = "calendar"
    ),
    "Calendar plots require an hour_of_week profile"
  )
})


test_that("keyword selection and heatmap ordering are preserved", {
  data <- make_seasonal_plot_data()

  p <- plot_seasonal_profile(
    data,
    keywords = c("BMW", "Audi"),
    type = "heatmap"
  )

  expect_equal(
    levels(p$data$keyword),
    c("Audi", "BMW")
  )

  selected <- plot_seasonal_profile(
    data,
    keywords = "BMW"
  )

  expect_equal(unique(selected$data$keyword), "BMW")
  expect_equal(nrow(selected$data), 12L)
})


test_that("line plots support faceting and custom colors", {
  p <- plot_seasonal_profile(
    make_seasonal_plot_data(),
    facet = TRUE,
    colors = c(
      BMW = "#2166AC",
      Audi = "#B2182B"
    )
  )

  built <- ggplot2::ggplot_build(p)

  expect_equal(nrow(built$layout$layout), 2L)

  expect_equal(
    dplyr::n_distinct(built$layout$layout$SCALE_Y),
    1L
  )
})


test_that("profile metadata generates appropriate labels", {
  data <- make_seasonal_plot_data(
    frequency = "hour_of_day",
    periods = 0:23,
    interval_seconds = 3600
  )

  data$n[1] <- 1L

  p <- plot_seasonal_profile(data)

  expect_equal(
    p$labels$title,
    "Intraday Seasonal Profile"
  )

  expect_match(p$labels$subtitle, "UTC")
  expect_match(p$labels$subtitle, "Median detrended")
  expect_match(p$labels$caption, "Observations per seasonal bin")
  expect_match(p$labels$caption, "no repeated observations")
})


test_that("incompatible profile metadata is rejected", {
  data <- make_seasonal_plot_data()

  mixed <- data
  mixed$method[1] <- "stl"

  expect_error(
    plot_seasonal_profile(mixed),
    "Plot one seasonal frequency and method"
  )

  mixed <- data
  mixed$timezone[1] <- "America/New_York"

  expect_error(
    plot_seasonal_profile(mixed),
    "Inconsistent profile metadata: timezone"
  )

  mixed <- data
  mixed$interval_seconds[1] <- 3600

  expect_error(
    plot_seasonal_profile(mixed),
    "Inconsistent profile metadata: interval_seconds"
  )
})


test_that("invalid seasonal plot inputs are rejected", {
  data <- make_seasonal_plot_data()

  expect_error(
    plot_seasonal_profile(list()),
    "data must be a data frame"
  )

  expect_error(
    plot_seasonal_profile(data[0, ]),
    "No observations to plot"
  )

  expect_error(
    plot_seasonal_profile(data, keywords = "unknown"),
    "Unknown keywords"
  )

  expect_error(
    plot_seasonal_profile(data, facet = NA),
    "facet must be TRUE or FALSE"
  )

  expect_error(
    plot_seasonal_profile(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per keyword per seasonal period"
  )

  expect_error(
    plot_seasonal_profile(
      data,
      type = "heatmap",
      color_limit = 0
    ),
    "color_limit must be a positive"
  )

  expect_error(
    plot_seasonal_profile(data, colors = "blue"),
    "Insufficient colors"
  )

  invalid <- data
  invalid$period[1] <- 13

  expect_error(
    plot_seasonal_profile(invalid),
    "Invalid seasonal periods"
  )

  invalid <- data
  invalid$period[1] <- 1.5

  expect_error(
    plot_seasonal_profile(invalid),
    "Invalid seasonal periods"
  )

  missing <- data
  missing$relative_effect <- NA_real_

  expect_error(
    plot_seasonal_profile(missing),
    "No finite seasonal effects"
  )
})


test_that("seasonal_profile output can be plotted directly", {
  t <- seq_len(156)

  data <- tibble::tibble(
    date = seq(
      as.Date("2022-01-02"),
      by = "week",
      length.out = length(t)
    ),
    keyword = "BMW",
    hits_calibrated = 50 + 0.1 * t + 5 * sin(2 * pi * t / 52)
  )

  decomposition <- decompose_trends(data)

  for (method in c("median", "stl")) {
    profile <- seasonal_profile(
      decomposition,
      method = method
    )

    p <- plot_seasonal_profile(profile)

    expect_equal(nrow(p$data), 53L)

    expect_no_error(ggplot2::ggplot_build(p))
  }
})
