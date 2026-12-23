make_summary_plot_data <- function() {
  tibble::tibble(
    keyword = c("BMW", "Audi", "Lexus", "Acura"),
    yoy_change_13 = c(0.12, -0.04, 0.08, -0.02),
    share_yoy_13 = c(0.02, -0.015, 0.005, -0.01),
    recent_share_13 = c(0.40, 0.23, 0.25, 0.12),
    recent_index_13 = c(112, 96, 108, 98),
    mean_interest = c(68, 35, 40, 20),
    competitive_beta = c(0.8, 1.2, 0.9, 0.6),
    r_squared = c(0.65, 0.72, 0.58, 0.42),
    period_label = "2025 Q4"
  )
}


test_that("summary bubble plots build successfully", {
  p <- plot_summary(make_summary_plot_data())

  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), 4L)
  expect_length(p$layers, 4L)

  expect_equal(
    p$labels$x,
    "13-Period YoY interest growth"
  )

  expect_equal(
    p$labels$y,
    "13-Period YoY share change"
  )

  expect_equal(
    p$labels$size,
    "13-Period Share of search"
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("percentage and percentage-point formatting differ", {
  p <- plot_summary(make_summary_plot_data())

  x_formatter <- p$scales$get_scales("x")$labels
  y_formatter <- p$scales$get_scales("y")$labels
  size_formatter <- p$scales$get_scales("size")$labels

  expect_equal(x_formatter(0.10), "10.0%")
  expect_equal(y_formatter(0.10), "10.0 pp")
  expect_equal(size_formatter(0.25), "25.0%")
})


test_that("default reference lines reflect metric definitions", {
  p <- plot_summary(make_summary_plot_data())

  built <- ggplot2::ggplot_build(p)

  expect_equal(
    unique(built$data[[1L]]$xintercept),
    0
  )

  expect_equal(
    unique(built$data[[2L]]$yintercept),
    0
  )
})


test_that("index metrics receive a reference value of 100", {
  p <- plot_summary(
    make_summary_plot_data(),
    x = "recent_index_13",
    y = "mean_interest",
    size = NULL
  )

  built <- ggplot2::ggplot_build(p)

  expect_equal(
    unique(built$data[[1L]]$xintercept),
    100
  )

  expect_length(p$layers, 3L)
})


test_that("custom reference lines override automatic values", {
  p <- plot_summary(
    make_summary_plot_data(),
    x_reference = 0.05,
    y_reference = 0.01
  )

  built <- ggplot2::ggplot_build(p)

  expect_equal(
    unique(built$data[[1L]]$xintercept),
    0.05
  )

  expect_equal(
    unique(built$data[[2L]]$yintercept),
    0.01
  )
})


test_that("fixed-size points and disabled labels are supported", {
  p <- plot_summary(
    make_summary_plot_data(),
    size = NULL,
    labels = FALSE,
    show_reference = FALSE
  )

  expect_length(p$layers, 1L)

  built <- ggplot2::ggplot_build(p)

  expect_equal(
    unique(built$data[[1L]]$size),
    4
  )
})


test_that("bubble area is proportional to the size metric", {
  p <- plot_summary(
    make_summary_plot_data(),
    labels = FALSE,
    show_reference = FALSE
  )

  built <- ggplot2::ggplot_build(p)

  point_sizes <- built$data[[1L]]$size

  shares <- p$data$recent_share_13

  expect_equal(
    point_sizes^2 / max(point_sizes^2),
    shares / max(shares),
    tolerance = 1e-8
  )
})


test_that("zero size values produce zero-area bubbles", {
  data <- make_summary_plot_data()

  data$recent_share_13[1] <- 0

  p <- plot_summary(
    data,
    labels = FALSE,
    show_reference = FALSE
  )

  built <- ggplot2::ggplot_build(p)

  expect_equal(
    built$data[[1L]]$size[
      p$data$recent_share_13 == 0
    ],
    0
  )
})


test_that("non-finite metrics exclude affected keywords", {
  data <- make_summary_plot_data()

  data$yoy_change_13[1] <- NA_real_
  data$share_yoy_13[2] <- Inf
  data$recent_share_13[3] <- NaN

  p <- plot_summary(data)

  expect_equal(nrow(p$data), 1L)
  expect_equal(p$data$keyword, "Acura")

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("unused size metrics do not affect fixed-size plots", {
  data <- make_summary_plot_data()

  data$recent_share_13 <- NA_real_

  p <- plot_summary(
    data,
    size = NULL
  )

  expect_equal(nrow(p$data), 4L)
})


test_that("keyword selection and named colors are supported", {
  p <- plot_summary(
    make_summary_plot_data(),
    keywords = c("BMW", "Audi"),
    colors = c(
      BMW = "#2166AC",
      Audi = "#B2182B"
    )
  )

  expect_equal(
    p$data$keyword,
    c("Audi", "BMW")
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("period and bubble metadata generate subtitles", {
  p <- plot_summary(make_summary_plot_data())

  expect_match(p$labels$subtitle, "2025 Q4")

  expect_match(
    p$labels$subtitle,
    "Bubble area: 13-Period Share of search"
  )
})


test_that("custom labels override automatic labels", {
  p <- plot_summary(
    make_summary_plot_data(),
    x_label = "Custom x",
    y_label = "Custom y",
    size_label = "Custom size",
    title = "Custom title",
    subtitle = "Custom subtitle"
  )

  expect_equal(p$labels$x, "Custom x")
  expect_equal(p$labels$y, "Custom y")
  expect_equal(p$labels$size, "Custom size")
  expect_equal(p$labels$title, "Custom title")
  expect_equal(p$labels$subtitle, "Custom subtitle")
})


test_that("unrecognized metrics receive generic formatting", {
  data <- make_summary_plot_data() |>
    dplyr::mutate(
      custom_metric = c(1, 2, 3, 4)
    )

  p <- plot_summary(
    data,
    x = "custom_metric",
    y = "mean_interest",
    size = NULL
  )

  expect_equal(
    p$labels$x,
    "Custom Metric"
  )

  # No automatic reference lines
  expect_length(p$layers, 2L)

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("competitive model metrics are formatted correctly", {
  p <- plot_summary(
    make_summary_plot_data(),
    x = "competitive_beta",
    y = "r_squared",
    size = "mean_interest"
  )

  x_formatter <- p$scales$get_scales("x")$labels
  y_formatter <- p$scales$get_scales("y")$labels

  expect_equal(x_formatter(0.8), "0.80")
  expect_equal(y_formatter(0.65), "65.0%")

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("input ordering and grouping do not affect plot data", {
  data <- make_summary_plot_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(keyword)

  expect_equal(
    plot_summary(reversed)$data,
    plot_summary(data)$data
  )
})


test_that("invalid summary plot inputs are rejected", {
  data <- make_summary_plot_data()

  expect_error(
    plot_summary(list()),
    "data must be a data frame"
  )

  expect_error(
    plot_summary(data, x = NULL),
    "x and y must be single column names"
  )

  expect_error(
    plot_summary(data, x = "unknown"),
    "Missing required columns"
  )

  expect_error(
    plot_summary(data, keywords = "unknown"),
    "Unknown keywords"
  )

  expect_error(
    plot_summary(dplyr::bind_rows(data, data[1, ])),
    "one row per keyword"
  )

  expect_error(
    plot_summary(data, alpha = 1.5),
    "alpha must be between"
  )

  expect_error(
    plot_summary(data, max_size = 0),
    "max_size must be a positive"
  )

  expect_error(
    plot_summary(data, labels = NA),
    "labels must be TRUE or FALSE"
  )

  expect_error(
    plot_summary(data, x_reference = Inf),
    "x_reference must be NULL or a finite number"
  )

  expect_error(
    plot_summary(data, colors = "blue"),
    "Insufficient colors"
  )

  expect_error(
    plot_summary(data, colors = c(BMW = "blue")),
    "Named colors must cover"
  )

  negative <- data
  negative$recent_share_13[1] <- -0.1

  expect_error(
    plot_summary(negative),
    "Size values cannot be negative"
  )

  missing <- data
  missing$yoy_change_13 <- NA_real_

  expect_error(
    plot_summary(missing),
    "No finite observations to plot"
  )
})
