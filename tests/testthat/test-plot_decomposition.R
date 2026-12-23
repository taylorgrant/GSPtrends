make_decomposition_plot_data <- function() {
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
      observed = trend + seasonal + remainder
    )
}


test_that("decomposition plots build successfully", {
  data <- make_decomposition_plot_data()

  p <- plot_decomposition(data)

  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), 4L * nrow(data))
  expect_length(p$layers, 1L)

  expect_equal(
    p$labels$title,
    "Search Interest Decomposition"
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("components appear in the intended order", {
  p <- plot_decomposition(
    make_decomposition_plot_data()
  )

  expect_equal(
    levels(p$data$component),
    c(
      "Observed",
      "Trend",
      "Seasonal",
      "Remainder"
    )
  )
})


test_that("component scales are shared across keywords", {
  p <- plot_decomposition(
    make_decomposition_plot_data()
  )

  layout <- ggplot2::ggplot_build(p)$layout$layout

  expect_equal(nrow(layout), 8L)

  expect_equal(
    dplyr::n_distinct(layout$SCALE_Y),
    4L
  )

  expect_equal(
    dplyr::n_distinct(layout$SCALE_X),
    1L
  )

  scales_by_component <- layout |>
    dplyr::group_by(component) |>
    dplyr::summarise(
      n_scales = dplyr::n_distinct(SCALE_Y),
      .groups = "drop"
    )

  expect_true(
    all(scales_by_component$n_scales == 1L)
  )
})


test_that("keyword selection controls displayed panels", {
  p <- plot_decomposition(
    make_decomposition_plot_data(),
    keywords = "BMW"
  )

  expect_equal(
    unique(p$data$keyword),
    "BMW"
  )

  expect_equal(
    nrow(ggplot2::ggplot_build(p)$layout$layout),
    4L
  )
})


test_that("component values are preserved", {
  data <- make_decomposition_plot_data()

  p <- plot_decomposition(data)

  for (component in c(
    "observed",
    "trend",
    "seasonal",
    "remainder"
  )) {
    expected <- data |>
      dplyr::arrange(keyword, date) |>
      dplyr::pull(dplyr::all_of(component))

    actual <- p$data |>
      dplyr::filter(
        as.character(.data$component) == tools::toTitleCase(.env$component)
      ) |>
      dplyr::arrange(keyword, date) |>
      dplyr::pull(value)

    expect_equal(actual, expected)
  }
})


test_that("percentage formatting does not transform values", {
  data <- make_decomposition_plot_data() |>
    dplyr::mutate(
      dplyr::across(
        c(observed, trend, seasonal, remainder),
        ~ .x / 100
      )
    )

  regular <- plot_decomposition(data)

  percent <- plot_decomposition(
    data,
    percent = TRUE
  )

  expect_equal(
    percent$data,
    regular$data
  )

  formatter <- percent$scales$get_scales("y")$labels

  expect_equal(
    formatter(0.25),
    "25%"
  )

  expect_no_error(ggplot2::ggplot_build(percent))
})


test_that("non-finite component values become missing", {
  data <- make_decomposition_plot_data()

  data$trend[10] <- Inf
  data$seasonal[20] <- NA_real_
  data$remainder[30] <- NaN

  p <- plot_decomposition(data)

  expect_equal(
    nrow(p$data),
    4L * nrow(data)
  )

  expect_equal(
    sum(is.na(p$data$value)),
    3L
  )

  expect_false(
    any(is.infinite(p$data$value))
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("intraday timestamps are supported", {
  data <- make_decomposition_plot_data()

  dates <- sort(unique(data$date))

  timestamps <- seq(
    as.POSIXct("2025-01-01", tz = "UTC"),
    by = "hour",
    length.out = length(dates)
  )

  data$date <- timestamps[
    match(data$date, dates)
  ]

  p <- plot_decomposition(data)

  expect_s3_class(p$data$date, "POSIXct")

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("input ordering and grouping do not affect plot data", {
  data <- make_decomposition_plot_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(keyword)

  expect_equal(
    plot_decomposition(reversed)$data,
    plot_decomposition(data)$data
  )
})


test_that("invalid decomposition plot inputs are rejected", {
  data <- make_decomposition_plot_data()

  expect_error(
    plot_decomposition(list()),
    "data must be a data frame"
  )

  expect_error(
    plot_decomposition(data[0, ]),
    "No observations to plot"
  )

  expect_error(
    plot_decomposition(
      dplyr::select(data, -trend)
    ),
    "Missing required columns"
  )

  expect_error(
    plot_decomposition(
      data,
      keywords = "unknown"
    ),
    "Unknown keywords"
  )

  expect_error(
    plot_decomposition(
      data,
      percent = NA
    ),
    "percent must be TRUE or FALSE"
  )

  expect_error(
    plot_decomposition(
      dplyr::bind_rows(data, data[1, ])
    ),
    "one observation per keyword per timestamp"
  )

  invalid <- data
  invalid$trend <- as.character(invalid$trend)

  expect_error(
    plot_decomposition(invalid),
    "Decomposition components must be numeric"
  )

  missing <- data |>
    dplyr::mutate(
      dplyr::across(
        c(observed, trend, seasonal, remainder),
        ~NA_real_
      )
    )

  expect_error(
    plot_decomposition(missing),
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
    hits_calibrated = 50 + 0.1 * t + 5 * sin(2 * pi * t / 52)
  )

  decomposition <- decompose_trends(data)

  p <- plot_decomposition(decomposition)

  expect_equal(
    nrow(p$data),
    4L * nrow(decomposition)
  )

  expect_no_error(ggplot2::ggplot_build(p))
})
