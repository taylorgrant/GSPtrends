make_interest_plot_data <- function() {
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
      hits_calibrated = 60 + 5 * sin(t / 4)
    ),
    tibble::tibble(
      date = dates,
      keyword = "Audi",
      hits_calibrated = 35 + 3 * cos(t / 4)
    )
  )
}


test_that("interest plots build successfully", {
  p <- plot_interest(make_interest_plot_data())

  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), 104L)
  expect_length(p$layers, 1L)

  expect_equal(
    p$labels$title,
    "Search Interest Over Time"
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("keyword selection and custom colors work", {
  p <- plot_interest(
    make_interest_plot_data(),
    keywords = "BMW",
    colors = c(BMW = "#2166AC")
  )

  expect_equal(unique(p$data$keyword), "BMW")
  expect_equal(nrow(p$data), 52L)

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("faceting supports fixed and free y scales", {
  data <- make_interest_plot_data()

  fixed <- plot_interest(data, facet = TRUE)

  free <- plot_interest(
    data,
    facet = TRUE,
    free_y = TRUE
  )

  expect_false(fixed$facet$params$free$y)
  expect_true(free$facet$params$free$y)

  expect_equal(
    nrow(ggplot2::ggplot_build(free)$layout$layout),
    2L
  )
})


test_that("transformed interest receives appropriate reference lines", {
  data <- make_interest_plot_data()

  for (method in c("zscore", "robust_zscore", "index")) {
    transformed <- transform_interest(
      data,
      method = method
    )

    p <- plot_interest(
      transformed,
      value = "hits_transformed"
    )

    built <- ggplot2::ggplot_build(p)

    reference <- if (method == "index") 100 else 0

    expect_length(p$layers, 2L)

    expect_equal(
      unique(built$data[[1L]]$yintercept),
      reference
    )
  }
})


test_that("smoothed interest uses current smoothing metadata", {
  data <- make_interest_plot_data()

  smoothed <- smooth_interest(
    data,
    window = 4
  )

  p <- plot_interest(
    smoothed,
    value = "hits_smoothed",
    show_observed = TRUE
  )

  expect_length(p$layers, 2L)

  expect_match(
    p$labels$subtitle,
    "4-week"
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("smoothed transformed interest retains its reference line", {
  data <- make_interest_plot_data() |>
    transform_interest(method = "index") |>
    smooth_interest(
      value = "hits_transformed",
      window = 4
    )

  p <- plot_interest(
    data,
    value = "hits_smoothed",
    show_observed = TRUE
  )

  built <- ggplot2::ggplot_build(p)

  expect_length(p$layers, 3L)

  expect_equal(
    unique(built$data[[1L]]$yintercept),
    100
  )

  expect_equal(
    p$labels$y,
    "Search interest index"
  )

  expect_match(
    p$labels$subtitle,
    "Indexed to baseline"
  )
})


test_that("custom labels override automatic labels", {
  p <- plot_interest(
    make_interest_plot_data(),
    title = "Custom title",
    subtitle = "Custom subtitle",
    y_label = "Custom axis"
  )

  expect_equal(p$labels$title, "Custom title")
  expect_equal(p$labels$subtitle, "Custom subtitle")
  expect_equal(p$labels$y, "Custom axis")
})


test_that("non-finite observations are treated as missing", {
  data <- make_interest_plot_data()

  data$hits_calibrated[10] <- NA_real_
  data$hits_calibrated[20] <- Inf

  p <- plot_interest(data)

  expect_equal(nrow(p$data), nrow(data))
  expect_equal(sum(is.na(p$data$plot_value)), 2L)
  expect_false(any(is.infinite(p$data$plot_value)))

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("input ordering and grouping do not affect plot data", {
  data <- make_interest_plot_data()

  reversed <- data[rev(seq_len(nrow(data))), ] |>
    dplyr::group_by(keyword)

  expect_equal(
    plot_interest(reversed)$data,
    plot_interest(data)$data
  )
})


test_that("invalid plot inputs are rejected", {
  data <- make_interest_plot_data()

  expect_error(
    plot_interest(list()),
    "data must be a data frame"
  )

  expect_error(
    plot_interest(data[0, ]),
    "No observations to plot"
  )

  expect_error(
    plot_interest(data, value = "unknown"),
    "Missing required columns"
  )

  expect_error(
    plot_interest(data, keywords = "unknown"),
    "Unknown keywords"
  )

  expect_error(
    plot_interest(data, facet = NA),
    "facet must be TRUE or FALSE"
  )

  expect_error(
    plot_interest(data, linewidth = 0),
    "linewidth must be a positive"
  )

  expect_error(
    plot_interest(data, colors = "blue"),
    "Insufficient colors"
  )

  expect_error(
    plot_interest(data, colors = c(BMW = "blue")),
    "Named colors must cover"
  )

  expect_error(
    plot_interest(dplyr::bind_rows(data, data[1, ])),
    "one observation per keyword per timestamp"
  )

  data$hits_calibrated <- NA_real_

  expect_error(
    plot_interest(data),
    "No finite observations to plot"
  )
})
