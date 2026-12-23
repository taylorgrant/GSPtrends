make_event_plot_result <- function() {
  dates <- seq(
    as.Date("2024-01-01"),
    by = "day",
    length.out = 30
  )

  data <- dplyr::bind_rows(
    tibble::tibble(
      date = dates,
      keyword = "BMW",
      hits_calibrated = c(
        rep(50, 10),
        75,
        100,
        75,
        rep(60, 17)
      )
    ),
    tibble::tibble(
      date = dates,
      keyword = "Audi",
      hits_calibrated = c(
        rep(30, 10),
        36,
        45,
        36,
        rep(33, 17)
      )
    )
  )

  event_analysis(
    data,
    event_start = "2024-01-11",
    event_end = "2024-01-13",
    pre_periods = 5,
    post_periods = 5,
    event_name = "Example Event",
    exclude_last = FALSE
  )
}


# Identify layers by geometry rather than position.

event_plot_layers <- function(p, geom) {
  which(vapply(
    p$layers,
    function(layer) inherits(layer$geom, geom),
    logical(1)
  ))
}


test_that("all event metrics build successfully", {
  event <- make_event_plot_result()

  for (metric in c("interest", "index", "lift")) {
    p <- plot_event(
      event,
      metric = metric
    )

    expect_s3_class(p, "ggplot")
    expect_equal(nrow(p$data), 26L)
    expect_equal(p$labels$title, "Example Event")

    expect_no_error(ggplot2::ggplot_build(p))
  }
})


test_that("event metrics preserve the intended transformations", {
  event <- make_event_plot_result()

  interest <- plot_event(event)
  index <- plot_event(event, metric = "index")
  lift <- plot_event(event, metric = "lift")

  expect_equal(
    interest$data$plot_value,
    interest$data$observed
  )

  expect_equal(
    index$data$plot_value,
    100 * (1 + index$data$relative_deviation)
  )

  expect_equal(
    lift$data$plot_value,
    lift$data$relative_deviation
  )

  peak <- index$data |>
    dplyr::filter(
      keyword == "BMW",
      date ==
        as.POSIXct(
          "2024-01-12",
          tz = "UTC"
        )
    )

  expect_equal(peak$plot_value, 200)
})


test_that("interest mode retains keyword-specific baselines", {
  p <- plot_event(make_event_plot_result())

  reference <- p$data |>
    dplyr::distinct(keyword, reference) |>
    dplyr::arrange(keyword)

  expect_equal(reference$keyword, c("Audi", "BMW"))
  expect_equal(reference$reference, c(30, 50))

  layer <- event_plot_layers(p, "GeomHline")

  expect_length(layer, 1L)

  built <- ggplot2::ggplot_build(p)

  expect_equal(
    sort(built$data[[layer]]$yintercept),
    c(30, 50)
  )
})


test_that("relative metrics use a single reference line", {
  event <- make_event_plot_result()

  references <- c(
    index = 100,
    lift = 0
  )

  for (metric in names(references)) {
    p <- plot_event(
      event,
      metric = metric
    )

    layer <- event_plot_layers(p, "GeomHline")

    expect_length(layer, 1L)

    built <- ggplot2::ggplot_build(p)

    expect_equal(
      nrow(built$data[[layer]]),
      1L
    )

    expect_equal(
      built$data[[layer]]$yintercept,
      references[[metric]]
    )
  }
})


test_that("event shading includes the full final event period", {
  event <- make_event_plot_result()

  p <- plot_event(event)

  built <- ggplot2::ggplot_build(p)

  layers <- event_plot_layers(p, "GeomRect")

  expect_length(layers, 2L)

  event_rect <- built$data[[layers[2L]]]

  expect_equal(
    event_rect$xmin,
    as.numeric(as.POSIXct(
      "2024-01-11",
      tz = "UTC"
    ))
  )

  expect_equal(
    event_rect$xmax,
    as.numeric(as.POSIXct(
      "2024-01-14",
      tz = "UTC"
    ))
  )

  post_rect <- built$data[[layers[1L]]]

  expect_equal(
    post_rect$xmin,
    event_rect$xmax
  )

  expect_equal(
    post_rect$xmax,
    as.numeric(as.POSIXct(
      "2024-01-19",
      tz = "UTC"
    ))
  )
})


test_that("post-event shading can be disabled", {
  p <- plot_event(
    make_event_plot_result(),
    shade_post = FALSE
  )

  expect_length(
    event_plot_layers(p, "GeomRect"),
    1L
  )

  expect_false(
    grepl("Grey shading", p$labels$caption)
  )
})


test_that("peak markers use the event summary", {
  event <- make_event_plot_result()

  for (metric in c("interest", "index", "lift")) {
    p <- plot_event(
      event,
      metric = metric,
      show_peak = TRUE
    )

    layer <- event_plot_layers(p, "GeomPoint")

    expect_length(layer, 1L)

    peaks <- p$layers[[layer]]$data

    expect_equal(nrow(peaks), 2L)

    expect_true(
      all(
        peaks$peak_date ==
          as.POSIXct(
            "2024-01-12",
            tz = "UTC"
          )
      )
    )

    bmw <- peaks |>
      dplyr::filter(keyword == "BMW")

    expected <- switch(
      metric,
      interest = 100,
      index = 200,
      lift = 1
    )

    expect_equal(bmw$plot_value, expected)
  }
})


test_that("missing peak dates do not produce empty point layers", {
  event <- make_event_plot_result()

  event$summary$peak_date[] <- NA

  p <- plot_event(
    event,
    show_peak = TRUE
  )

  expect_length(
    event_plot_layers(p, "GeomPoint"),
    0L
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("non-finite peak values are not plotted", {
  event <- make_event_plot_result()

  peak_date <- event$summary$peak_date[
    event$summary$keyword == "BMW"
  ]

  affected <- event$data$keyword == "BMW" &
    event$data$date == peak_date

  event$data$relative_deviation[affected] <- NA_real_

  p <- plot_event(
    event,
    metric = "lift",
    show_peak = TRUE
  )

  layer <- event_plot_layers(p, "GeomPoint")

  expect_length(layer, 1L)

  expect_equal(
    p$layers[[layer]]$data$keyword,
    "Audi"
  )
})


test_that("keyword selection restricts lines and peak markers", {
  p <- plot_event(
    make_event_plot_result(),
    keywords = "BMW",
    show_peak = TRUE
  )

  expect_equal(unique(p$data$keyword), "BMW")
  expect_equal(nrow(p$data), 13L)

  layer <- event_plot_layers(p, "GeomPoint")

  expect_equal(
    p$layers[[layer]]$data$keyword,
    "BMW"
  )
})


test_that("facet scales follow the requested configuration", {
  event <- make_event_plot_result()

  fixed <- plot_event(
    event,
    facet = TRUE
  )

  free <- plot_event(
    event,
    facet = TRUE,
    free_y = TRUE
  )

  fixed_layout <- ggplot2::ggplot_build(
    fixed
  )$layout$layout

  free_layout <- ggplot2::ggplot_build(
    free
  )$layout$layout

  expect_equal(nrow(fixed_layout), 2L)
  expect_equal(nrow(free_layout), 2L)

  expect_equal(
    dplyr::n_distinct(fixed_layout$SCALE_Y),
    1L
  )

  expect_equal(
    dplyr::n_distinct(free_layout$SCALE_Y),
    2L
  )
})


test_that("custom plot labels and colors are supported", {
  p <- plot_event(
    make_event_plot_result(),
    title = "Campaign Launch",
    subtitle = "Custom subtitle",
    y_label = "Interest",
    colors = c(
      BMW = "#2166AC",
      Audi = "#B2182B"
    ),
    linewidth = 1.2
  )

  expect_equal(p$labels$title, "Campaign Launch")
  expect_equal(p$labels$subtitle, "Custom subtitle")
  expect_equal(p$labels$y, "Interest")

  layer <- event_plot_layers(p, "GeomLine")

  expect_equal(
    p$layers[[layer]]$aes_params$linewidth,
    1.2
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("non-finite metric values become missing", {
  event <- make_event_plot_result()

  event$data$relative_deviation[1] <- Inf

  p <- plot_event(
    event,
    metric = "lift"
  )

  expect_equal(
    sum(is.na(p$data$plot_value)),
    1L
  )

  expect_false(
    any(is.infinite(p$data$plot_value))
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("availability checks depend on the selected metric", {
  event <- make_event_plot_result()

  event$data$relative_deviation <- NA_real_

  expect_no_error(
    ggplot2::ggplot_build(
      plot_event(event)
    )
  )

  expect_error(
    plot_event(event, metric = "lift"),
    "No finite values available"
  )
})


test_that("monthly shading uses calendar month boundaries", {
  data <- tibble::tibble(
    date = seq(
      as.Date("2023-01-01"),
      by = "month",
      length.out = 24
    ),
    keyword = "BMW",
    hits_calibrated = seq(50, 73)
  )

  event <- event_analysis(
    data,
    event_start = "2024-02-01",
    event_end = "2024-02-29",
    pre_periods = 3,
    post_periods = 3,
    exclude_last = FALSE
  )

  p <- plot_event(event)

  layers <- event_plot_layers(p, "GeomRect")

  built <- ggplot2::ggplot_build(p)

  event_rect <- built$data[[layers[2L]]]

  expect_equal(
    event_rect$xmin,
    as.numeric(as.POSIXct(
      "2024-02-01",
      tz = "UTC"
    ))
  )

  expect_equal(
    event_rect$xmax,
    as.numeric(as.POSIXct(
      "2024-03-01",
      tz = "UTC"
    ))
  )
})


test_that("intraday event plots support different intervals", {
  for (interval in c(30, 300, 3600)) {
    timestamps <- seq(
      as.POSIXct("2024-01-01", tz = "UTC"),
      by = interval,
      length.out = 60
    )

    data <- tibble::tibble(
      date = timestamps,
      keyword = "BMW",
      hits_calibrated = 50 + seq_along(timestamps)
    )

    event <- event_analysis(
      data,
      event_start = timestamps[25],
      event_end = timestamps[30],
      pre_periods = 10,
      post_periods = 10,
      exclude_last = FALSE
    )

    p <- plot_event(event)

    expect_equal(nrow(p$data), 26L)
    expect_equal(p$labels$x, "Time (UTC)")

    expect_s3_class(p$data$date, "POSIXct")

    expect_no_error(ggplot2::ggplot_build(p))
  }
})


test_that("invalid event plot inputs are rejected", {
  event <- make_event_plot_result()

  expect_error(
    plot_event(list()),
    "output of event_analysis"
  )

  expect_error(
    plot_event(event, keywords = "unknown"),
    "Unknown keywords"
  )

  expect_error(
    plot_event(event, facet = NA),
    "facet must be TRUE or FALSE"
  )

  expect_error(
    plot_event(event, linewidth = 0),
    "linewidth must be a positive"
  )

  expect_error(
    plot_event(event, colors = "blue"),
    "Insufficient colors"
  )

  invalid <- event
  invalid$config$frequency <- "unknown"

  expect_error(
    plot_event(invalid),
    "Invalid frequency"
  )

  invalid <- event
  invalid$config$interval_seconds <- 0

  expect_error(
    plot_event(invalid),
    "Invalid observation interval"
  )

  invalid <- event
  invalid$data <- dplyr::bind_rows(
    invalid$data,
    invalid$data[1, ]
  )

  expect_error(
    plot_event(invalid),
    "one observation per keyword per timestamp"
  )

  invalid <- event
  invalid$data$baseline_mean[1] <- 999

  expect_error(
    plot_event(invalid),
    "constant pre-event baseline"
  )

  invalid <- event
  invalid$config$timezone <- "unknown"

  expect_error(
    plot_event(invalid),
    "Invalid timezone"
  )
})
