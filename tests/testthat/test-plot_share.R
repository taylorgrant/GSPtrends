make_share_plot_data <- function() {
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
    ),
    tibble::tibble(
      date = dates,
      keyword = "Lexus",
      hits_calibrated = 40 + 4 * sin(t / 6)
    )
  ) |>
    calculate_share()
}


test_that("area and line share plots build successfully", {
  data <- make_share_plot_data()

  area <- plot_share(data)
  line <- plot_share(data, type = "line")

  expect_s3_class(area, "ggplot")
  expect_s3_class(line, "ggplot")

  expect_equal(nrow(area$data), nrow(data))
  expect_equal(nrow(line$data), nrow(data))

  expect_no_error(ggplot2::ggplot_build(area))
  expect_no_error(ggplot2::ggplot_build(line))
})


test_that("keyword selection preserves the original denominator", {
  data <- make_share_plot_data()

  p <- plot_share(
    data,
    keywords = c("BMW", "Audi")
  )

  expected <- data |>
    dplyr::filter(keyword %in% c("BMW", "Audi")) |>
    dplyr::group_by(date) |>
    dplyr::summarise(
      total = sum(share),
      .groups = "drop"
    )

  actual <- p$data |>
    dplyr::group_by(date) |>
    dplyr::summarise(
      total = sum(plot_value),
      .groups = "drop"
    )

  expect_equal(actual, expected)
  expect_true(all(actual$total < 1))

  built <- ggplot2::ggplot_build(p)

  expect_equal(
    max(built$data[[1L]]$ymax),
    max(expected$total)
  )
})


test_that("keyword ordering controls factor levels", {
  data <- make_share_plot_data()

  by_share <- plot_share(data, order = "share")

  alphabetical <- plot_share(
    data,
    order = "alphabetical"
  )

  expect_equal(
    levels(by_share$data$keyword),
    c("BMW", "Lexus", "Audi")
  )

  expect_equal(
    levels(alphabetical$data$keyword),
    c("Audi", "BMW", "Lexus")
  )
})


test_that("area plots stack the largest share at the bottom", {
  p <- plot_share(
    make_share_plot_data(),
    colors = c(
      BMW = "#2166AC",
      Lexus = "#B2182B",
      Audi = "#4D9221"
    )
  )

  built <- ggplot2::ggplot_build(p)$data[[1L]]

  bottom <- built[built$fill == "#2166AC", ]

  expect_gt(nrow(bottom), 0L)
  expect_true(all(abs(bottom$ymin) < 1e-10))
})


test_that("missing observations split area segments", {
  data <- make_share_plot_data()

  missing_date <- sort(unique(data$date))[20]

  data <- data |>
    dplyr::filter(
      !(keyword == "BMW" & date == missing_date)
    )

  p <- plot_share(data)

  expect_false(missing_date %in% p$data$date)

  expect_equal(
    dplyr::n_distinct(p$data$segment),
    2L
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("line plots retain available competitor observations", {
  data <- make_share_plot_data()

  missing_date <- sort(unique(data$date))[20]

  data <- data |>
    dplyr::filter(
      !(keyword == "BMW" & date == missing_date)
    )

  p <- plot_share(data, type = "line")

  rows <- p$data |>
    dplyr::filter(date == missing_date)

  expect_equal(nrow(rows), 3L)

  expect_true(
    is.na(rows$plot_value[rows$keyword == "BMW"])
  )

  expect_true(
    all(is.finite(
      rows$plot_value[rows$keyword != "BMW"]
    ))
  )
})


test_that("area plots exclude invalid share compositions", {
  data <- make_share_plot_data()

  invalid_date <- sort(unique(data$date))[20]

  data <- data |>
    dplyr::mutate(
      share = dplyr::if_else(
        date == invalid_date,
        0.5,
        share
      )
    )

  p <- plot_share(data)

  expect_false(invalid_date %in% p$data$date)

  expect_equal(
    dplyr::n_distinct(p$data$segment),
    2L
  )
})


test_that("isolated valid timestamps are omitted from area plots", {
  data <- make_share_plot_data()

  dates <- sort(unique(data$date))

  data <- data |>
    dplyr::mutate(
      share = dplyr::if_else(
        date %in% dates[c(19, 21)],
        NA_real_,
        share
      )
    )

  p <- plot_share(data)

  expect_false(
    dates[20] %in% p$data$date
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("smoothed share supports observed overlays", {
  data <- make_share_plot_data() |>
    smooth_interest(
      value = "share",
      window = 4
    )

  p <- plot_share(
    data,
    value = "hits_smoothed",
    type = "line",
    show_observed = TRUE
  )

  expect_length(p$layers, 2L)

  expect_match(
    p$labels$subtitle,
    "4-week"
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("smoothed complete shares preserve their composition", {
  data <- make_share_plot_data() |>
    smooth_interest(
      value = "share",
      window = 4
    )

  p <- plot_share(
    data,
    value = "hits_smoothed"
  )

  totals <- p$data |>
    dplyr::group_by(date) |>
    dplyr::summarise(
      total = sum(plot_value),
      .groups = "drop"
    )

  expect_lt(
    max(abs(totals$total - 1)),
    1e-10
  )

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("faceted line plots support independent y scales", {
  p <- plot_share(
    make_share_plot_data(),
    type = "line",
    facet = TRUE,
    free_y = TRUE
  )

  expect_true(p$facet$params$free$y)

  expect_equal(
    nrow(ggplot2::ggplot_build(p)$layout$layout),
    3L
  )
})


test_that("custom labels and colors are supported", {
  p <- plot_share(
    make_share_plot_data(),
    colors = c(
      BMW = "#2166AC",
      Audi = "#4D9221",
      Lexus = "#B2182B"
    ),
    title = "Custom title",
    subtitle = "Custom subtitle"
  )

  expect_equal(p$labels$title, "Custom title")
  expect_equal(p$labels$subtitle, "Custom subtitle")

  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("invalid share plot inputs are rejected", {
  data <- make_share_plot_data()

  expect_error(
    plot_share(list()),
    "data must be a data frame"
  )

  expect_error(
    plot_share(data[0, ]),
    "No observations to plot"
  )

  expect_error(
    plot_share(data, value = "unknown"),
    "Missing required columns"
  )

  expect_error(
    plot_share(data, keywords = "unknown"),
    "Unknown keywords"
  )

  expect_error(
    plot_share(data, facet = TRUE),
    "Faceting is only supported"
  )

  expect_error(
    plot_share(data, linewidth = 0),
    "linewidth must be a positive"
  )

  expect_error(
    plot_share(data, colors = "blue"),
    "Insufficient colors"
  )

  expect_error(
    plot_share(data, colors = c(BMW = "blue")),
    "Named colors must cover"
  )

  expect_error(
    plot_share(dplyr::bind_rows(data, data[1, ])),
    "one observation per keyword per timestamp"
  )

  invalid <- data
  invalid$share[1] <- 1.5

  expect_error(
    plot_share(invalid),
    "Share values must be between"
  )

  missing <- data
  missing$share <- NA_real_

  expect_error(
    plot_share(missing),
    "No finite observations to plot"
  )

  invalid_composition <- data
  invalid_composition$share <- 0.5

  expect_error(
    plot_share(invalid_composition),
    "No contiguous valid share observations"
  )
})
