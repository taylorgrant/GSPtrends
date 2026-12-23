plot_decomposition <- function(
  data,
  keywords = NULL,
  percent = FALSE
) {
  if (!is.null(keywords)) {
    data <- data |>
      dplyr::filter(keyword %in% keywords)
  }

  plot_data <- data |>
    dplyr::select(
      date,
      keyword,
      observed,
      trend,
      seasonal,
      remainder
    ) |>
    tidyr::pivot_longer(
      cols = c(observed, trend, seasonal, remainder),
      names_to = "component",
      values_to = "value"
    ) |>
    dplyr::mutate(
      component = factor(
        component,
        levels = c(
          "observed",
          "trend",
          "seasonal",
          "remainder"
        ),
        labels = c(
          "Observed",
          "Trend",
          "Seasonal",
          "Remainder"
        )
      )
    )

  p <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(date, value)
  ) +
    ggplot2::geom_line(linewidth = 0.5) +
    ggplot2::facet_grid(
      component ~ keyword,
      scales = "free_y"
    ) +
    ggplot2::labs(
      title = "Search Interest Decomposition",
      x = NULL,
      y = NULL
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank()
    )

  if (percent) {
    p <- p +
      ggplot2::scale_y_continuous(
        labels = scales::label_percent()
      )
  }

  p
}
