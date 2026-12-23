plot_trend <- function(
  data,
  keywords = NULL,
  mode = c("overlay", "components"),
  percent = FALSE
) {
  mode <- match.arg(mode)

  if (!is.null(keywords)) {
    data <- data |>
      dplyr::filter(keyword %in% keywords)
  }

  if (mode == "overlay") {
    p <- ggplot2::ggplot(
      data,
      ggplot2::aes(date, trend, color = keyword)
    ) +
      ggplot2::geom_line(linewidth = 1)
  } else {
    p <- ggplot2::ggplot(
      data,
      ggplot2::aes(x = date)
    ) +
      ggplot2::geom_line(
        ggplot2::aes(
          y = observed,
          color = "Observed"
        ),
        alpha = 0.45,
        linewidth = 0.5
      ) +
      ggplot2::geom_line(
        ggplot2::aes(
          y = seasonally_adjusted,
          color = "Seasonally adjusted"
        ),
        linewidth = 0.5
      ) +
      ggplot2::geom_line(
        ggplot2::aes(
          y = trend,
          color = "Trend"
        ),
        linewidth = 1
      ) +
      ggplot2::scale_color_manual(
        values = c(
          "Observed" = "grey65",
          "Seasonally adjusted" = "#4682B4",
          "Trend" = "#B22222"
        ),
        breaks = c(
          "Observed",
          "Seasonally adjusted",
          "Trend"
        )
      ) +
      ggplot2::facet_wrap(
        ggplot2::vars(keyword)
      )
  }

  p <- p +
    ggplot2::labs(
      title = if (percent) {
        "Underlying Share of Search"
      } else {
        "Underlying Search Interest"
      },
      x = NULL,
      y = if (percent) {
        "Share of Search"
      } else {
        "Search Interest"
      },
      color = NULL
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "bottom",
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
