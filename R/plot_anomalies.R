plot_anomalies <- function(
  data,
  keywords = NULL,
  direction = c("both", "positive", "negative"),
  percent = FALSE
) {
  direction <- match.arg(direction)

  # VALIDATE INPUTS ----------------------------------------------------

  required_cols <- c(
    "date",
    "keyword",
    "observed",
    "expected",
    "anomaly",
    "anomaly_direction",
    "relative_deviation"
  )

  if (!all(required_cols %in% names(data))) {
    stop(
      "Missing required columns: ",
      paste(setdiff(required_cols, names(data)), collapse = ", "),
      call. = FALSE
    )
  }

  if (anyNA(data$date) || anyNA(data$keyword)) {
    stop("Dates and keywords cannot be missing.", call. = FALSE)
  }

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per timestamp.",
      call. = FALSE
    )
  }

  # PREPARE PLOT DATA --------------------------------------------------

  plot_data <- data |>
    dplyr::ungroup()

  if (!is.null(keywords)) {
    plot_data <- plot_data |>
      dplyr::filter(keyword %in% keywords)
  }

  if (nrow(plot_data) == 0L) {
    stop("No observations to plot.", call. = FALSE)
  }

  plot_data <- plot_data |>
    dplyr::arrange(keyword, date)

  # IDENTIFY ANOMALY POINTS --------------------------------------------

  anomaly_data <- plot_data |>
    dplyr::filter(
      anomaly,
      anomaly_direction %in% c("positive", "negative")
    )

  if (direction != "both") {
    anomaly_data <- anomaly_data |>
      dplyr::filter(
        anomaly_direction == .env$direction
      )
  }

  # PERCENT DEVIATION PLOT ---------------------------------------------

  if (percent) {
    p <- ggplot2::ggplot(
      plot_data,
      ggplot2::aes(
        x = date,
        y = relative_deviation
      )
    ) +
      ggplot2::geom_hline(
        yintercept = 0,
        color = "grey60",
        linetype = "dashed",
        linewidth = 0.5
      ) +
      ggplot2::geom_line(
        color = "grey50",
        linewidth = 0.7,
        na.rm = TRUE
      ) +
      ggplot2::geom_point(
        data = anomaly_data,
        ggplot2::aes(
          color = anomaly_direction
        ),
        size = 2,
        na.rm = TRUE
      ) +
      ggplot2::scale_y_continuous(
        labels = scales::label_percent()
      )

    y_label <- "Deviation from expected interest"

    # OBSERVED VS EXPECTED PLOT ------------------------------------------
  } else {
    p <- ggplot2::ggplot(
      plot_data,
      ggplot2::aes(x = date)
    ) +
      ggplot2::geom_line(
        ggplot2::aes(y = observed),
        color = "grey50",
        linewidth = 0.7,
        na.rm = TRUE
      ) +
      ggplot2::geom_line(
        ggplot2::aes(y = expected),
        color = "#3978B5",
        linewidth = 0.8,
        na.rm = TRUE
      ) +
      ggplot2::geom_point(
        data = anomaly_data,
        ggplot2::aes(
          y = observed,
          color = anomaly_direction
        ),
        size = 2,
        na.rm = TRUE
      )

    y_label <- "Search interest"
  }

  # FINAL OUTPUT -------------------------------------------------------

  p +
    ggplot2::scale_color_manual(
      values = c(
        positive = "#2E8B57",
        negative = "#C0392B"
      ),
      labels = c(
        positive = "Positive",
        negative = "Negative"
      )
    ) +
    ggplot2::facet_wrap(
      ggplot2::vars(keyword),
      scales = "free_y"
    ) +
    ggplot2::labs(
      title = "Search Interest Anomalies",
      subtitle = if (percent) {
        "Relative deviation from expected interest"
      } else {
        "Observed interest (grey) vs. expected interest (blue)"
      },
      x = NULL,
      y = y_label,
      color = "Anomaly"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank(),
      plot.title.position = "plot"
    )
}
