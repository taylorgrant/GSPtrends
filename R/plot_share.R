plot_share <- function(
  data,
  value = "share",
  keywords = NULL,
  type = c("area", "line"),
  facet = FALSE,
  free_y = FALSE,
  show_observed = FALSE,
  colors = NULL,
  order = c("share", "alphabetical"),
  title = NULL,
  subtitle = NULL,
  linewidth = 0.8
) {
  type <- match.arg(type)
  order <- match.arg(order)

  # VALIDATE INPUTS ----------------------------------------------------

  required_cols <- c("date", "keyword", value)

  if (!all(required_cols %in% names(data))) {
    stop(
      "Missing required columns: ",
      paste(setdiff(required_cols, names(data)), collapse = ", "),
      call. = FALSE
    )
  }

  if (!is.numeric(data[[value]])) {
    stop("The value column must be numeric.", call. = FALSE)
  }

  if (
    any(
      data[[value]] < 0 | data[[value]] > 1,
      na.rm = TRUE
    )
  ) {
    stop("Share values must be between zero and one.", call. = FALSE)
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

  if (type == "area" && facet) {
    stop("Faceting is only supported for line plots.", call. = FALSE)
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
    dplyr::mutate(
      plot_value = .data[[value]]
    ) |>
    dplyr::arrange(keyword, date)

  # EXTRACT SMOOTHING METADATA -----------------------------------------

  get_metadata <- function(columns) {
    for (column in columns) {
      if (column %in% names(plot_data)) {
        values <- unique(
          stats::na.omit(plot_data[[column]])
        )

        if (length(values) == 1L) {
          return(values[[1L]])
        }
      }
    }

    NULL
  }

  smoothing_window <- get_metadata(
    c("smooth_window", "smoothing_window")
  )

  smoothing_alignment <- get_metadata(
    c("smooth_align", "smooth_alignment", "smoothing_alignment")
  )

  smoothing_source <- get_metadata(
    c("smooth_source", "smooth_value", "smoothing_source")
  )

  is_smoothed <- grepl("smooth", value)

  # KEYWORD ORDER ------------------------------------------------------

  keyword_order <- if (order == "share") {
    plot_data |>
      dplyr::group_by(keyword) |>
      dplyr::summarise(
        mean_share = mean(plot_value, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::arrange(dplyr::desc(mean_share)) |>
      dplyr::pull(keyword)
  } else {
    sort(unique(plot_data$keyword))
  }

  # COMPLETE TEMPORAL GRID --------------------------------------------

  frequency_info <- infer_frequency(plot_data)

  if (!frequency_info$aligned) {
    stop(
      "Timestamps do not align to a regular observation grid.",
      call. = FALSE
    )
  }

  all_dates <- expected_timestamps(
    plot_data,
    info = frequency_info
  )

  plot_data <- tidyr::expand_grid(
    keyword = keyword_order,
    date = all_dates
  ) |>
    dplyr::left_join(
      plot_data,
      by = c("keyword", "date"),
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      keyword = factor(
        keyword,
        levels = keyword_order
      )
    ) |>
    dplyr::arrange(keyword, date)

  # PLOT METADATA ------------------------------------------------------

  if (is.null(title)) {
    title <- "Share of Search Over Time"
  }

  if (
    is.null(subtitle) &&
      is_smoothed &&
      !is.null(smoothing_window)
  ) {
    subtitle <- smoothing_label(
      plot_data,
      window = smoothing_window,
      alignment = smoothing_alignment
    )
  }

  # AREA PLOT ----------------------------------------------------------

  if (type == "area") {
    date_status <- plot_data |>
      dplyr::group_by(date) |>
      dplyr::summarise(
        valid_date = all(is.finite(plot_value)) &&
          sum(plot_value) <= 1 + 1e-8,
        .groups = "drop"
      ) |>
      dplyr::arrange(date) |>
      dplyr::mutate(
        segment = cumsum(!valid_date)
      )

    area_data <- plot_data |>
      dplyr::left_join(
        date_status,
        by = "date",
        relationship = "many-to-one"
      ) |>
      dplyr::filter(valid_date)

    p <- ggplot2::ggplot(
      area_data,
      ggplot2::aes(
        x = date,
        y = plot_value,
        fill = keyword,
        group = interaction(keyword, segment)
      )
    ) +
      ggplot2::geom_area(
        stat = "identity",
        position = ggplot2::position_stack(
          reverse = TRUE
        ),
        alpha = 0.85
      )

    if (!is.null(colors)) {
      p <- p +
        ggplot2::scale_fill_manual(
          values = colors
        )
    }

    # LINE PLOT ----------------------------------------------------------
  } else {
    p <- ggplot2::ggplot(
      plot_data,
      ggplot2::aes(
        x = date,
        y = plot_value,
        color = keyword,
        group = keyword
      )
    )

    if (
      show_observed &&
        is_smoothed &&
        !is.null(smoothing_source) &&
        smoothing_source %in% names(plot_data)
    ) {
      p <- p +
        ggplot2::geom_line(
          ggplot2::aes(
            y = .data[[smoothing_source]]
          ),
          linewidth = 0.5,
          alpha = 0.25,
          na.rm = TRUE,
          show.legend = FALSE
        )
    }

    p <- p +
      ggplot2::geom_line(
        linewidth = linewidth,
        na.rm = TRUE
      )

    if (facet) {
      p <- p +
        ggplot2::facet_wrap(
          ggplot2::vars(keyword),
          scales = if (free_y) "free_y" else "fixed"
        ) +
        ggplot2::guides(color = "none")
    }

    if (!is.null(colors)) {
      p <- p +
        ggplot2::scale_color_manual(
          values = colors
        )
    }
  }

  # Y AXIS -------------------------------------------------------------

  p <- p +
    ggplot2::scale_y_continuous(
      labels = scales::label_percent()
    )

  if (!(facet && free_y)) {
    p <- p +
      ggplot2::coord_cartesian(
        ylim = c(0, 1)
      )
  }

  # FINAL OUTPUT -------------------------------------------------------

  p +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = NULL,
      y = "Share of search",
      color = NULL,
      fill = NULL
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank(),
      plot.title.position = "plot"
    )
}
