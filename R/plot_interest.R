plot_interest <- function(
  data,
  value = "hits_calibrated",
  keywords = NULL,
  facet = FALSE,
  free_y = FALSE,
  show_observed = FALSE,
  colors = NULL,
  title = NULL,
  subtitle = NULL,
  y_label = NULL,
  linewidth = 0.8
) {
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
    dplyr::mutate(
      plot_value = .data[[value]]
    ) |>
    dplyr::arrange(keyword, date)

  # EXTRACT METADATA ---------------------------------------------------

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

  transformation <- get_metadata("transformation")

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

  is_transformed <- value == "hits_transformed" ||
    (is_smoothed &&
      identical(smoothing_source, "hits_transformed"))

  # METRIC CONFIGURATION -----------------------------------------------

  reference <- NULL

  if (is_transformed && !is.null(transformation)) {
    reference <- switch(
      transformation,
      zscore = 0,
      robust_zscore = 0,
      index = 100,
      NULL
    )
  }

  if (is.null(y_label)) {
    y_label <- if (is_transformed && !is.null(transformation)) {
      switch(
        transformation,
        zscore = "Standardized search interest",
        robust_zscore = "Robust standardized search interest",
        index = "Search interest index",
        "Transformed search interest"
      )
    } else {
      "Search interest"
    }
  }

  # PLOT METADATA ------------------------------------------------------

  if (is.null(title)) {
    title <- "Search Interest Over Time"
  }

  if (is.null(subtitle)) {
    subtitle_parts <- character()

    if (is_transformed && !is.null(transformation)) {
      subtitle_parts <- c(
        subtitle_parts,
        switch(
          transformation,
          zscore = "Z-score standardized",
          robust_zscore = "Robust standardized",
          index = "Indexed to baseline",
          transformation
        )
      )
    }

    if (is_smoothed && !is.null(smoothing_window)) {
      subtitle_parts <- c(
        subtitle_parts,
        smoothing_label(
          plot_data,
          window = smoothing_window,
          alignment = smoothing_alignment
        )
      )
    }

    if (length(subtitle_parts) > 0L) {
      subtitle <- paste(subtitle_parts, collapse = " | ")
    }
  }

  # BASE PLOT ----------------------------------------------------------

  p <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = date,
      y = plot_value,
      color = keyword,
      group = keyword
    )
  )

  # REFERENCE LINE -----------------------------------------------------

  if (!is.null(reference)) {
    p <- p +
      ggplot2::geom_hline(
        yintercept = reference,
        color = "grey60",
        linetype = "dashed",
        linewidth = 0.5
      )
  }

  # OBSERVED SERIES ----------------------------------------------------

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

  # MAIN SERIES --------------------------------------------------------

  p <- p +
    ggplot2::geom_line(
      linewidth = linewidth,
      na.rm = TRUE
    )

  # FACETS AND COLORS --------------------------------------------------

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

  # FINAL OUTPUT -------------------------------------------------------

  p +
    ggplot2::scale_y_continuous(
      labels = scales::label_number()
    ) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = NULL,
      y = y_label,
      color = NULL
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank(),
      plot.title.position = "plot"
    )
}
