#' Plot Search Interest Over Time
#'
#' Creates a time-series visualization of observed,
#' calibrated, transformed, or smoothed search interest.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   and the numeric interest column specified by `value`.
#' @param value Name of the numeric column to plot.
#'   Defaults to `"hits_calibrated"`.
#' @param keywords Optional character vector specifying
#'   the keywords to display. If NULL, all keywords
#'   are included.
#' @param facet Logical indicating whether to display
#'   each keyword in a separate panel.
#' @param free_y Logical indicating whether faceted
#'   panels use independent y-axis scales. Only applies
#'   when `facet = TRUE`.
#' @param show_observed Logical indicating whether to
#'   overlay the unsmoothed source series when plotting
#'   smoothed interest. Requires smoothing metadata
#'   and the corresponding source column.
#' @param colors Optional character vector of colors.
#'   Named vectors associate colors with keywords.
#'   Unnamed vectors follow the discrete scale order.
#' @param title Optional plot title. If NULL, a default
#'   title is used.
#' @param subtitle Optional plot subtitle. If NULL,
#'   a subtitle is generated from available transformation
#'   and smoothing metadata.
#' @param y_label Optional y-axis label. If NULL,
#'   a label is selected based on the plotted metric.
#' @param linewidth Positive numeric line width for
#'   the main interest series.
#'
#' @details
#' ## Supported interest measures
#'
#' The function can display any numeric interest column,
#' including:
#'
#' - `hits_calibrated`: calibrated search interest.
#' - `hits_transformed`: transformed search interest.
#' - `hits_smoothed`: smoothed search interest.
#'
#' When transformation metadata is available, appropriate
#' axis labels and reference lines are automatically added:
#'
#' - Z-score standardization: reference at zero.
#' - Robust standardization: reference at zero.
#' - Baseline indexing: reference at 100.
#'
#' These reference lines also apply to smoothed
#' transformed series when the smoothing source is
#' identified in the metadata.
#'
#' ## Smoothed interest
#'
#' When smoothing metadata is available, the subtitle
#' describes the smoothing window and alignment.
#'
#' Regularly spaced observations receive a
#' frequency-aware window label. Otherwise, the window
#' is described in observation counts.
#'
#' Setting `show_observed = TRUE` overlays the original
#' smoothing source using a thinner, transparent line.
#'
#' The source series is not necessarily raw search
#' interest. For example, smoothing a transformed
#' series produces an overlay of the unsmoothed
#' transformed values.
#'
#' If the required smoothing metadata or source column
#' is unavailable, no overlay is added.
#'
#' Automatic metadata interpretation requires a single
#' consistent non-missing metadata value across the
#' selected observations.
#'
#' ## Missing observations
#'
#' Non-finite interest values are treated as missing
#' for plotting purposes.
#'
#' Explicit missing observations interrupt the plotted
#' series. Absent timestamps are not automatically
#' inserted, so lines may connect observations across
#' missing periods.
#'
#' No interpolation, smoothing, or transformation
#' is performed by this function.
#'
#' ## Faceting
#'
#' Faceted plots use a common y-axis scale by default
#' to preserve visual comparability.
#'
#' Independent y-axis scales emphasize within-keyword
#' temporal patterns but should not be used to compare
#' absolute interest magnitudes across panels.
#'
#' @return A ggplot object that can be further customized
#'   using ggplot2 layers, scales, labels, and themes.
#'
#' @seealso [get_trends()], [transform_interest()],
#'   [smooth_interest()], [plot_share()]
#'
#' @examples
#' dates <- seq(
#'   as.Date("2024-01-07"),
#'   by = "week",
#'   length.out = 52
#' )
#'
#' data <- rbind(
#'   data.frame(
#'     date = dates,
#'     keyword = "BMW",
#'     hits_calibrated = 60 + 5 * sin(seq_along(dates) / 4)
#'   ),
#'   data.frame(
#'     date = dates,
#'     keyword = "Audi",
#'     hits_calibrated = 35 + 3 * cos(seq_along(dates) / 4)
#'   )
#' )
#'
#' plot_interest(data)
#'
#' plot_interest(
#'   data,
#'   facet = TRUE,
#'   free_y = TRUE
#' )
#'
#' smoothed <- smooth_interest(data, window = 4)
#'
#' plot_interest(
#'   smoothed,
#'   value = "hits_smoothed",
#'   show_observed = TRUE
#' )
#'
#' @export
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

  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

  if (
    !is.character(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !nzchar(value)
  ) {
    stop(
      "value must be a single column name.",
      call. = FALSE
    )
  }

  required_cols <- c("date", "keyword", value)

  if (!all(required_cols %in% names(data))) {
    stop(
      "Missing required columns: ",
      paste(
        setdiff(required_cols, names(data)),
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  if (!is.numeric(data[[value]])) {
    stop("The value column must be numeric.", call. = FALSE)
  }

  if (!inherits(data$date, c("Date", "POSIXct"))) {
    stop("date must be Date or POSIXct.", call. = FALSE)
  }

  if (
    anyNA(data$date) ||
      any(!is.finite(as.numeric(data$date))) ||
      anyNA(data$keyword)
  ) {
    stop(
      "Dates and keywords must be valid and non-missing.",
      call. = FALSE
    )
  }

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per timestamp.",
      call. = FALSE
    )
  }

  valid_flag <- function(x) {
    is.logical(x) &&
      length(x) == 1L &&
      !is.na(x)
  }

  flags <- list(
    facet = facet,
    free_y = free_y,
    show_observed = show_observed
  )

  for (flag in names(flags)) {
    if (!valid_flag(flags[[flag]])) {
      stop(
        flag,
        " must be TRUE or FALSE.",
        call. = FALSE
      )
    }
  }

  if (
    !is.numeric(linewidth) ||
      length(linewidth) != 1L ||
      !is.finite(linewidth) ||
      linewidth <= 0
  ) {
    stop(
      "linewidth must be a positive finite number.",
      call. = FALSE
    )
  }

  # PREPARE PLOT DATA --------------------------------------------------

  plot_data <- data |>
    dplyr::ungroup()

  if (!is.null(keywords)) {
    if (
      !is.character(keywords) ||
        length(keywords) == 0L ||
        anyNA(keywords) ||
        any(!nzchar(keywords))
    ) {
      stop(
        "keywords must be a non-empty character vector.",
        call. = FALSE
      )
    }

    unknown_keywords <- setdiff(
      keywords,
      plot_data$keyword
    )

    if (length(unknown_keywords) > 0L) {
      stop(
        "Unknown keywords: ",
        paste(unknown_keywords, collapse = ", "),
        call. = FALSE
      )
    }

    plot_data <- plot_data |>
      dplyr::filter(
        keyword %in% .env$keywords
      )
  }

  if (nrow(plot_data) == 0L) {
    stop("No observations to plot.", call. = FALSE)
  }

  plot_data <- plot_data |>
    dplyr::mutate(
      keyword = as.character(keyword),

      plot_value = dplyr::if_else(
        is.finite(.data[[value]]),
        as.numeric(.data[[value]]),
        NA_real_
      )
    ) |>
    dplyr::arrange(keyword, date)

  if (!any(is.finite(plot_data$plot_value))) {
    stop("No finite observations to plot.", call. = FALSE)
  }

  # VALIDATE COLORS ----------------------------------------------------

  if (!is.null(colors)) {
    if (
      !is.character(colors) ||
        length(colors) == 0L ||
        anyNA(colors) ||
        any(!nzchar(colors))
    ) {
      stop(
        "colors must be a non-empty character vector.",
        call. = FALSE
      )
    }

    plot_keywords <- unique(plot_data$keyword)

    if (is.null(names(colors))) {
      if (length(colors) < length(plot_keywords)) {
        stop(
          "Insufficient colors for the selected keywords.",
          call. = FALSE
        )
      }
    } else {
      if (
        anyNA(names(colors)) ||
          any(!nzchar(names(colors))) ||
          anyDuplicated(names(colors)) > 0L
      ) {
        stop(
          "Named colors must have unique, non-empty names.",
          call. = FALSE
        )
      }

      if (!all(plot_keywords %in% names(colors))) {
        stop(
          "Named colors must cover all selected keywords.",
          call. = FALSE
        )
      }
    }
  }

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
    c("smoothing_window", "smooth_window")
  )

  smoothing_alignment <- get_metadata(
    c(
      "smoothing_alignment",
      "smooth_alignment",
      "smooth_align"
    )
  )

  smoothing_source <- get_metadata(
    c(
      "smoothing_value",
      "smoothing_source",
      "smooth_value",
      "smooth_source"
    )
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
    y_label <- if (
      is_transformed &&
        !is.null(transformation)
    ) {
      switch(
        transformation,
        zscore = "Standardized search interest",
        robust_zscore = "Robust standardized search interest",
        index = "Search interest index",
        "Transformed search interest"
      )
    } else if (is_transformed) {
      "Transformed search interest"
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
      subtitle <- paste(
        subtitle_parts,
        collapse = " | "
      )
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
      smoothing_source %in% names(plot_data) &&
      is.numeric(plot_data[[smoothing_source]])
  ) {
    observed_data <- plot_data |>
      dplyr::mutate(
        observed_plot_value = dplyr::if_else(
          is.finite(.data[[smoothing_source]]),
          as.numeric(.data[[smoothing_source]]),
          NA_real_
        )
      )

    p <- p +
      ggplot2::geom_line(
        data = observed_data,
        ggplot2::aes(
          y = observed_plot_value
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
