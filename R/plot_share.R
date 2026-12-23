#' Plot Share of Search Over Time
#'
#' Creates a stacked area or line visualization of
#' competitive search share over time.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   and the numeric share column specified by `value`.
#'   Typically returned by [calculate_share()] or
#'   [smooth_interest()].
#' @param value Name of the numeric share column to plot.
#'   Defaults to `"share"`. Values must be between zero
#'   and one.
#' @param keywords Optional character vector specifying
#'   the keywords to display. If NULL, all keywords
#'   are included.
#' @param type Plot type. Either `"area"` for a stacked
#'   area plot or `"line"` for a line plot.
#' @param facet Logical indicating whether to display
#'   each keyword in a separate panel. Only supported
#'   for line plots.
#' @param free_y Logical indicating whether faceted
#'   panels use independent y-axis scales. Only applies
#'   when `facet = TRUE`.
#' @param show_observed Logical indicating whether to
#'   overlay the unsmoothed source series when plotting
#'   smoothed share. Only supported for line plots.
#'   Requires smoothing metadata and the corresponding
#'   source column.
#' @param colors Optional character vector of colors.
#'   Named vectors associate colors with keywords.
#'   Unnamed vectors follow the selected keyword order.
#' @param order Keyword ordering. `"share"` orders
#'   keywords by decreasing mean share, while
#'   `"alphabetical"` orders keywords alphabetically.
#' @param title Optional plot title. If NULL, a default
#'   title is used.
#' @param subtitle Optional plot subtitle. If NULL,
#'   a subtitle is generated from available smoothing
#'   metadata.
#' @param linewidth Positive numeric line width for
#'   the main series in line plots.
#'
#' @details
#' ## Share denominator
#'
#' Share values are plotted as supplied. Selecting a
#' subset of keywords does not recalculate or
#' renormalize their shares.
#'
#' Consequently, a stacked area plot of selected
#' keywords may occupy less than 100 percent of
#' the vertical axis.
#'
#' Share should be calculated across the intended
#' competitive universe before selecting keywords
#' for visualization.
#'
#' ## Stacked area plots
#'
#' Area plots require complete finite share observations
#' across all displayed keywords at each timestamp.
#'
#' Timestamps at which the sum of displayed shares
#' exceeds one, allowing for a small numerical
#' tolerance, are also excluded.
#'
#' Contiguous valid observation periods are plotted
#' as separate segments to prevent the area geometry
#' from connecting across invalid or missing periods.
#'
#' Area segments containing fewer than two timestamps
#' are omitted because they have no visible horizontal
#' extent.
#'
#' When ordered by share, the keyword with the largest
#' mean share is placed at the bottom of the stack.
#'
#' ## Line plots
#'
#' Line plots display available observations separately
#' for each keyword.
#'
#' Missing observations for one keyword do not prevent
#' other keywords from being displayed at the same
#' timestamp.
#'
#' Line plots support faceting and optional overlays
#' of unsmoothed share values.
#'
#' ## Temporal coverage
#'
#' A complete keyword-by-timestamp panel is constructed
#' using the inferred sampling frequency.
#'
#' Timestamps must align to a regular observation grid,
#' although individual observations may be missing.
#'
#' Missing observations are retained as NA. No
#' interpolation or imputation is performed.
#'
#' ## Smoothed share
#'
#' Smoothed share can be plotted by specifying the
#' appropriate numeric column, such as `"hits_smoothed"`.
#'
#' When smoothing metadata is available, the subtitle
#' describes the smoothing window and alignment.
#'
#' Setting `show_observed = TRUE` in a line plot
#' overlays the original smoothing source using a
#' thinner, transparent line.
#'
#' The source column must contain valid share values.
#' If the required metadata or source column is
#' unavailable, no overlay is added.
#'
#' Smoothed shares calculated using different effective
#' observation windows may not preserve the original
#' share composition. This function does not
#' renormalize smoothed shares.
#'
#' ## Axis scaling
#'
#' Share values are displayed as percentages.
#'
#' The vertical axis spans zero to 100 percent by
#' default, preserving comparability across plots.
#'
#' Faceted line plots can use independent y-axis
#' scales to emphasize within-keyword variation.
#'
#' @return A ggplot object that can be further customized
#'   using ggplot2 layers, scales, labels, and themes.
#'
#' @seealso [calculate_share()], [smooth_interest()],
#'   [plot_interest()], [query_summary()]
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
#' shares <- calculate_share(data)
#'
#' plot_share(shares)
#'
#' plot_share(
#'   shares,
#'   type = "line",
#'   facet = TRUE,
#'   free_y = TRUE
#' )
#'
#' smoothed <- smooth_interest(
#'   shares,
#'   value = "share",
#'   window = 4
#' )
#'
#' plot_share(
#'   smoothed,
#'   value = "hits_smoothed",
#'   type = "line",
#'   show_observed = TRUE
#' )
#'
#' @export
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
      paste(setdiff(required_cols, names(data)), collapse = ", "),
      call. = FALSE
    )
  }

  if (!is.numeric(data[[value]])) {
    stop("The value column must be numeric.", call. = FALSE)
  }

  valid_share <- function(x) {
    is.numeric(x) &&
      all(
        is.na(x) |
          (is.finite(x) & x >= 0 & x <= 1)
      )
  }

  if (!valid_share(data[[value]])) {
    stop(
      "Share values must be between zero and one.",
      call. = FALSE
    )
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

  if (type == "area" && facet) {
    stop(
      "Faceting is only supported for line plots.",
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
      plot_value = as.numeric(.data[[value]])
    ) |>
    dplyr::arrange(keyword, date)

  if (!any(is.finite(plot_data$plot_value))) {
    stop("No finite observations to plot.", call. = FALSE)
  }

  if (dplyr::n_distinct(plot_data$date) < 2L) {
    stop(
      "At least two distinct timestamps are required.",
      call. = FALSE
    )
  }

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

  # VALIDATE OBSERVED OVERLAY ------------------------------------------

  overlay_available <-
    type == "line" &&
    show_observed &&
    is_smoothed &&
    !is.null(smoothing_source) &&
    smoothing_source %in% names(plot_data)

  if (overlay_available) {
    if (!valid_share(plot_data[[smoothing_source]])) {
      stop(
        "The unsmoothed source must contain valid share values.",
        call. = FALSE
      )
    }
  }

  # KEYWORD ORDER ------------------------------------------------------

  keyword_order <- if (order == "share") {
    plot_data |>
      dplyr::group_by(keyword) |>
      dplyr::summarise(
        mean_share = if (all(is.na(plot_value))) {
          NA_real_
        } else {
          mean(plot_value, na.rm = TRUE)
        },
        .groups = "drop"
      ) |>
      dplyr::arrange(
        dplyr::desc(mean_share),
        keyword
      ) |>
      dplyr::pull(keyword)
  } else {
    sort(unique(plot_data$keyword))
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

    if (is.null(names(colors))) {
      if (length(colors) < length(keyword_order)) {
        stop(
          "Insufficient colors for the selected keywords.",
          call. = FALSE
        )
      }

      colors <- stats::setNames(
        colors[seq_along(keyword_order)],
        keyword_order
      )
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

      if (!all(keyword_order %in% names(colors))) {
        stop(
          "Named colors must cover all selected keywords.",
          call. = FALSE
        )
      }
    }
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
      dplyr::filter(valid_date) |>
      dplyr::group_by(segment) |>
      dplyr::filter(
        dplyr::n_distinct(date) >= 2L
      ) |>
      dplyr::ungroup()

    if (nrow(area_data) == 0L) {
      stop(
        "No contiguous valid share observations for an area plot.",
        call. = FALSE
      )
    }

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

    if (overlay_available) {
      observed_data <- plot_data |>
        dplyr::mutate(
          observed_plot_value = .data[[smoothing_source]]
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
