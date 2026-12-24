#' Plot Comparative Search Performance
#'
#' Creates a scatterplot or bubble chart comparing
#' keyword-level search performance metrics.
#'
#' @param data A data frame containing one row per keyword
#'   and the numeric metrics specified by `x`, `y`, and
#'   optionally `size`.
#' @param x Name of the numeric column mapped to the
#'   horizontal axis.
#' @param y Name of the numeric column mapped to the
#'   vertical axis.
#' @param size Name of the non-negative numeric column
#'   mapped to bubble area. If NULL, fixed-size points
#'   are displayed.
#' @param keywords Optional character vector specifying
#'   the keywords to display. If NULL, all keywords
#'   are included.
#' @param colors Optional character vector of colors.
#'   Named vectors associate colors with keywords.
#'   Unnamed vectors follow alphabetical keyword order.
#' @param labels Logical indicating whether to display
#'   repelled keyword labels.
#' @param show_reference Logical indicating whether to
#'   display horizontal and vertical reference lines.
#' @param x_reference Optional numeric reference value
#'   for the horizontal axis. If NULL, a metric-specific
#'   reference is used when available.
#' @param y_reference Optional numeric reference value
#'   for the vertical axis. If NULL, a metric-specific
#'   reference is used when available.
#' @param x_label Optional horizontal axis label.
#' @param y_label Optional vertical axis label.
#' @param size_label Optional bubble size legend label.
#' @param title Plot title.
#' @param subtitle Optional plot subtitle. If NULL,
#'   a subtitle is generated from available period
#'   information and the bubble size metric.
#' @param max_size Positive numeric maximum bubble size.
#'   Only applies when `size` is not NULL.
#' @param alpha Numeric point opacity between zero and one.
#'
#' @details
#' ## Supported analytical outputs
#'
#' The function supports keyword-level summaries
#' produced by [query_summary()], [period_summary()],
#' [decomposition_summary()], [momentum_summary()],
#' [event_analysis()], and [competitive_dynamics()].
#'
#' Data containing multiple periods or analytical
#' results per keyword must first be filtered to
#' one row per keyword.
#'
#' ## Metric formatting
#'
#' Recognized metrics receive automatic axis labels,
#' numeric formatting, and reference values.
#'
#' Relative growth and share metrics are displayed
#' as percentages. Absolute differences in share
#' are displayed in percentage points.
#'
#' Index metrics use their original index scale.
#' Standardized residuals and regression coefficients
#' are displayed as decimal values.
#'
#' Metric names ending in a numeric window suffix,
#' such as `yoy_change_13`, receive a corresponding
#' observation-period label.
#'
#' Unrecognized metrics receive a label derived from
#' the column name and standard numeric formatting.
#'
#' ## Reference lines
#'
#' Growth, share change, residual, and selected
#' competitive model metrics receive a default
#' reference value of zero.
#'
#' Index metrics receive a reference value of 100.
#'
#' Reference values can be overridden using
#' `x_reference` and `y_reference`, or disabled
#' using `show_reference = FALSE`.
#'
#' Reference lines provide descriptive benchmarks.
#' They do not indicate statistical significance.
#'
#' ## Bubble size
#'
#' When `size` is supplied, bubble area is proportional
#' to the corresponding non-negative metric.
#'
#' A size value of zero produces a zero-area bubble,
#' although its keyword label may remain visible.
#'
#' Bubble sizes are scaled relative to the displayed
#' data and are not necessarily comparable across
#' independently generated plots.
#'
#' Setting `size = NULL` produces fixed-size points.
#'
#' ## Missing observations
#'
#' Keywords with missing or non-finite values in
#' any mapped metric are excluded from the plot.
#'
#' No imputation or replacement of undefined metrics
#' is performed.
#'
#' ## Interpretation
#'
#' The plot describes comparative performance across
#' the selected metrics. It does not estimate causal
#' relationships or statistical significance.
#'
#' @return A ggplot object that can be further customized
#'   using ggplot2 layers, scales, labels, and themes.
#'
#' @seealso [query_summary()], [period_summary()],
#'   [momentum_summary()], [decomposition_summary()],
#'   [event_analysis()], [competitive_dynamics()]
#'
#' @examples
#' data <- data.frame(
#'   keyword = c("BMW", "Audi", "Lexus", "Acura"),
#'   yoy_change_13 = c(0.12, -0.04, 0.08, -0.02),
#'   share_yoy_13 = c(0.02, -0.015, 0.005, -0.01),
#'   recent_share_13 = c(0.40, 0.23, 0.25, 0.12)
#' )
#'
#' plot_summary(data)
#'
#' plot_summary(
#'   data,
#'   size = NULL,
#'   title = "Growth and Share Change"
#' )
#'
#' @export
plot_summary <- function(
  data,
  x = "yoy_change_13",
  y = "share_yoy_13",
  size = "recent_share_13",
  keywords = NULL,
  colors = NULL,
  labels = TRUE,
  show_reference = TRUE,
  x_reference = NULL,
  y_reference = NULL,
  x_label = NULL,
  y_label = NULL,
  size_label = NULL,
  title = "Competitive Search Performance",
  subtitle = NULL,
  max_size = 15,
  alpha = 0.8
) {
  # VALIDATE INPUTS ----------------------------------------------------

  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

  valid_column <- function(column) {
    is.character(column) &&
      length(column) == 1L &&
      !is.na(column) &&
      nzchar(column)
  }

  if (!valid_column(x) || !valid_column(y)) {
    stop(
      "x and y must be single column names.",
      call. = FALSE
    )
  }

  if (!is.null(size) && !valid_column(size)) {
    stop(
      "size must be NULL or a single column name.",
      call. = FALSE
    )
  }

  metric_cols <- unique(c(x, y, size))

  required_cols <- c("keyword", metric_cols)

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

  if (
    !all(vapply(
      data[metric_cols],
      is.numeric,
      logical(1)
    ))
  ) {
    stop("Plot metrics must be numeric.", call. = FALSE)
  }

  if (
    anyNA(data$keyword) ||
      any(!nzchar(as.character(data$keyword)))
  ) {
    stop(
      "Keywords must be non-missing and non-empty.",
      call. = FALSE
    )
  }

  valid_flag <- function(flag) {
    is.logical(flag) &&
      length(flag) == 1L &&
      !is.na(flag)
  }

  if (!valid_flag(labels)) {
    stop("labels must be TRUE or FALSE.", call. = FALSE)
  }

  if (!valid_flag(show_reference)) {
    stop(
      "show_reference must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  valid_reference <- function(reference) {
    is.null(reference) ||
      (is.numeric(reference) &&
        length(reference) == 1L &&
        is.finite(reference))
  }

  if (!valid_reference(x_reference)) {
    stop(
      "x_reference must be NULL or a finite number.",
      call. = FALSE
    )
  }

  if (!valid_reference(y_reference)) {
    stop(
      "y_reference must be NULL or a finite number.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(alpha) ||
      length(alpha) != 1L ||
      !is.finite(alpha) ||
      alpha < 0 ||
      alpha > 1
  ) {
    stop(
      "alpha must be between zero and one.",
      call. = FALSE
    )
  }

  if (
    !is.null(size) &&
      (!is.numeric(max_size) ||
        length(max_size) != 1L ||
        !is.finite(max_size) ||
        max_size <= 0)
  ) {
    stop(
      "max_size must be a positive finite number.",
      call. = FALSE
    )
  }

  # PREPARE PLOT DATA --------------------------------------------------

  plot_data <- data |>
    dplyr::ungroup() |>
    dplyr::mutate(
      keyword = as.character(keyword)
    )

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

  if (anyDuplicated(plot_data$keyword) > 0L) {
    stop(
      "Data must contain one row per keyword.",
      call. = FALSE
    )
  }

  if (
    !is.null(size) &&
      any(plot_data[[size]] < 0, na.rm = TRUE)
  ) {
    stop(
      "Size values cannot be negative.",
      call. = FALSE
    )
  }

  plot_data <- plot_data |>
    dplyr::filter(
      dplyr::if_all(
        dplyr::all_of(metric_cols),
        is.finite
      )
    ) |>
    dplyr::arrange(keyword)

  if (nrow(plot_data) == 0L) {
    stop(
      "No finite observations to plot.",
      call. = FALSE
    )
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

    plot_keywords <- sort(unique(plot_data$keyword))

    if (is.null(names(colors))) {
      if (length(colors) < length(plot_keywords)) {
        stop(
          "Insufficient colors for the plotted keywords.",
          call. = FALSE
        )
      }

      colors <- stats::setNames(
        colors[seq_along(plot_keywords)],
        plot_keywords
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

      if (!all(plot_keywords %in% names(colors))) {
        stop(
          "Named colors must cover all plotted keywords.",
          call. = FALSE
        )
      }
    }
  }

  # METRIC DEFINITIONS -------------------------------------------------

  get_metric_info <- function(metric) {
    window <- if (grepl("_[0-9]+$", metric)) {
      sub("^.*_([0-9]+)$", "\\1", metric)
    } else {
      NULL
    }

    base_metric <- sub("_[0-9]+$", "", metric)

    metric_info <- function(
      label,
      format = "number",
      reference = NULL
    ) {
      list(
        label = label,
        format = format,
        reference = reference
      )
    }

    info <- switch(
      base_metric,

      # INTEREST METRICS

      mean_interest = metric_info("Mean interest"),
      median_interest = metric_info("Median interest"),
      latest_interest = metric_info("Latest interest"),
      min_interest = metric_info("Minimum interest"),
      max_interest = metric_info("Maximum interest"),
      recent_mean = metric_info("Mean interest"),
      sd_interest = metric_info("Interest SD"),

      cv_interest = metric_info(
        "Coefficient of variation",
        "percent"
      ),

      # GROWTH METRICS

      period_change = metric_info(
        "Interest growth",
        "percent",
        0
      ),

      yoy_change = metric_info(
        "YoY interest growth",
        "percent",
        0
      ),

      trend_change = metric_info(
        "Trend change",
        "percent",
        0
      ),

      momentum = metric_info(
        "Trend momentum",
        "percent",
        0
      ),

      observed_momentum = metric_info(
        "Observed momentum",
        "percent",
        0
      ),

      adjusted_momentum = metric_info(
        "Adjusted momentum",
        "percent",
        0
      ),

      trend_momentum = metric_info(
        "Trend momentum",
        "percent",
        0
      ),

      observed_yoy = metric_info(
        "Observed YoY growth",
        "percent",
        0
      ),

      adjusted_yoy = metric_info(
        "Adjusted YoY growth",
        "percent",
        0
      ),

      trend_yoy = metric_info(
        "Trend YoY growth",
        "percent",
        0
      ),

      # SHARE METRICS

      recent_share = metric_info(
        "Share of search",
        "percent"
      ),

      mean_share = metric_info(
        "Mean share of search",
        "percent"
      ),

      latest_share = metric_info(
        "Latest share of search",
        "percent"
      ),

      baseline_share = metric_info(
        "Baseline share",
        "percent"
      ),

      share_change = metric_info(
        "Share change",
        "pp",
        0
      ),

      share_yoy = metric_info(
        "YoY share change",
        "pp",
        0
      ),

      share_baseline_change = metric_info(
        "Share change vs. baseline",
        "pp",
        0
      ),

      # INDEX METRICS

      recent_index = metric_info(
        "Interest index",
        "index",
        100
      ),

      interest_index = metric_info(
        "Interest index",
        "index",
        100
      ),

      latest_index = metric_info(
        "Latest interest index",
        "index",
        100
      ),

      # EVENT METRICS

      baseline_mean = metric_info("Baseline mean"),
      event_mean = metric_info("Event mean"),
      post_mean = metric_info("Post-event mean"),
      peak_interest = metric_info("Peak interest"),

      event_lift = metric_info(
        "Event lift",
        "percent",
        0
      ),

      peak_lift = metric_info(
        "Peak lift",
        "percent",
        0
      ),

      post_lift = metric_info(
        "Post-event lift",
        "percent",
        0
      ),

      retained_lift = metric_info(
        "Retained lift",
        "percent",
        0
      ),

      relative_excess = metric_info(
        "Relative excess",
        "percent",
        0
      ),

      cumulative_observed = metric_info(
        "Cumulative observed interest"
      ),

      cumulative_expected = metric_info(
        "Cumulative expected interest"
      ),

      cumulative_excess = metric_info(
        "Cumulative excess interest",
        "number",
        0
      ),

      event_share = metric_info(
        "Event share",
        "percent"
      ),

      post_share = metric_info(
        "Post-event share",
        "percent"
      ),

      event_share_change = metric_info(
        "Event share change",
        "pp",
        0
      ),

      post_share_change = metric_info(
        "Post-event share change",
        "pp",
        0
      ),

      time_to_peak = metric_info(
        "Time to peak (days)"
      ),

      time_to_peak_hours = metric_info(
        "Time to peak (hours)"
      ),

      time_to_peak_periods = metric_info(
        "Time to peak (observations)"
      ),

      # COMPETITIVE METRICS

      competitive_correlation = metric_info(
        "Competitive correlation",
        "decimal",
        0
      ),

      competitive_alpha = metric_info(
        "Competitive intercept",
        "decimal",
        0
      ),

      competitive_beta = metric_info(
        "Competitive beta",
        "decimal",
        0
      ),

      r_squared = metric_info(
        "R-squared",
        "percent"
      ),

      residual_sd = metric_info(
        "Residual SD",
        "decimal"
      ),

      latest_residual = metric_info(
        "Latest residual",
        "decimal",
        0
      ),

      latest_residual_interest = metric_info(
        "Latest residual interest",
        "number",
        0
      ),

      recent_residual = metric_info(
        "Mean residual",
        "decimal",
        0
      ),

      residual_momentum = metric_info(
        "Residual momentum",
        "decimal",
        0
      ),

      residual_yoy = metric_info(
        "Residual YoY change",
        "decimal",
        0
      ),

      # DECOMPOSITION METRICS

      trend_strength = metric_info(
        "Trend strength",
        "percent"
      ),

      seasonal_strength = metric_info(
        "Seasonal strength",
        "percent"
      ),

      # FALLBACK

      metric_info(
        tools::toTitleCase(
          gsub("_", " ", base_metric)
        )
      )
    )

    if (!is.null(window)) {
      info$label <- paste0(
        window,
        "-Period ",
        info$label
      )
    }

    info
  }

  # METRIC FORMATTING --------------------------------------------------

  get_formatter <- function(format) {
    switch(
      format,

      percent = scales::label_percent(
        accuracy = 0.1
      ),

      pp = scales::label_number(
        accuracy = 0.1,
        scale = 100,
        suffix = " pp"
      ),

      index = scales::label_number(
        accuracy = 1
      ),

      decimal = scales::label_number(
        accuracy = 0.01
      ),

      scales::label_number()
    )
  }

  x_info <- get_metric_info(x)
  y_info <- get_metric_info(y)

  size_info <- if (!is.null(size)) {
    get_metric_info(size)
  } else {
    NULL
  }

  # LABELS AND REFERENCES ----------------------------------------------

  if (is.null(x_label)) {
    x_label <- x_info$label
  }

  if (is.null(y_label)) {
    y_label <- y_info$label
  }

  if (is.null(x_reference)) {
    x_reference <- x_info$reference
  }

  if (is.null(y_reference)) {
    y_reference <- y_info$reference
  }

  if (!is.null(size) && is.null(size_label)) {
    size_label <- size_info$label
  }

  if (is.null(subtitle)) {
    subtitle_parts <- character()

    if ("period_label" %in% names(plot_data)) {
      period_labels <- unique(
        stats::na.omit(plot_data$period_label)
      )

      if (length(period_labels) == 1L) {
        subtitle_parts <- c(
          subtitle_parts,
          as.character(period_labels)
        )
      }
    }

    if (!is.null(size)) {
      subtitle_parts <- c(
        subtitle_parts,
        paste0("Bubble area: ", size_label)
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
      x = .data[[x]],
      y = .data[[y]],
      color = keyword
    )
  )

  # REFERENCE LINES ----------------------------------------------------

  if (show_reference && !is.null(x_reference)) {
    p <- p +
      ggplot2::geom_vline(
        xintercept = x_reference,
        color = "grey60",
        linetype = "dashed",
        linewidth = 0.5
      )
  }

  if (show_reference && !is.null(y_reference)) {
    p <- p +
      ggplot2::geom_hline(
        yintercept = y_reference,
        color = "grey60",
        linetype = "dashed",
        linewidth = 0.5
      )
  }

  # POINTS -------------------------------------------------------------

  if (is.null(size)) {
    p <- p +
      ggplot2::geom_point(
        size = 4,
        alpha = alpha
      )
  } else {
    p <- p +
      ggplot2::geom_point(
        ggplot2::aes(
          size = .data[[size]]
        ),
        alpha = alpha
      ) +
      ggplot2::scale_size_area(
        max_size = max_size,
        labels = get_formatter(size_info$format)
      )
  }

  # KEYWORD LABELS -----------------------------------------------------

  if (labels) {
    p <- p +
      ggrepel::geom_text_repel(
        ggplot2::aes(label = keyword),
        seed = 42,
        show.legend = FALSE,
        max.overlaps = Inf
      ) +
      ggplot2::guides(color = "none")
  }

  # COLORS -------------------------------------------------------------

  if (!is.null(colors)) {
    p <- p +
      ggplot2::scale_color_manual(
        values = colors
      )
  }

  # FINAL OUTPUT -------------------------------------------------------

  p +
    ggplot2::scale_x_continuous(
      labels = get_formatter(x_info$format)
    ) +
    ggplot2::scale_y_continuous(
      labels = get_formatter(y_info$format)
    ) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = x_label,
      y = y_label,
      size = size_label,
      color = NULL
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "bottom",
      panel.grid.minor = ggplot2::element_blank(),
      plot.title.position = "plot"
    )
}
