#' Plot Event-Related Search Interest
#'
#' Visualizes search interest before, during, and after
#' an event, relative to a fixed pre-event baseline.
#'
#' @param data A list returned by [event_analysis()],
#'   containing `summary`, `data`, and `config`.
#' @param keywords Optional character vector specifying
#'   the keywords to display. If NULL, all keywords
#'   are included.
#' @param metric Metric to display. Either `"interest"`,
#'   `"index"`, or `"lift"`.
#' @param facet Logical indicating whether to display
#'   keywords in separate panels.
#' @param free_y Logical indicating whether faceted
#'   panels should have independent vertical axis scales.
#'   Ignored when `facet = FALSE`.
#' @param show_peak Logical indicating whether to
#'   highlight the event-period peak for each keyword.
#' @param shade_post Logical indicating whether to shade
#'   the post-event observation window.
#' @param colors Optional character vector of keyword
#'   colors. Named vectors associate colors with keywords.
#'   Unnamed vectors follow alphabetical keyword order.
#' @param title Optional plot title. Defaults to the
#'   event name.
#' @param subtitle Optional plot subtitle. Defaults to
#'   the analyzed series and pre- and post-event window
#'   durations.
#' @param y_label Optional vertical axis label.
#' @param linewidth Positive numeric line width for
#'   the search interest series.
#'
#' @details
#' ## Plot metrics
#'
#' Three metrics are supported:
#'
#' - `"interest"`: observed interest in the original
#'   measurement units.
#' - `"index"`: interest relative to the pre-event
#'   baseline, indexed to 100.
#' - `"lift"`: proportional deviation from the
#'   pre-event baseline.
#'
#' Index and lift are calculated from the relative
#' deviations supplied by [event_analysis()].
#'
#' An index of 125 corresponds to a lift of 25 percent.
#'
#' Relative metrics require a finite, positive
#' pre-event baseline. Undefined relative deviations
#' are displayed as missing observations.
#'
#' ## Event windows
#'
#' Blue shading identifies the event observation window.
#' Optional grey shading identifies the post-event window.
#'
#' Shading follows the observation periods established
#' by [event_analysis()], rather than necessarily the
#' exact event start and end timestamps.
#'
#' For example, a weekly observation is represented
#' by its entire seven-day observation interval.
#'
#' Dotted vertical lines identify the beginning and
#' exclusive end of the aligned event window.
#'
#' ## Baseline references
#'
#' Dashed horizontal lines identify the fixed
#' pre-event baseline.
#'
#' In interest mode, the reference is the keyword's
#' pre-event mean.
#'
#' In index mode, the reference is 100.
#'
#' In lift mode, the reference is zero.
#'
#' ## Peak markers
#'
#' When `show_peak = TRUE`, the event-period peak
#' identified by [event_analysis()] is highlighted.
#'
#' Peak dates are taken from the event summary rather
#' than independently recalculated.
#'
#' Peaks with missing or non-finite plotting coordinates
#' are not displayed.
#'
#' ## Axis scaling
#'
#' Keywords are displayed on common axes by default.
#'
#' Faceted panels also use common scales unless
#' `free_y = TRUE`.
#'
#' Independent vertical scales facilitate within-keyword
#' interpretation but limit direct visual comparisons
#' of magnitude across panels.
#'
#' ## Temporal resolution
#'
#' Monthly, weekly, daily, hourly, minute, and
#' subminute observation frequencies are supported.
#'
#' Window durations and timestamp labels are adapted
#' to the observation frequency.
#'
#' Timestamps are displayed using the timezone
#' specified in the event configuration.
#'
#' ## Missing observations
#'
#' Non-finite plotting values are treated as missing.
#' Missing observations interrupt plotted lines.
#'
#' The function uses the observation grid supplied by
#' [event_analysis()] without additional interpolation,
#' imputation, or grid completion.
#'
#' ## Interpretation
#'
#' Event-related lift describes deviations from a
#' fixed historical baseline.
#'
#' It is not a causal estimate of event impact.
#' Seasonality, underlying trends, concurrent events,
#' and other influences may contribute to the
#' observed deviations.
#'
#' @return A ggplot object that can be further customized
#'   using ggplot2 layers, scales, labels, and themes.
#'
#' @seealso [event_analysis()], [detect_anomalies()],
#'   [plot_anomalies()], [plot_interest()]
#'
#' @examples
#' data <- data.frame(
#'   date = seq(
#'     as.Date("2024-01-01"),
#'     by = "day",
#'     length.out = 30
#'   ),
#'   keyword = "BMW",
#'   hits_calibrated = c(
#'     rep(50, 10),
#'     75, 100, 75,
#'     rep(60, 17)
#'   )
#' )
#'
#' event <- event_analysis(
#'   data,
#'   event_start = "2024-01-11",
#'   event_end = "2024-01-13",
#'   pre_periods = 5,
#'   post_periods = 5,
#'   event_name = "Example Event"
#' )
#'
#' plot_event(event, show_peak = TRUE)
#'
#' plot_event(event, metric = "lift")
#'
#' @export
plot_event <- function(
  data,
  keywords = NULL,
  metric = c("interest", "index", "lift"),
  facet = FALSE,
  free_y = FALSE,
  show_peak = FALSE,
  shade_post = TRUE,
  colors = NULL,
  title = NULL,
  subtitle = NULL,
  y_label = NULL,
  linewidth = 0.8
) {
  metric <- match.arg(metric)

  # VALIDATE INPUTS ----------------------------------------------------

  if (
    !is.list(data) ||
      !all(c("summary", "data", "config") %in% names(data)) ||
      !is.data.frame(data$data) ||
      !is.data.frame(data$summary) ||
      !is.list(data$config)
  ) {
    stop(
      "data must be the output of event_analysis().",
      call. = FALSE
    )
  }

  config <- data$config

  event_summary <- data$summary |>
    dplyr::ungroup()

  plot_data <- data$data |>
    dplyr::ungroup()

  required_cols <- c(
    "date",
    "keyword",
    "observed",
    "baseline_mean",
    "relative_deviation"
  )

  if (!all(required_cols %in% names(plot_data))) {
    stop(
      "Missing required columns: ",
      paste(
        setdiff(required_cols, names(plot_data)),
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  numeric_cols <- c(
    "observed",
    "baseline_mean",
    "relative_deviation"
  )

  if (
    !all(vapply(
      plot_data[numeric_cols],
      is.numeric,
      logical(1)
    ))
  ) {
    stop(
      "Event measurement columns must be numeric.",
      call. = FALSE
    )
  }

  if (!inherits(plot_data$date, c("Date", "POSIXct"))) {
    stop("date must be Date or POSIXct.", call. = FALSE)
  }

  if (
    anyNA(plot_data$date) ||
      any(!is.finite(as.numeric(plot_data$date))) ||
      anyNA(plot_data$keyword) ||
      any(!nzchar(as.character(plot_data$keyword)))
  ) {
    stop(
      "Dates and keywords must be valid and non-missing.",
      call. = FALSE
    )
  }

  if (
    anyDuplicated(
      plot_data[c("keyword", "date")]
    ) >
      0L
  ) {
    stop(
      "Data must contain one observation per keyword per timestamp.",
      call. = FALSE
    )
  }

  logical_args <- list(
    facet = facet,
    free_y = free_y,
    show_peak = show_peak,
    shade_post = shade_post
  )

  for (arg in names(logical_args)) {
    x <- logical_args[[arg]]

    if (
      !is.logical(x) ||
        length(x) != 1L ||
        is.na(x)
    ) {
      stop(
        arg,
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

  # KEYWORD SELECTION --------------------------------------------------

  plot_data <- plot_data |>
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

  if (nrow(plot_data) == 0L) {
    stop("No observations to plot.", call. = FALSE)
  }

  plot_keywords <- sort(unique(plot_data$keyword))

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
      if (length(colors) < length(plot_keywords)) {
        stop(
          "Insufficient colors for the selected keywords.",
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
          "Named colors must cover all selected keywords.",
          call. = FALSE
        )
      }
    }
  }

  # TEMPORAL CONFIGURATION ---------------------------------------------

  frequency <- config$frequency

  supported_frequencies <- c(
    "monthly",
    "weekly",
    "daily",
    "hourly",
    "minute",
    "subminute"
  )

  if (
    !is.character(frequency) ||
      length(frequency) != 1L ||
      !frequency %in% supported_frequencies
  ) {
    stop(
      "Invalid frequency in event configuration.",
      call. = FALSE
    )
  }

  timezone <- if (is.null(config$timezone)) {
    "UTC"
  } else {
    config$timezone
  }

  if (
    !is.character(timezone) ||
      length(timezone) != 1L ||
      is.na(timezone) ||
      !timezone %in% OlsonNames()
  ) {
    stop(
      "Invalid timezone in event configuration.",
      call. = FALSE
    )
  }

  interval <- config$interval_seconds

  if (frequency != "monthly") {
    if (
      !is.numeric(interval) ||
        length(interval) != 1L ||
        !is.finite(interval) ||
        interval <= 0
    ) {
      stop(
        "Invalid observation interval in event configuration.",
        call. = FALSE
      )
    }
  }

  valid_periods <- function(x) {
    is.numeric(x) &&
      length(x) == 1L &&
      is.finite(x) &&
      x >= 1 &&
      x == floor(x)
  }

  if (
    !valid_periods(config$pre_periods) ||
      !valid_periods(config$post_periods)
  ) {
    stop(
      "Invalid window lengths in event configuration.",
      call. = FALSE
    )
  }

  as_event_timestamp <- function(x) {
    if (
      !inherits(x, c("Date", "POSIXct")) ||
        length(x) != 1L ||
        !is.finite(as.numeric(x))
    ) {
      stop(
        "Invalid timestamp in event configuration.",
        call. = FALSE
      )
    }

    lubridate::with_tz(
      as.POSIXct(x, tz = "UTC"),
      tzone = "UTC"
    )
  }

  next_period <- function(x) {
    x <- as_event_timestamp(x)

    if (frequency == "monthly") {
      return(
        seq(
          from = x,
          by = "month",
          length.out = 2L
        )[2L]
      )
    }

    x + interval
  }

  event_start <- as_event_timestamp(
    config$event_period_start
  )

  event_end <- next_period(
    config$event_period_end
  )

  post_end <- next_period(
    config$analysis_end
  )

  if (
    !is.finite(as.numeric(event_end)) ||
      !is.finite(as.numeric(post_end)) ||
      event_start >= event_end ||
      event_end >= post_end
  ) {
    stop(
      "Invalid event window boundaries.",
      call. = FALSE
    )
  }

  # METRIC CONFIGURATION -----------------------------------------------

  plot_data <- plot_data |>
    dplyr::mutate(
      date = lubridate::with_tz(
        as.POSIXct(date, tz = "UTC"),
        tzone = "UTC"
      ),

      plot_value = switch(
        .env$metric,
        interest = observed,
        index = 100 * (1 + relative_deviation),
        lift = relative_deviation
      ),

      reference = switch(
        .env$metric,
        interest = baseline_mean,
        index = 100,
        lift = 0
      ),

      dplyr::across(
        c(plot_value, reference),
        ~ dplyr::if_else(
          is.finite(.x),
          as.numeric(.x),
          NA_real_
        )
      )
    ) |>
    dplyr::arrange(keyword, date)

  if (!any(is.finite(plot_data$plot_value))) {
    stop(
      "No finite values available for the selected metric.",
      call. = FALSE
    )
  }

  if (is.null(y_label)) {
    y_label <- switch(
      metric,
      interest = "Search interest",
      index = "Search interest index",
      lift = "Lift vs. pre-event baseline"
    )
  }

  formatter <- switch(
    metric,
    interest = scales::label_number(),
    index = scales::label_number(accuracy = 1),
    lift = scales::label_percent(accuracy = 1)
  )

  # BASELINE REFERENCE DATA --------------------------------------------

  reference_data <- plot_data |>
    dplyr::distinct(keyword, reference) |>
    dplyr::filter(is.finite(reference))

  if (
    metric == "interest" &&
      anyDuplicated(reference_data$keyword) > 0L
  ) {
    stop(
      "Each keyword must have a constant pre-event baseline.",
      call. = FALSE
    )
  }

  # PLOT METADATA ------------------------------------------------------

  if (is.null(title)) {
    title <- if (is.null(config$event_name)) {
      "Event Analysis"
    } else {
      config$event_name
    }
  }

  if (is.null(subtitle)) {
    series_label <- if (is.null(config$value)) {
      "Search interest"
    } else {
      switch(
        config$value,
        hits_calibrated = "Observed search interest",
        hits = "Observed search interest",
        observed = "Observed search interest",
        seasonally_adjusted = "Seasonally adjusted search interest",
        trend = "Underlying search trend",
        config$value
      )
    }

    frequency_info <- list(
      frequency = frequency,
      interval_seconds = interval
    )

    subtitle <- paste0(
      series_label,
      " | ",
      format_window(
        config$pre_periods,
        frequency_info
      ),
      " pre / ",
      format_window(
        config$post_periods,
        frequency_info
      ),
      " post"
    )
  }

  intraday <- frequency %in%
    c("hourly", "minute", "subminute")

  x_label <- if (intraday) {
    paste0("Time (", timezone, ")")
  } else {
    "Date"
  }

  caption <- paste0(
    "Blue shading: event window",
    if (shade_post) {
      " | Grey shading: post-event window"
    } else {
      ""
    },
    if (nrow(reference_data) > 0L) {
      " | Dashed line: pre-event baseline"
    } else {
      ""
    }
  )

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

  # POST-EVENT SHADING -------------------------------------------------

  if (shade_post) {
    p <- p +
      ggplot2::annotate(
        "rect",
        xmin = event_end,
        xmax = post_end,
        ymin = -Inf,
        ymax = Inf,
        fill = "grey60",
        alpha = 0.06
      )
  }

  # EVENT SHADING ------------------------------------------------------

  p <- p +
    ggplot2::annotate(
      "rect",
      xmin = event_start,
      xmax = event_end,
      ymin = -Inf,
      ymax = Inf,
      fill = "#3978B5",
      alpha = 0.10
    )

  # BASELINE REFERENCE -------------------------------------------------

  if (metric != "interest") {
    p <- p +
      ggplot2::geom_hline(
        yintercept = if (metric == "index") 100 else 0,
        color = "grey60",
        linetype = "dashed",
        linewidth = 0.5
      )
  } else if (nrow(reference_data) > 0L) {
    if (!facet) {
      p <- p +
        ggplot2::geom_hline(
          data = reference_data,
          ggplot2::aes(
            yintercept = reference,
            color = keyword
          ),
          linetype = "dashed",
          linewidth = 0.5,
          alpha = 0.65,
          show.legend = FALSE
        )
    } else {
      p <- p +
        ggplot2::geom_hline(
          data = reference_data,
          ggplot2::aes(
            yintercept = reference
          ),
          color = "grey60",
          linetype = "dashed",
          linewidth = 0.5
        )
    }
  }

  # EVENT BOUNDARIES ---------------------------------------------------

  p <- p +
    ggplot2::geom_vline(
      xintercept = c(event_start, event_end),
      color = "grey60",
      linetype = "dotted",
      linewidth = 0.5
    )

  # INTEREST SERIES ----------------------------------------------------

  p <- p +
    ggplot2::geom_line(
      linewidth = linewidth,
      na.rm = TRUE
    )

  # PEAK MARKERS -------------------------------------------------------

  if (show_peak) {
    if (
      !all(
        c("keyword", "peak_date") %in%
          names(event_summary)
      )
    ) {
      stop(
        "Event summary must contain keyword and peak_date.",
        call. = FALSE
      )
    }

    if (
      !inherits(
        event_summary$peak_date,
        c("Date", "POSIXct")
      )
    ) {
      stop(
        "peak_date must be Date or POSIXct.",
        call. = FALSE
      )
    }

    peak_data <- event_summary |>
      dplyr::select(keyword, peak_date) |>
      dplyr::mutate(
        keyword = as.character(keyword)
      ) |>
      dplyr::filter(
        keyword %in% .env$plot_keywords
      )

    if (anyDuplicated(peak_data$keyword) > 0L) {
      stop(
        "Event summary must contain one row per keyword.",
        call. = FALSE
      )
    }

    peak_data <- peak_data |>
      dplyr::filter(
        is.finite(as.numeric(peak_date))
      ) |>
      dplyr::mutate(
        peak_date = lubridate::with_tz(
          as.POSIXct(peak_date, tz = "UTC"),
          tzone = "UTC"
        )
      ) |>
      dplyr::inner_join(
        plot_data |>
          dplyr::select(
            keyword,
            date,
            plot_value
          ),
        by = c(
          "keyword",
          "peak_date" = "date"
        ),
        relationship = "one-to-one"
      ) |>
      dplyr::filter(
        is.finite(plot_value)
      )

    if (nrow(peak_data) > 0L) {
      p <- p +
        ggplot2::geom_point(
          data = peak_data,
          ggplot2::aes(
            x = peak_date,
            y = plot_value,
            color = keyword
          ),
          inherit.aes = FALSE,
          size = 2.8,
          show.legend = FALSE
        )
    }
  }

  # TIMESTAMP AXIS -----------------------------------------------------

  date_labels <- switch(
    frequency,
    monthly = "%b %Y",
    weekly = "%b %d",
    daily = "%b %d",
    hourly = "%b %d\n%H:%M",
    minute = "%H:%M",
    subminute = "%H:%M:%S"
  )

  axis_dates <- c(
    plot_data$date,
    event_start,
    event_end,
    if (shade_post) post_end
  )

  multiple_days <- dplyr::n_distinct(
    as.Date(axis_dates, tz = timezone)
  ) >
    1L

  multiple_years <- dplyr::n_distinct(
    format(
      axis_dates,
      "%Y",
      tz = timezone
    )
  ) >
    1L

  if (frequency %in% c("minute", "subminute") && multiple_days) {
    date_labels <- if (frequency == "minute") {
      "%b %d\n%H:%M"
    } else {
      "%b %d\n%H:%M:%S"
    }
  }

  if (multiple_years && frequency != "monthly") {
    date_labels <- switch(
      frequency,
      weekly = "%b %d\n%Y",
      daily = "%b %d\n%Y",
      hourly = "%b %d %Y\n%H:%M",
      minute = "%b %d %Y\n%H:%M",
      subminute = "%b %d %Y\n%H:%M:%S"
    )
  }

  p <- p +
    ggplot2::scale_x_datetime(
      date_labels = date_labels,
      timezone = timezone,
      expand = ggplot2::expansion(
        mult = c(0.01, 0.01)
      )
    ) +
    ggplot2::scale_y_continuous(
      labels = formatter
    )

  # FACETS AND COLORS --------------------------------------------------

  if (facet) {
    p <- p +
      ggplot2::facet_wrap(
        ggplot2::vars(keyword),
        scales = if (free_y) {
          "free_y"
        } else {
          "fixed"
        }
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
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption,
      x = x_label,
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
