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
      !all(c("summary", "data", "config") %in% names(data))
  ) {
    stop(
      "data must be the output of event_analysis().",
      call. = FALSE
    )
  }

  config <- data$config
  event_summary <- data$summary
  plot_data <- data$data

  if (!is.null(keywords)) {
    plot_data <- plot_data |>
      dplyr::filter(keyword %in% keywords)

    event_summary <- event_summary |>
      dplyr::filter(keyword %in% keywords)
  }

  if (nrow(plot_data) == 0L) {
    stop("No observations to plot.", call. = FALSE)
  }

  # TEMPORAL CONFIGURATION ---------------------------------------------

  frequency <- config$frequency

  timezone <- if (is.null(config$timezone)) {
    "UTC"
  } else {
    config$timezone
  }

  interval <- config$interval_seconds

  next_period <- function(x) {
    x <- as.POSIXct(x, tz = "UTC")

    if (frequency == "monthly") {
      return(
        seq(
          from = x,
          by = "month",
          length.out = 2L
        )[2L]
      )
    }

    if (
      is.null(interval) ||
        !is.finite(interval) ||
        interval <= 0
    ) {
      stop(
        "Invalid observation interval in event configuration.",
        call. = FALSE
      )
    }

    x + interval
  }

  event_start <- as.POSIXct(
    config$event_period_start,
    tz = "UTC"
  )

  event_end <- next_period(
    config$event_period_end
  )

  post_end <- next_period(
    config$analysis_end
  )

  # METRIC CONFIGURATION -----------------------------------------------

  plot_data <- plot_data |>
    dplyr::ungroup() |>
    dplyr::mutate(
      date = as.POSIXct(date, tz = "UTC"),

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

  # FREQUENCY-AWARE LABELS ----------------------------------------------

  period_unit <- switch(
    frequency,
    monthly = "month",
    weekly = "week",
    daily = "day",
    hourly = "hour",
    minute = "minute",
    subminute = "observation",
    "observation"
  )

  format_window <- function(n) {
    if (frequency %in% c("hourly", "minute", "subminute")) {
      seconds <- n * interval

      if (seconds %% 86400 == 0) {
        amount <- seconds / 86400
        unit <- "day"
      } else if (seconds %% 3600 == 0) {
        amount <- seconds / 3600
        unit <- "hour"
      } else if (seconds %% 60 == 0) {
        amount <- seconds / 60
        unit <- "minute"
      } else {
        amount <- seconds
        unit <- "second"
      }
    } else {
      amount <- n
      unit <- period_unit
    }

    paste(
      amount,
      paste0(
        unit,
        if (amount != 1) "s" else ""
      )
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
    series_label <- switch(
      config$value,
      hits_calibrated = "Observed search interest",
      hits = "Observed search interest",
      observed = "Observed search interest",
      seasonally_adjusted = "Seasonally adjusted search interest",
      trend = "Underlying search trend",
      config$value
    )

    subtitle <- paste0(
      series_label,
      " | ",
      format_window(config$pre_periods),
      " pre / ",
      format_window(config$post_periods),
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
    " | Dashed line: pre-event baseline"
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

  reference_data <- plot_data |>
    dplyr::distinct(
      keyword,
      reference
    ) |>
    dplyr::filter(
      is.finite(reference)
    )

  if (metric == "interest" && !facet) {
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

  # EVENT BOUNDARIES ---------------------------------------------------

  p <- p +
    ggplot2::geom_vline(
      xintercept = as.numeric(
        c(event_start, event_end)
      ),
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
    peak_data <- event_summary |>
      dplyr::select(
        keyword,
        peak_date
      ) |>
      dplyr::filter(
        !is.na(peak_date)
      ) |>
      dplyr::mutate(
        peak_date = as.POSIXct(
          peak_date,
          tz = "UTC"
        )
      ) |>
      dplyr::inner_join(
        plot_data,
        by = c(
          "keyword",
          "peak_date" = "date"
        ),
        relationship = "one-to-one"
      )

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

  # TIMESTAMP AXIS -----------------------------------------------------

  date_labels <- switch(
    frequency,
    monthly = "%b %Y",
    weekly = "%b %d",
    daily = "%b %d",
    hourly = "%b %d\n%H:%M",
    minute = "%H:%M",
    subminute = "%H:%M:%S",
    "%b %d"
  )

  # Include dates when a minute-level event crosses midnight.

  if (
    frequency %in%
      c("minute", "subminute") &&
      dplyr::n_distinct(
        as.Date(plot_data$date, tz = timezone)
      ) >
        1L
  ) {
    date_labels <- if (frequency == "minute") {
      "%b %d\n%H:%M"
    } else {
      "%b %d\n%H:%M:%S"
    }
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
