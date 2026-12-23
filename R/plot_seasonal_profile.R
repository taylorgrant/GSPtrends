plot_seasonal_profile <- function(
  data,
  keywords = NULL,
  metric = c("relative", "absolute", "index"),
  facet = FALSE,
  type = c("line", "heatmap", "calendar"),
  color_limit = NULL,
  colors = NULL,
  title = NULL,
  subtitle = NULL
) {
  metric <- match.arg(metric)
  type <- match.arg(type)

  # VALIDATE INPUTS ----------------------------------------------------

  required_cols <- c(
    "keyword",
    "period",
    "frequency",
    "method",
    "seasonal_effect",
    "relative_effect",
    "seasonal_index"
  )

  if (!all(required_cols %in% names(data))) {
    stop(
      "Missing required columns: ",
      paste(setdiff(required_cols, names(data)), collapse = ", "),
      call. = FALSE
    )
  }

  data <- dplyr::ungroup(data)

  if (!is.null(keywords)) {
    data <- data |>
      dplyr::filter(keyword %in% keywords)
  }

  if (nrow(data) == 0L) {
    stop("No observations to plot.", call. = FALSE)
  }

  if (
    dplyr::n_distinct(data$frequency) != 1L ||
      dplyr::n_distinct(data$method) != 1L
  ) {
    stop(
      "Plot one seasonal frequency and method at a time.",
      call. = FALSE
    )
  }

  if (anyDuplicated(data[c("keyword", "period")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per seasonal period.",
      call. = FALSE
    )
  }

  frequency <- unique(data$frequency)
  method <- unique(data$method)

  if (type == "calendar" && frequency != "hour_of_week") {
    stop(
      "Calendar plots require an hour_of_week profile.",
      call. = FALSE
    )
  }

  # METRIC CONFIGURATION -----------------------------------------------

  value <- switch(
    metric,
    relative = "relative_effect",
    absolute = "seasonal_effect",
    index = "seasonal_index"
  )

  reference <- switch(
    metric,
    relative = 0,
    absolute = 0,
    index = 100
  )

  y_label <- switch(
    metric,
    relative = "Relative seasonal effect",
    absolute = "Seasonal effect",
    index = "Seasonal index"
  )

  formatter <- switch(
    metric,
    relative = scales::label_percent(accuracy = 1),
    absolute = scales::label_number(accuracy = 0.1),
    index = scales::label_number(accuracy = 1)
  )

  data <- data |>
    dplyr::mutate(
      plot_value = .data[[value]]
    ) |>
    dplyr::arrange(keyword, period)

  if (!any(is.finite(data$plot_value))) {
    stop(
      "No finite seasonal effects to plot.",
      call. = FALSE
    )
  }

  # SEASONAL AXIS CONFIGURATION ----------------------------------------

  day_labels <- c(
    "Mon",
    "Tue",
    "Wed",
    "Thu",
    "Fri",
    "Sat",
    "Sun"
  )

  month_starts <- as.integer(
    format(
      seq.Date(
        as.Date("2000-01-01"),
        by = "month",
        length.out = 12
      ),
      "%j"
    )
  )

  axis_info <- switch(
    frequency,

    monthly = list(
      breaks = 1:12,
      labels = month.abb,
      limits = c(1, 12),
      name = "Month of year"
    ),

    weekly = list(
      breaks = seq(1, 53, by = 4),
      labels = paste0("W", seq(1, 53, by = 4)),
      limits = c(1, 53),
      name = "Week of year"
    ),

    daily = list(
      breaks = month_starts,
      labels = month.abb,
      limits = c(1, 366),
      name = "Day of year"
    ),

    day_of_week = list(
      breaks = 1:7,
      labels = day_labels,
      limits = c(1, 7),
      name = "Day of week"
    ),

    hour_of_day = list(
      breaks = seq(0, 23, by = 3),
      labels = sprintf(
        "%02d:00",
        seq(0, 23, by = 3)
      ),
      limits = c(0, 23),
      name = "Hour of day"
    ),

    hour_of_week = list(
      breaks = seq(0, 144, by = 24),
      labels = day_labels,
      limits = c(0, 167),
      name = "Hour of week"
    ),

    time_of_day = {
      if (!"interval_seconds" %in% names(data)) {
        stop(
          "time_of_day profiles require interval_seconds.",
          call. = FALSE
        )
      }

      interval <- unique(data$interval_seconds)

      if (
        length(interval) != 1L ||
          !is.finite(interval) ||
          interval <= 0
      ) {
        stop(
          "Invalid sampling interval.",
          call. = FALSE
        )
      }

      hours <- seq(0, 21, by = 3)

      list(
        breaks = hours * 3600 / interval,
        labels = sprintf("%02d:00", hours),
        limits = c(
          0,
          ceiling(86400 / interval) - 1
        ),
        name = "Time of day"
      )
    },

    stop("Unsupported seasonal frequency.", call. = FALSE)
  )

  # PLOT METADATA ------------------------------------------------------

  profile_label <- switch(
    frequency,
    monthly = "Monthly",
    weekly = "Weekly",
    daily = "Daily",
    day_of_week = "Day-of-Week",
    hour_of_day = "Intraday",
    hour_of_week = "Hour-of-Week",
    time_of_day = "Intraday"
  )

  method_label <- switch(
    method,
    median = "Median detrended search interest",
    stl = "STL seasonal component",
    method
  )

  if (is.null(title)) {
    title <- paste(
      profile_label,
      "Seasonal Profile"
    )
  }

  if (is.null(subtitle)) {
    subtitle <- method_label

    if (
      frequency %in%
        c(
          "hour_of_day",
          "hour_of_week",
          "time_of_day",
          "day_of_week"
        ) &&
        "timezone" %in% names(data)
    ) {
      timezone <- unique(data$timezone)

      if (length(timezone) == 1L && !is.na(timezone)) {
        subtitle <- paste(
          subtitle,
          timezone,
          sep = " | "
        )
      }
    }
  }

  caption <- NULL

  if ("n" %in% names(data)) {
    counts <- data$n[is.finite(data$plot_value)]

    counts <- counts[is.finite(counts)]

    if (length(counts) > 0L) {
      caption <- paste0(
        "Observations per seasonal bin: ",
        min(counts),
        if (min(counts) != max(counts)) {
          paste0("\u2013", max(counts))
        } else {
          ""
        }
      )

      if (min(counts) < 2L) {
        caption <- paste0(
          caption,
          ". Some bins have no repeated observations."
        )
      }
    }
  }

  # COMPLETE SEASONAL GRID ---------------------------------------------

  plot_data <- data |>
    dplyr::select(keyword, period, plot_value) |>
    tidyr::complete(
      keyword,
      period = seq(
        axis_info$limits[1],
        axis_info$limits[2],
        by = 1
      )
    ) |>
    dplyr::arrange(keyword, period)

  # LINE PLOT ----------------------------------------------------------

  if (type == "line") {
    p <- ggplot2::ggplot(
      plot_data,
      ggplot2::aes(
        x = period,
        y = plot_value,
        color = keyword,
        group = keyword
      )
    ) +
      ggplot2::geom_hline(
        yintercept = reference,
        color = "grey60",
        linetype = "dashed",
        linewidth = 0.5
      ) +
      ggplot2::geom_line(
        linewidth = 0.8,
        na.rm = TRUE
      ) +
      ggplot2::scale_x_continuous(
        breaks = axis_info$breaks,
        labels = axis_info$labels,
        limits = axis_info$limits
      ) +
      ggplot2::scale_y_continuous(
        labels = formatter
      ) +
      ggplot2::labs(
        title = title,
        subtitle = subtitle,
        caption = caption,
        x = axis_info$name,
        y = y_label,
        color = NULL
      )

    if (
      frequency %in%
        c(
          "monthly",
          "day_of_week",
          "hour_of_day"
        )
    ) {
      p <- p +
        ggplot2::geom_point(
          size = 1.8,
          na.rm = TRUE
        )
    }

    if (!is.null(colors)) {
      p <- p +
        ggplot2::scale_color_manual(
          values = colors
        )
    }

    if (facet) {
      p <- p +
        ggplot2::facet_wrap(
          ggplot2::vars(keyword)
        ) +
        ggplot2::guides(color = "none")
    }

    return(
      p +
        ggplot2::theme_minimal() +
        ggplot2::theme(
          legend.position = "bottom",
          panel.grid.minor = ggplot2::element_blank(),
          plot.title.position = "plot"
        )
    )
  }

  # HEATMAP COLOR SCALE ------------------------------------------------

  if (is.null(color_limit)) {
    color_limit <- switch(
      metric,
      relative = 0.25,
      index = 25,
      absolute = max(
        abs(data$plot_value - reference),
        na.rm = TRUE
      )
    )

    if (color_limit == 0) {
      color_limit <- 1
    }
  }

  if (
    !is.numeric(color_limit) ||
      length(color_limit) != 1L ||
      !is.finite(color_limit) ||
      color_limit <= 0
  ) {
    stop(
      "color_limit must be a positive number.",
      call. = FALSE
    )
  }

  fill_scale <- ggplot2::scale_fill_gradient2(
    low = "#3978B5",
    mid = "white",
    high = "#B53A3A",
    midpoint = reference,
    limits = reference + c(-color_limit, color_limit),
    oob = scales::squish,
    na.value = "grey90",
    labels = formatter,
    name = y_label
  )

  # STANDARD HEATMAP ---------------------------------------------------

  if (type == "heatmap") {
    keyword_levels <- if (is.null(keywords)) {
      sort(unique(as.character(plot_data$keyword)))
    } else {
      intersect(
        keywords,
        unique(as.character(plot_data$keyword))
      )
    }

    plot_data <- plot_data |>
      dplyr::mutate(
        keyword = factor(
          keyword,
          levels = rev(keyword_levels)
        )
      )

    p <- ggplot2::ggplot(
      plot_data,
      ggplot2::aes(
        x = period,
        y = keyword,
        fill = plot_value
      )
    ) +
      ggplot2::geom_tile() +
      ggplot2::scale_x_continuous(
        breaks = axis_info$breaks,
        labels = axis_info$labels,
        limits = axis_info$limits + c(-0.5, 0.5),
        expand = c(0, 0)
      ) +
      ggplot2::labs(
        x = axis_info$name,
        y = NULL
      )
  }

  # DAY-BY-HOUR CALENDAR HEATMAP ----------------------------------------

  if (type == "calendar") {
    plot_data <- plot_data |>
      dplyr::mutate(
        day = factor(
          period %/% 24 + 1L,
          levels = 7:1,
          labels = rev(day_labels)
        ),
        hour = period %% 24
      )

    p <- ggplot2::ggplot(
      plot_data,
      ggplot2::aes(
        x = hour,
        y = day,
        fill = plot_value
      )
    ) +
      ggplot2::geom_tile(
        color = "white",
        linewidth = 0.2
      ) +
      ggplot2::scale_x_continuous(
        breaks = seq(0, 23, by = 3),
        labels = sprintf(
          "%02d:00",
          seq(0, 23, by = 3)
        ),
        limits = c(-0.5, 23.5),
        expand = c(0, 0)
      ) +
      ggplot2::coord_fixed() +
      ggplot2::labs(
        x = "Hour of day",
        y = NULL
      )

    if (dplyr::n_distinct(plot_data$keyword) > 1L) {
      p <- p +
        ggplot2::facet_wrap(
          ggplot2::vars(keyword)
        )
    }
  }

  # FINAL HEATMAP THEME ------------------------------------------------

  p +
    fill_scale +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_colorbar(
        barwidth = grid::unit(45, "mm"),
        barheight = grid::unit(3, "mm"),
        title.position = "top"
      )
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      legend.position = "bottom",
      plot.title.position = "plot",
      axis.ticks = ggplot2::element_blank()
    )
}
