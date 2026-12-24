#' Plot Seasonal Search Interest Profiles
#'
#' Visualizes recurring seasonal patterns in search
#' interest using line plots, heatmaps, or day-by-hour
#' calendar heatmaps.
#'
#' @param data A data frame containing `keyword`, `period`,
#'   `frequency`, `method`, `seasonal_effect`,
#'   `relative_effect`, and `seasonal_index`.
#'   Typically returned by [seasonal_profile()].
#' @param keywords Optional character vector specifying
#'   the keywords to display. If NULL, all keywords
#'   are included.
#' @param metric Seasonal metric to display:
#'   `"relative"` for seasonal effects relative to mean
#'   trend, `"absolute"` for effects in the original
#'   measurement units, or `"index"` for seasonal indices
#'   centered on 100.
#' @param facet Logical indicating whether to display
#'   keywords in separate panels. Only applies to
#'   line plots.
#' @param type Visualization type. Either `"line"`,
#'   `"heatmap"`, or `"calendar"`. Calendar plots require
#'   an `hour_of_week` seasonal profile.
#' @param color_limit Positive numeric distance from
#'   the neutral reference value to either endpoint
#'   of the heatmap color scale. If NULL, a
#'   metric-specific default is used.
#'   Ignored for line plots.
#' @param colors Optional character vector of line colors.
#'   Named vectors associate colors with keywords.
#'   Unnamed vectors follow alphabetical keyword order.
#'   Only applies to line plots.
#' @param title Optional plot title. If NULL, a title
#'   is generated from the seasonal frequency.
#' @param subtitle Optional plot subtitle. If NULL,
#'   a subtitle is generated from the estimation
#'   method and available timezone metadata.
#'
#' @details
#' ## Seasonal frequencies
#'
#' Supported seasonal profiles include:
#'
#' - `monthly`: month of year, from 1 to 12.
#' - `weekly`: ISO week of year, from 1 to 53.
#' - `daily`: calendar day of year on a common
#'   leap-year grid, from 1 to 366.
#' - `day_of_week`: Monday through Sunday, from 1 to 7.
#' - `hour_of_day`: hour of day, from 0 to 23.
#' - `hour_of_week`: consecutive hours from Monday
#'   at midnight through Sunday at 23:00, from 0 to 167.
#' - `time_of_day`: intraday bins defined by the
#'   sampling interval in seconds.
#'
#' Only one seasonal frequency and estimation method
#' may be displayed at a time.
#'
#' When available, timezone and sampling interval
#' metadata must be consistent across displayed profiles.
#'
#' ## Seasonal metrics
#'
#' Absolute seasonal effects are expressed in the
#' original measurement units.
#'
#' Relative seasonal effects express the seasonal
#' component as a proportion of the keyword's mean trend.
#'
#' Seasonal indices express the same relative effect
#' on an index scale centered on 100.
#'
#' For example, a relative seasonal effect of 0.15
#' corresponds to a seasonal index of 115.
#'
#' Relative effects and indices are generally more
#' suitable for comparing seasonal patterns across
#' keywords with different underlying interest levels.
#'
#' Absolute effects require a common measurement scale
#' for meaningful cross-keyword comparisons.
#'
#' ## Visualization types
#'
#' Line plots display seasonal effects across the
#' seasonal cycle. A horizontal reference line
#' identifies the neutral seasonal effect.
#'
#' Heatmaps display keywords in rows and seasonal
#' periods in columns.
#'
#' Calendar heatmaps display days of the week in rows
#' and hours of the day in columns. Multiple keywords
#' are displayed in separate panels.
#'
#' ## Heatmap color scales
#'
#' Heatmaps use a symmetric diverging color scale.
#' Blue represents effects below the neutral reference,
#' white represents the neutral reference, and red
#' represents effects above the neutral reference.
#'
#' The default color limits are:
#'
#' - Relative effects: -25 to +25 percent.
#' - Seasonal indices: 75 to 125.
#' - Absolute effects: symmetric limits based on the
#'   largest finite absolute seasonal effect.
#'
#' Values beyond the color limits are displayed using
#' the corresponding endpoint color. The underlying
#' values are not truncated or modified.
#'
#' Fixed color limits facilitate comparisons across
#' independently generated heatmaps. Absolute-effect
#' heatmaps require an explicitly shared `color_limit`
#' for comparable color intensities across plots.
#'
#' ## Missing observations
#'
#' The complete seasonal grid is constructed for
#' each displayed keyword.
#'
#' Missing and non-finite seasonal effects are
#' represented as NA. Missing bins interrupt line
#' plots and appear grey in heatmaps.
#'
#' No interpolation or imputation is performed.
#'
#' ## Observation counts
#'
#' When the `n` column is available, the plot caption
#' reports the range of observation counts across
#' bins with finite seasonal effects.
#'
#' These counts describe contributing observations,
#' not independent seasonal cycles or effective
#' statistical sample sizes.
#'
#' ## Interpretation
#'
#' Seasonal profiles describe estimated recurring
#' patterns in search interest. They do not establish
#' statistical significance or causal effects.
#'
#' @return A ggplot object that can be further customized
#'   using ggplot2 layers, scales, labels, and themes.
#'
#' @seealso [seasonal_profile()], [seasonal_summary()],
#'   [decompose_trends()], [plot_decomposition()],
#'   [plot_trend()]
#'
#' @examples
#' t <- seq_len(156)
#'
#' data <- data.frame(
#'   date = seq(
#'     as.Date("2022-01-02"),
#'     by = "week",
#'     length.out = length(t)
#'   ),
#'   keyword = "BMW",
#'   hits_calibrated = 50 + 0.1 * t +
#'     5 * sin(2 * pi * t / 52)
#' )
#'
#' profile <- data |>
#'   decompose_trends() |>
#'   seasonal_profile()
#'
#' plot_seasonal_profile(profile)
#'
#' plot_seasonal_profile(
#'   profile,
#'   type = "heatmap",
#'   metric = "index"
#' )
#'
#' @export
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

  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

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
      paste(
        setdiff(required_cols, names(data)),
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  numeric_cols <- c(
    "period",
    "seasonal_effect",
    "relative_effect",
    "seasonal_index"
  )

  if (
    !all(vapply(
      data[numeric_cols],
      is.numeric,
      logical(1)
    ))
  ) {
    stop(
      "Seasonal periods and effects must be numeric.",
      call. = FALSE
    )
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

  if (
    !is.logical(facet) ||
      length(facet) != 1L ||
      is.na(facet)
  ) {
    stop("facet must be TRUE or FALSE.", call. = FALSE)
  }

  data <- data |>
    dplyr::ungroup() |>
    dplyr::mutate(
      keyword = as.character(keyword),
      frequency = as.character(frequency),
      method = as.character(method)
    )

  # KEYWORD SELECTION --------------------------------------------------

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
      data$keyword
    )

    if (length(unknown_keywords) > 0L) {
      stop(
        "Unknown keywords: ",
        paste(unknown_keywords, collapse = ", "),
        call. = FALSE
      )
    }

    data <- data |>
      dplyr::filter(
        keyword %in% .env$keywords
      )
  }

  if (nrow(data) == 0L) {
    stop("No observations to plot.", call. = FALSE)
  }

  # VALIDATE PROFILE METADATA ------------------------------------------

  if (
    anyNA(data$frequency) ||
      anyNA(data$method) ||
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

  if (!method %in% c("median", "stl")) {
    stop(
      "Unsupported seasonal estimation method.",
      call. = FALSE
    )
  }

  if (type == "calendar" && frequency != "hour_of_week") {
    stop(
      "Calendar plots require an hour_of_week profile.",
      call. = FALSE
    )
  }

  for (column in c("timezone", "interval_seconds")) {
    if (column %in% names(data)) {
      if (dplyr::n_distinct(data[[column]]) > 1L) {
        stop(
          "Inconsistent profile metadata: ",
          column,
          ".",
          call. = FALSE
        )
      }
    }
  }

  if ("n" %in% names(data)) {
    if (
      !is.numeric(data$n) ||
        any(
          !is.na(data$n) &
            (!is.finite(data$n) |
              data$n < 0 |
              data$n != floor(data$n))
        )
    ) {
      stop(
        "Observation counts must be non-negative integers or NA.",
        call. = FALSE
      )
    }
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
      plot_value = dplyr::if_else(
        is.finite(.data[[value]]),
        as.numeric(.data[[value]]),
        NA_real_
      )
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
        !is.numeric(interval) ||
          length(interval) != 1L ||
          !is.finite(interval) ||
          interval <= 0 ||
          interval >= 86400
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

  # VALIDATE SEASONAL PERIODS ------------------------------------------

  if (
    any(!is.finite(data$period)) ||
      any(data$period != floor(data$period)) ||
      any(data$period < axis_info$limits[1]) ||
      any(data$period > axis_info$limits[2])
  ) {
    stop(
      "Invalid seasonal periods for the selected frequency.",
      call. = FALSE
    )
  }

  # VALIDATE LINE COLORS -----------------------------------------------

  if (type == "line" && !is.null(colors)) {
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

    plot_keywords <- sort(unique(data$keyword))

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
    stl = "STL seasonal component"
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
      "color_limit must be a positive finite number.",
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
      sort(unique(plot_data$keyword))
    } else {
      unique(keywords)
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
