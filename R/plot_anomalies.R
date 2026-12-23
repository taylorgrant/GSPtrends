#' Plot Search Interest Anomalies
#'
#' Visualizes detected search interest anomalies using
#' observed and expected interest or relative deviations
#' from expected interest.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   `observed`, `expected`, `anomaly`,
#'   `anomaly_direction`, and `relative_deviation`.
#'   Typically returned by [detect_anomalies()].
#' @param keywords Optional character vector specifying
#'   the keywords to display. If NULL, all keywords
#'   are included.
#' @param direction Anomaly direction to highlight.
#'   Either `"both"`, `"positive"`, or `"negative"`.
#' @param percent Logical indicating whether to display
#'   relative deviations from expected interest rather
#'   than observed and expected interest levels.
#'
#' @details
#' ## Observed and expected interest
#'
#' By default, the plot displays observed interest
#' in grey and expected interest in blue.
#'
#' Expected interest represents the sum of the estimated
#' trend and seasonal components.
#'
#' Positive anomalies are highlighted in green and
#' negative anomalies in red.
#'
#' ## Relative deviation
#'
#' Setting `percent = TRUE` displays the supplied
#' relative deviation from expected interest:
#'
#' \deqn{d_t = y_t / \hat{y}_t - 1}
#'
#' where observed interest is represented by
#' \eqn{y_t} and expected interest by \eqn{\hat{y}_t}.
#'
#' A horizontal reference line at zero represents
#' observed interest equal to expected interest.
#'
#' Relative deviations are undefined when expected
#' interest is zero or negative.
#'
#' Unlike percentage formatting in [plot_trend()],
#' this option changes the plotted metric rather than
#' simply changing the axis labels.
#'
#' ## Anomaly classification
#'
#' Anomaly classifications are taken directly from
#' the supplied data.
#'
#' The function does not recompute anomaly scores,
#' thresholds, or anomaly directions.
#'
#' Anomaly classification is based on standardized
#' remainders rather than relative deviations from
#' expected interest.
#'
#' Selecting an anomaly direction changes only the
#' highlighted points. All observations remain in
#' the underlying time series.
#'
#' Series without detected anomalies are displayed
#' without anomaly markers.
#'
#' ## Axis scaling
#'
#' Keywords are displayed in separate panels with
#' independent vertical axis scales.
#'
#' This facilitates examination of anomalies within
#' keywords but limits direct visual comparison of
#' anomaly magnitudes across panels.
#'
#' ## Missing observations
#'
#' Non-finite numeric values are treated as missing.
#' Missing anomaly classifications are not highlighted.
#'
#' Explicit missing observations interrupt plotted
#' lines. Absent timestamps are not automatically
#' inserted.
#'
#' Anomalies with undefined values for the selected
#' plotting metric are not displayed as points.
#'
#' ## Interpretation
#'
#' Detected anomalies represent unusual deviations
#' relative to the estimated remainder distribution.
#'
#' They do not necessarily represent statistically
#' significant events or causal effects.
#'
#' Because the underlying decomposition is retrospective,
#' anomaly classifications may change when additional
#' observations become available.
#'
#' @return A ggplot object that can be further customized
#'   using ggplot2 layers, scales, labels, and themes.
#'
#' @seealso [detect_anomalies()], [summarise_anomalies()],
#'   [decompose_trends()], [plot_decomposition()],
#'   [plot_trend()], [event_analysis()]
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
#'     5 * sin(2 * pi * t / 52) +
#'     cos(2 * pi * t / 4)
#' )
#'
#' data$hits_calibrated[100] <-
#'   data$hits_calibrated[100] + 20
#'
#' anomalies <- data |>
#'   decompose_trends() |>
#'   detect_anomalies()
#'
#' plot_anomalies(anomalies)
#'
#' plot_anomalies(
#'   anomalies,
#'   direction = "positive",
#'   percent = TRUE
#' )
#'
#' @export
plot_anomalies <- function(
  data,
  keywords = NULL,
  direction = c("both", "positive", "negative"),
  percent = FALSE
) {
  direction <- match.arg(direction)

  # VALIDATE INPUTS ----------------------------------------------------

  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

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
      paste(
        setdiff(required_cols, names(data)),
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  numeric_cols <- c(
    "observed",
    "expected",
    "relative_deviation"
  )

  if (
    !all(vapply(
      data[numeric_cols],
      is.numeric,
      logical(1)
    ))
  ) {
    stop(
      "Anomaly measurement columns must be numeric.",
      call. = FALSE
    )
  }

  if (!inherits(data$date, c("Date", "POSIXct"))) {
    stop("date must be Date or POSIXct.", call. = FALSE)
  }

  if (
    anyNA(data$date) ||
      any(!is.finite(as.numeric(data$date))) ||
      anyNA(data$keyword) ||
      any(!nzchar(as.character(data$keyword)))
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

  if (!is.logical(data$anomaly)) {
    stop("anomaly must be logical.", call. = FALSE)
  }

  if (
    !is.character(data$anomaly_direction) ||
      any(
        !is.na(data$anomaly_direction) &
          !data$anomaly_direction %in%
            c("positive", "negative", "none")
      )
  ) {
    stop(
      "Invalid anomaly_direction values.",
      call. = FALSE
    )
  }

  flagged <- which(data$anomaly %in% TRUE)

  if (
    any(
      !data$anomaly_direction[flagged] %in%
        c("positive", "negative")
    )
  ) {
    stop(
      "Flagged anomalies must have a positive or negative direction.",
      call. = FALSE
    )
  }

  if (
    !is.logical(percent) ||
      length(percent) != 1L ||
      is.na(percent)
  ) {
    stop(
      "percent must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  # PREPARE PLOT DATA --------------------------------------------------

  plot_data <- data |>
    dplyr::ungroup() |>
    dplyr::select(
      dplyr::all_of(required_cols)
    ) |>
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

  plot_data <- plot_data |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(numeric_cols),
        ~ dplyr::if_else(
          is.finite(.x),
          as.numeric(.x),
          NA_real_
        )
      )
    ) |>
    dplyr::arrange(keyword, date)

  # VALIDATE PLOTTABLE VALUES ------------------------------------------

  has_values <- if (percent) {
    any(is.finite(plot_data$relative_deviation))
  } else {
    any(is.finite(plot_data$observed)) ||
      any(is.finite(plot_data$expected))
  }

  if (!has_values) {
    stop(
      "No finite observations to plot.",
      call. = FALSE
    )
  }

  # IDENTIFY ANOMALY POINTS --------------------------------------------

  anomaly_data <- plot_data |>
    dplyr::filter(
      anomaly %in% TRUE,
      anomaly_direction %in% c("positive", "negative")
    )

  if (direction != "both") {
    anomaly_data <- anomaly_data |>
      dplyr::filter(
        anomaly_direction == .env$direction
      )
  }

  point_value <- if (percent) {
    "relative_deviation"
  } else {
    "observed"
  }

  anomaly_data <- anomaly_data |>
    dplyr::filter(
      is.finite(.data[[point_value]])
    )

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
      limits = c("positive", "negative"),
      breaks = c("positive", "negative"),
      labels = c(
        positive = "Positive",
        negative = "Negative"
      ),
      guide = if (nrow(anomaly_data) == 0L) {
        "none"
      } else {
        "legend"
      }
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
