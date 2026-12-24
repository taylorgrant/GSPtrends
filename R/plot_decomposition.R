#' Plot Search Interest Decomposition
#'
#' Visualizes the observed, trend, seasonal, and
#' remainder components of decomposed search interest.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   `observed`, `trend`, `seasonal`, and `remainder`.
#'   Typically returned by [decompose_trends()].
#' @param keywords Optional character vector specifying
#'   the keywords to display. If NULL, all keywords
#'   are included.
#' @param percent Logical indicating whether to format
#'   the vertical axes as percentages. Only appropriate
#'   when the decomposition components are expressed
#'   as proportions.
#'
#' @details
#' ## Decomposition components
#'
#' The visualization displays four components:
#'
#' - Observed: the original input series.
#' - Trend: the estimated underlying trend.
#' - Seasonal: the estimated recurring seasonal component.
#' - Remainder: variation not explained by the trend
#'   and seasonal components.
#'
#' Components are displayed in rows and keywords
#' are displayed in columns.
#'
#' ## Axis scaling
#'
#' Each component has an independent vertical axis
#' scale, shared across all displayed keywords.
#'
#' This allows comparisons between keywords within
#' a component while accommodating differences in
#' magnitude between components.
#'
#' Vertical distances should not be compared directly
#' across component rows because their scales differ.
#'
#' ## Percentage formatting
#'
#' Setting `percent = TRUE` formats values as
#' percentages without changing the underlying data.
#'
#' For example, a seasonal component of 0.02 is
#' displayed as 2 percent.
#'
#' This option is appropriate for decomposition of
#' proportional measures such as share of search.
#'
#' It does not convert interest values into percentage
#' deviations from the trend or calculate relative
#' contributions to observed interest.
#'
#' ## Missing observations
#'
#' Non-finite component values are treated as missing.
#' Explicit missing observations interrupt plotted lines.
#'
#' Absent timestamps are not automatically inserted,
#' so lines may connect observations across missing
#' periods.
#'
#' No interpolation, imputation, or decomposition
#' is performed by this function.
#'
#' ## Interpretation
#'
#' STL decomposition is retrospective. Estimated trend
#' and seasonal components may change when additional
#' observations become available, particularly near
#' the endpoints of the series.
#'
#' Remainder values represent unexplained variation,
#' not necessarily measurement error or statistically
#' significant anomalies.
#'
#' @return A ggplot object that can be further customized
#'   using ggplot2 layers, scales, labels, and themes.
#'
#' @seealso [decompose_trends()], [decomposition_summary()],
#'   [plot_trend()], [plot_seasonal_profile()],
#'   [plot_anomalies()]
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
#' decomposition <- decompose_trends(data)
#'
#' plot_decomposition(decomposition)
#'
#' @export
plot_decomposition <- function(
  data,
  keywords = NULL,
  percent = FALSE
) {
  # VALIDATE INPUTS ----------------------------------------------------

  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

  component_cols <- c(
    "observed",
    "trend",
    "seasonal",
    "remainder"
  )

  required_cols <- c(
    "date",
    "keyword",
    component_cols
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

  if (
    !all(vapply(
      data[component_cols],
      is.numeric,
      logical(1)
    ))
  ) {
    stop(
      "Decomposition components must be numeric.",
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
    tidyr::pivot_longer(
      cols = dplyr::all_of(component_cols),
      names_to = "component",
      values_to = "value"
    ) |>
    dplyr::mutate(
      component = factor(
        component,
        levels = c(
          "observed",
          "trend",
          "seasonal",
          "remainder"
        ),
        labels = c(
          "Observed",
          "Trend",
          "Seasonal",
          "Remainder"
        )
      ),
      value = dplyr::if_else(
        is.finite(value),
        as.numeric(value),
        NA_real_
      )
    ) |>
    dplyr::arrange(
      keyword,
      component,
      date
    )

  if (!any(is.finite(plot_data$value))) {
    stop(
      "No finite observations to plot.",
      call. = FALSE
    )
  }

  # BASE PLOT ----------------------------------------------------------

  p <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = date,
      y = value
    )
  ) +
    ggplot2::geom_line(
      linewidth = 0.5,
      na.rm = TRUE
    ) +
    ggplot2::facet_grid(
      component ~ keyword,
      scales = "free_y"
    ) +
    ggplot2::labs(
      title = "Search Interest Decomposition",
      x = NULL,
      y = NULL
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank()
    )

  # AXIS FORMATTING ----------------------------------------------------

  if (percent) {
    p <- p +
      ggplot2::scale_y_continuous(
        labels = scales::label_percent()
      )
  }

  p
}
