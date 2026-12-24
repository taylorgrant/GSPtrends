#' Plot Underlying Search Interest Trends
#'
#' Visualizes estimated underlying search interest trends
#' across keywords or compares observed, seasonally adjusted,
#' and trend components within individual keywords.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   and `trend`. Components mode additionally requires
#'   `observed` and `seasonally_adjusted`.
#'   Typically returned by [decompose_trends()].
#' @param keywords Optional character vector specifying
#'   the keywords to display. If NULL, all keywords
#'   are included.
#' @param mode Visualization mode. `"overlay"` displays
#'   trend components for all selected keywords on a
#'   common axis. `"components"` displays observed,
#'   seasonally adjusted, and trend components in
#'   separate keyword panels.
#' @param percent Logical indicating whether to format
#'   the vertical axis as percentages and label the
#'   measure as share of search. Only appropriate when
#'   the underlying data represent share proportions.
#'
#' @details
#' ## Overlay mode
#'
#' Overlay mode displays the estimated trend component
#' for each keyword on a common set of axes.
#'
#' This mode is intended for comparing underlying
#' interest levels and trajectories across keywords
#' after removing estimated seasonal and irregular
#' variation.
#'
#' Meaningful comparisons of absolute interest levels
#' require that the underlying series are expressed
#' on a common measurement scale.
#'
#' ## Components mode
#'
#' Components mode displays three series for each
#' keyword:
#'
#' - Observed: the original input series.
#' - Seasonally adjusted: observed interest minus
#'   the estimated seasonal component.
#' - Trend: the estimated underlying trend component.
#'
#' Seasonally adjusted interest retains irregular
#' variation. It is therefore not equivalent to the
#' trend component.
#'
#' Keyword panels use common axis scales to preserve
#' comparability across keywords.
#'
#' ## Percentage formatting
#'
#' Setting `percent = TRUE` formats the vertical axis
#' as percentages and changes the plot labels to
#' describe share of search.
#'
#' This option does not transform the supplied values,
#' calculate shares, or renormalize selected keywords.
#'
#' Estimated trend and seasonally adjusted share values
#' are not constrained to the interval from zero to one.
#' Values outside this interval are displayed as supplied.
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
#' No interpolation, smoothing, or decomposition is
#' performed by this function.
#'
#' ## Interpretation
#'
#' Estimated trends are retrospective and may be revised
#' when additional observations become available,
#' particularly near the endpoints of the series.
#'
#' The trend component is not a forecast or a causal
#' estimate of underlying demand.
#'
#' @return A ggplot object that can be further customized
#'   using ggplot2 layers, scales, labels, and themes.
#'
#' @seealso [decompose_trends()], [decomposition_summary()],
#'   [momentum_summary()], [plot_decomposition()],
#'   [plot_interest()]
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
#' decomposition <- decompose_trends(data)
#'
#' plot_trend(decomposition)
#'
#' plot_trend(
#'   decomposition,
#'   mode = "components"
#' )
#'
#' @export
plot_trend <- function(
  data,
  keywords = NULL,
  mode = c("overlay", "components"),
  percent = FALSE
) {
  mode <- match.arg(mode)

  # VALIDATE INPUTS ----------------------------------------------------

  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

  component_cols <- if (mode == "overlay") {
    "trend"
  } else {
    c("observed", "seasonally_adjusted", "trend")
  }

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
      "Trend components must be numeric.",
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
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(component_cols),
        ~ dplyr::if_else(
          is.finite(.x),
          as.numeric(.x),
          NA_real_
        )
      )
    ) |>
    dplyr::arrange(keyword, date)

  if (
    !any(vapply(
      plot_data[component_cols],
      function(x) any(is.finite(x)),
      logical(1)
    ))
  ) {
    stop(
      "No finite observations to plot.",
      call. = FALSE
    )
  }

  # OVERLAY MODE -------------------------------------------------------

  if (mode == "overlay") {
    p <- ggplot2::ggplot(
      plot_data,
      ggplot2::aes(
        x = date,
        y = trend,
        color = keyword,
        group = keyword
      )
    ) +
      ggplot2::geom_line(
        linewidth = 1,
        na.rm = TRUE
      )

    # COMPONENTS MODE ----------------------------------------------------
  } else {
    p <- ggplot2::ggplot(
      plot_data,
      ggplot2::aes(x = date)
    ) +
      ggplot2::geom_line(
        ggplot2::aes(
          y = observed,
          color = "Observed"
        ),
        alpha = 0.45,
        linewidth = 0.5,
        na.rm = TRUE
      ) +
      ggplot2::geom_line(
        ggplot2::aes(
          y = seasonally_adjusted,
          color = "Seasonally adjusted"
        ),
        linewidth = 0.5,
        na.rm = TRUE
      ) +
      ggplot2::geom_line(
        ggplot2::aes(
          y = trend,
          color = "Trend"
        ),
        linewidth = 1,
        na.rm = TRUE
      ) +
      ggplot2::scale_color_manual(
        values = c(
          "Observed" = "grey65",
          "Seasonally adjusted" = "#4682B4",
          "Trend" = "#B22222"
        ),
        breaks = c(
          "Observed",
          "Seasonally adjusted",
          "Trend"
        )
      ) +
      ggplot2::facet_wrap(
        ggplot2::vars(keyword)
      )
  }

  # PLOT LABELS AND THEME ----------------------------------------------

  p <- p +
    ggplot2::labs(
      title = if (percent) {
        "Underlying Share of Search"
      } else {
        "Underlying Search Interest"
      },
      x = NULL,
      y = if (percent) {
        "Share of Search"
      } else {
        "Search Interest"
      },
      color = NULL
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "bottom",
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
