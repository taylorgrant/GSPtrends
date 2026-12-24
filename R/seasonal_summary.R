#' Summarize Seasonal Profiles
#'
#' Summarizes the timing, magnitude, dispersion, and
#' observation coverage of calendar-based seasonal profiles.
#'
#' @param data A data frame containing `keyword`, `period`,
#'   `n`, `seasonal_effect`, `relative_effect`,
#'   `seasonal_index`, `frequency`, and `method`,
#'   typically returned by [seasonal_profile()].
#'   An optional `period_label` column provides formatted
#'   calendar period labels.
#'
#' @details
#' Summaries are calculated independently for each
#' combination of keyword, profile frequency, and
#' estimation method.
#'
#' Each group must contain no more than one observation
#' per calendar period. Profiles constructed using
#' different timezones or input sampling resolutions
#' should be summarized separately.
#'
#' Only periods with finite relative seasonal effects
#' contribute to the summary statistics.
#'
#' Peak and trough periods are identified by the maximum
#' and minimum relative seasonal effects, respectively.
#' When multiple periods share the same extreme value,
#' the earliest numeric calendar period is selected.
#'
#' Seasonal amplitude is calculated as:
#'
#' \deqn{A = \max(r_p) - \min(r_p)}
#'
#' where r_p is the relative seasonal effect for period p.
#'
#' Amplitude represents the peak-to-trough range relative
#' to mean underlying trend. It is not the relative growth
#' rate between the trough and peak.
#'
#' Seasonal standard deviation is calculated using the
#' sample standard deviation of relative seasonal effects.
#' It is undefined when fewer than two valid periods
#' are available.
#'
#' Mean absolute seasonal effect is calculated as:
#'
#' \deqn{MAE = \frac{1}{P}\sum_{p=1}^{P}|r_p|}
#'
#' where P is the number of valid calendar periods.
#'
#' Calendar periods receive equal weight in the amplitude,
#' standard deviation, and mean absolute effect calculations,
#' regardless of their contributing observation counts.
#'
#' Relative effects and dispersion measures are expressed
#' as proportions of mean underlying trend. Multiply
#' by 100 to express them in percentage units.
#'
#' Observation count diagnostics summarize the number
#' of finite observations contributing to each valid
#' calendar period.
#'
#' These counts do not represent independent seasonal
#' cycles or effective sample sizes for statistical
#' inference.
#'
#' The number of valid periods does not necessarily
#' represent complete calendar coverage. For example,
#' a monthly profile may contain fewer than 12 periods.
#'
#' When no valid relative seasonal effects are available,
#' the group is retained with zero valid periods and
#' missing summary statistics.
#'
#' Seasonal summaries are descriptive. They do not
#' establish statistical significance, recurring
#' seasonality, or causal effects.
#'
#' @return A tibble containing one row per combination
#'   of keyword, frequency, and method:
#' \describe{
#'   \item{keyword}{Search keyword.}
#'   \item{frequency}{Seasonal profile resolution.}
#'   \item{method}{Seasonal estimation method.}
#'   \item{peak_period}{Calendar period with the largest
#'     relative seasonal effect.}
#'   \item{peak_label}{Formatted peak period label.}
#'   \item{peak_effect}{Maximum relative seasonal effect.}
#'   \item{peak_index}{Seasonal index at the peak.}
#'   \item{trough_period}{Calendar period with the smallest
#'     relative seasonal effect.}
#'   \item{trough_label}{Formatted trough period label.}
#'   \item{trough_effect}{Minimum relative seasonal effect.}
#'   \item{trough_index}{Seasonal index at the trough.}
#'   \item{amplitude}{Difference between peak and trough
#'     relative seasonal effects.}
#'   \item{seasonal_sd}{Standard deviation of relative
#'     seasonal effects.}
#'   \item{mean_abs_effect}{Mean absolute relative
#'     seasonal effect.}
#'   \item{n_periods}{Number of valid calendar periods.}
#'   \item{min_n}{Minimum contributing observation count
#'     across valid periods.}
#'   \item{median_n}{Median contributing observation count
#'     across valid periods.}
#'   \item{max_n}{Maximum contributing observation count
#'     across valid periods.}
#' }
#'
#' Results are ordered by decreasing seasonal amplitude.
#'
#' @seealso [seasonal_profile()], [decompose_trends()],
#'   [decomposition_summary()]
#'
#' @examples
#' data <- data.frame(
#'   keyword = "BMW",
#'   period = 1:12,
#'   n = 5,
#'   seasonal_effect = c(
#'     -10, -8, -4, 0, 4, 8,
#'     10, 8, 4, 0, -4, -8
#'   ),
#'   frequency = "monthly",
#'   method = "median",
#'   period_label = month.abb
#' )
#'
#' data$relative_effect <- data$seasonal_effect / 50
#' data$seasonal_index <- 100 * (1 + data$relative_effect)
#'
#' seasonal_summary(data)
#'
#' @export
seasonal_summary <- function(data) {
  # VALIDATE INPUTS ----------------------------------------------------

  if (!is.data.frame(data)) {
    stop(
      "data must be a data frame.",
      call. = FALSE
    )
  }

  required_cols <- c(
    "keyword",
    "period",
    "n",
    "seasonal_effect",
    "relative_effect",
    "seasonal_index",
    "frequency",
    "method"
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
    "n",
    "seasonal_effect",
    "relative_effect",
    "seasonal_index"
  )

  numeric_valid <- vapply(
    data[numeric_cols],
    is.numeric,
    logical(1)
  )

  if (!all(numeric_valid)) {
    stop(
      "Seasonal profile columns must be numeric: ",
      paste(
        numeric_cols[!numeric_valid],
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  group_cols <- c(
    "keyword",
    "frequency",
    "method"
  )

  if (anyNA(data[group_cols])) {
    stop(
      "Keywords, frequencies, and methods cannot be missing.",
      call. = FALSE
    )
  }

  if (
    any(!is.finite(data$period)) ||
      any(data$period < 0) ||
      any(data$period != floor(data$period))
  ) {
    stop(
      "period must contain finite, non-negative integers.",
      call. = FALSE
    )
  }

  if (
    any(!is.finite(data$n)) ||
      any(data$n < 0) ||
      any(data$n != floor(data$n))
  ) {
    stop(
      "n must contain finite, non-negative integers.",
      call. = FALSE
    )
  }

  data <- dplyr::ungroup(data)

  # VALIDATE PROFILE INTEGRITY -----------------------------------------

  key_cols <- c(
    group_cols,
    "period"
  )

  if (anyDuplicated(data[key_cols]) > 0L) {
    stop(
      paste(
        "Data must contain one observation per",
        "keyword, frequency, method, and period."
      ),
      call. = FALSE
    )
  }

  # Prevent pooling incompatible profile definitions
  metadata_cols <- intersect(
    c(
      "timezone",
      "input_frequency",
      "interval_seconds"
    ),
    names(data)
  )

  if (length(metadata_cols) > 0L && nrow(data) > 0L) {
    metadata_check <- data |>
      dplyr::group_by(
        keyword,
        frequency,
        method
      ) |>
      dplyr::summarise(
        dplyr::across(
          dplyr::all_of(metadata_cols),
          dplyr::n_distinct
        ),
        .groups = "drop"
      )

    if (
      any(
        as.matrix(metadata_check[metadata_cols]) > 1L
      )
    ) {
      stop(
        paste(
          "Profiles with different timezones or input",
          "sampling resolutions must be summarized separately."
        ),
        call. = FALSE
      )
    }
  }

  if (!"period_label" %in% names(data)) {
    data$period_label <- as.character(data$period)
  } else {
    data$period_label <- as.character(data$period_label)
  }

  # EMPTY SUMMARY TEMPLATE ---------------------------------------------

  empty_summary <- tibble::tibble(
    peak_period = NA_real_,
    peak_label = NA_character_,
    peak_effect = NA_real_,
    peak_index = NA_real_,
    trough_period = NA_real_,
    trough_label = NA_character_,
    trough_effect = NA_real_,
    trough_index = NA_real_,
    amplitude = NA_real_,
    seasonal_sd = NA_real_,
    mean_abs_effect = NA_real_,
    n_periods = 0L,
    min_n = NA_real_,
    median_n = NA_real_,
    max_n = NA_real_
  )

  if (nrow(data) == 0L) {
    return(
      dplyr::bind_cols(
        data[group_cols],
        empty_summary[0, ]
      )
    )
  }

  # SUMMARISE SEASONAL PROFILES ----------------------------------------

  data |>
    dplyr::arrange(
      keyword,
      period
    ) |>
    dplyr::group_by(
      keyword,
      frequency,
      method
    ) |>
    dplyr::group_modify(function(.x, .y) {
      valid <- .x |>
        dplyr::filter(
          is.finite(relative_effect)
        )

      if (nrow(valid) == 0L) {
        return(empty_summary)
      }

      peak <- which.max(valid$relative_effect)

      trough <- which.min(valid$relative_effect)

      tibble::tibble(
        peak_period = as.numeric(
          valid$period[peak]
        ),

        peak_label = valid$period_label[peak],

        peak_effect = valid$relative_effect[peak],

        peak_index = valid$seasonal_index[peak],

        trough_period = as.numeric(
          valid$period[trough]
        ),

        trough_label = valid$period_label[trough],

        trough_effect = valid$relative_effect[trough],

        trough_index = valid$seasonal_index[trough],

        amplitude = max(valid$relative_effect) -
          min(valid$relative_effect),

        seasonal_sd = stats::sd(
          valid$relative_effect
        ),

        mean_abs_effect = mean(
          abs(valid$relative_effect)
        ),

        n_periods = nrow(valid),

        min_n = as.numeric(min(valid$n)),

        median_n = stats::median(valid$n),

        max_n = as.numeric(max(valid$n))
      )
    }) |>
    dplyr::ungroup() |>
    dplyr::arrange(
      dplyr::desc(amplitude)
    )
}
