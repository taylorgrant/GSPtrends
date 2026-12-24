#' Analyze Competitive Search Dynamics
#'
#' Evaluates the relationship between individual keyword
#' search interest and a standardized leave-one-out
#' competitive benchmark.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   and the numeric interest column specified by `value`.
#' @param value Name of the numeric interest column.
#'   Defaults to `"hits_calibrated"`.
#' @param keywords Optional character vector specifying
#'   the keywords included in the competitive analysis.
#'   If NULL, all available keywords are used.
#'   At least three distinct keywords are required.
#' @param windows Positive integer vector specifying
#'   the observation windows used to calculate residual
#'   momentum. If NULL, frequency-specific defaults
#'   are used.
#' @param annual_period Positive integer specifying
#'   the number of observation periods corresponding
#'   approximately to one year. If NULL, a
#'   frequency-specific default is used.
#' @param exclude_last Logical indicating whether to
#'   exclude the final timestamp. Defaults to TRUE
#'   because the final Google Trends observation may
#'   represent an incomplete period.
#'
#' @details
#' ## Observation panel
#'
#' A complete keyword-by-timestamp panel is constructed
#' using the inferred sampling frequency.
#'
#' Timestamps must align to a regular observation grid,
#' although individual observations may be missing.
#'
#' Standardization, competitive model estimation, and
#' correlation calculations use timestamps for which
#' all selected keywords have finite observations.
#'
#' At least three common complete timestamps are
#' required. This is a computational minimum rather
#' than a recommendation for reliable model estimation.
#'
#' Missing observations are not interpolated or imputed.
#'
#' ## Standardization
#'
#' Each keyword is standardized using its mean and
#' sample standard deviation calculated across common
#' complete timestamps:
#'
#' \deqn{Z_{it} = (Y_{it} - \bar{Y}_i)/s_i}
#'
#' Standardization gives each keyword equal weight in
#' the competitive benchmark regardless of its original
#' interest magnitude.
#'
#' Constant series cannot be standardized and are
#' rejected.
#'
#' ## Competitive benchmark
#'
#' The competitive benchmark for keyword i is the
#' arithmetic mean of standardized interest across
#' all other selected keywords:
#'
#' \deqn{B_{it} = \frac{1}{K-1}
#' \sum_{j \ne i} Z_{jt}}
#'
#' The focal keyword is excluded from its own benchmark.
#'
#' Each keyword therefore has a different competitive
#' benchmark.
#'
#' ## Competitive model
#'
#' An ordinary least squares regression is estimated
#' independently for each keyword:
#'
#' \deqn{Z_{it} = \alpha_i +
#' \beta_i B_{it} + \varepsilon_{it}}
#'
#' Competitive beta measures the association between
#' standardized focal keyword interest and standardized
#' competitor interest.
#'
#' Competitive correlation measures their Pearson
#' correlation, while R-squared measures in-sample
#' explanatory fit.
#'
#' Competitive beta is not an elasticity and does not
#' measure causal competitive influence.
#'
#' Because both the focal series and its benchmark are
#' centered over common complete observations, the
#' fitted intercept is generally approximately zero.
#'
#' Models with constant benchmarks or invalid regression
#' coefficients return undefined model metrics and
#' residuals rather than terminating the entire analysis.
#'
#' ## Competitive residuals
#'
#' Standardized residuals are calculated as:
#'
#' \deqn{\varepsilon_{it} =
#' Z_{it} - \hat{Z}_{it}}
#'
#' Positive residuals indicate interest above the
#' fitted competitive relationship. Negative residuals
#' indicate interest below that relationship.
#'
#' Fitted interest is converted back to the original
#' measurement scale:
#'
#' \deqn{\hat{Y}_{it} =
#' \bar{Y}_i + s_i\hat{Z}_{it}}
#'
#' Original-scale residual interest is calculated as
#' observed interest minus fitted interest.
#'
#' Residual standard deviation is the sample standard
#' deviation of fitted model residuals, not the
#' regression residual standard error.
#'
#' ## Residual momentum
#'
#' For each requested window, recent residual performance
#' is the arithmetic mean of standardized residuals
#' across the most recent observation window.
#'
#' Residual momentum is the difference between recent
#' mean residuals and mean residuals from the immediately
#' preceding window of equal length.
#'
#' Year-over-year residual change is the difference
#' between recent mean residuals and mean residuals
#' from an equivalent window offset by `annual_period`.
#'
#' These metrics are expressed in standardized interest
#' units rather than percentage changes.
#'
#' Complete finite residual observations are required
#' within each contributing window.
#'
#' Annual comparisons use observation-period offsets,
#' not exact calendar-date matching. Windows longer
#' than `annual_period` may overlap their year-ago
#' comparison windows.
#'
#' ## Interpretation
#'
#' Competitive dynamics is a retrospective descriptive
#' analysis.
#'
#' Standardization and model estimation use the full
#' available common complete history. Historical fitted
#' values and residuals may therefore change when
#' additional observations are supplied.
#'
#' No adjustment is made for underlying trends,
#' seasonality, autocorrelation, or external drivers.
#'
#' High correlations and R-squared values may reflect
#' common temporal patterns rather than substantive
#' competitive relationships.
#'
#' The analysis does not establish causality or
#' statistical significance.
#'
#' Results depend on the selected competitor universe.
#' Adding or removing keywords changes the benchmark
#' and may change all fitted models and residuals.
#'
#' @return A list containing four components:
#'
#' \describe{
#'   \item{summary}{One row per keyword containing
#'     competitive model metrics, observation counts,
#'     latest residuals, and window-specific residual
#'     performance metrics.}
#'   \item{data}{A complete keyword-by-timestamp panel
#'     containing observed and standardized interest,
#'     competitive benchmarks, fitted values, residuals,
#'     and model metadata.}
#'   \item{correlations}{Pearson correlation matrix
#'     calculated across common complete observations.}
#'   \item{config}{Selected keywords, sampling frequency,
#'     observation windows, annual period, coverage,
#'     and model configuration.}
#' }
#'
#' ## Summary metrics
#'
#' \describe{
#'   \item{start_date}{First expected observation timestamp.}
#'   \item{end_date}{Last expected observation timestamp.}
#'   \item{n_periods}{Number of expected observation periods.}
#'   \item{n_observed}{Number of finite observed values.}
#'   \item{n_residuals}{Number of finite model residuals.}
#'   \item{latest_residual}{Standardized residual at the
#'     final expected timestamp.}
#'   \item{latest_residual_interest}{Original-scale residual
#'     at the final expected timestamp.}
#'   \item{competitive_alpha}{Competitive model intercept.}
#'   \item{competitive_beta}{Competitive model slope.}
#'   \item{competitive_correlation}{Correlation between
#'     standardized interest and competitive benchmark.}
#'   \item{r_squared}{In-sample model R-squared.}
#'   \item{residual_sd}{Sample standard deviation of
#'     standardized model residuals.}
#'   \item{n_model}{Number of observations available for
#'     competitive model estimation.}
#'   \item{recent_residual_w}{Mean residual across the
#'     most recent w observation periods.}
#'   \item{residual_momentum_w}{Difference between recent
#'     and preceding mean residuals.}
#'   \item{residual_yoy_w}{Difference between recent and
#'     year-ago mean residuals.}
#' }
#'
#' The suffix `w` represents the requested window length.
#'
#' The summary is ordered by decreasing competitive
#' correlation. The observation panel is ordered by
#' keyword and timestamp.
#'
#' @seealso [query_summary()], [momentum_summary()],
#'   [transform_interest()], [infer_frequency()]
#'
#' @examples
#' t <- seq_len(156)
#'
#' dates <- seq(
#'   as.Date("2022-01-02"),
#'   by = "week",
#'   length.out = length(t)
#' )
#'
#' common <- sin(2 * pi * t / 52)
#'
#' data <- rbind(
#'   data.frame(
#'     date = dates,
#'     keyword = "BMW",
#'     hits_calibrated = 60 + 8 * common +
#'       2 * cos(2 * pi * t / 13)
#'   ),
#'   data.frame(
#'     date = dates,
#'     keyword = "Audi",
#'     hits_calibrated = 35 + 5 * common +
#'       sin(2 * pi * t / 8)
#'   ),
#'   data.frame(
#'     date = dates,
#'     keyword = "Lexus",
#'     hits_calibrated = 40 + 4 * common +
#'       3 * cos(2 * pi * t / 26)
#'   )
#' )
#'
#' result <- competitive_dynamics(
#'   data,
#'   windows = c(4, 13, 26)
#' )
#'
#' result$summary
#' result$correlations
#'
#' @export
competitive_dynamics <- function(
  data,
  value = "hits_calibrated",
  keywords = NULL,
  windows = NULL,
  annual_period = NULL,
  exclude_last = TRUE
) {
  # VALIDATE INPUTS ----------------------------------------------------

  if (!is.data.frame(data)) {
    stop(
      "data must be a data frame.",
      call. = FALSE
    )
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
      paste(
        setdiff(required_cols, names(data)),
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  if (nrow(data) == 0L) {
    stop(
      "data cannot be empty.",
      call. = FALSE
    )
  }

  if (!is.numeric(data[[value]])) {
    stop(
      "The value column must be numeric.",
      call. = FALSE
    )
  }

  if (!inherits(data$date, c("Date", "POSIXct"))) {
    stop(
      "date must be Date or POSIXct.",
      call. = FALSE
    )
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

  if (
    !is.logical(exclude_last) ||
      length(exclude_last) != 1L ||
      is.na(exclude_last)
  ) {
    stop(
      "exclude_last must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  data <- data |>
    dplyr::ungroup() |>
    dplyr::transmute(
      date = date,
      keyword = as.character(keyword),
      observed = .data[[value]]
    )

  # SELECT COMPETITIVE UNIVERSE ----------------------------------------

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
        paste(
          unknown_keywords,
          collapse = ", "
        ),
        call. = FALSE
      )
    }

    data <- data |>
      dplyr::filter(
        keyword %in% .env$keywords
      )
  }

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per timestamp.",
      call. = FALSE
    )
  }

  keywords <- sort(unique(data$keyword))

  n_keywords <- length(keywords)

  if (n_keywords < 3L) {
    stop(
      "Competitive dynamics requires at least three keywords.",
      call. = FALSE
    )
  }

  # IDENTIFY TEMPORAL RESOLUTION ---------------------------------------

  frequency_info <- infer_frequency(data)

  if (!frequency_info$aligned) {
    stop(
      "Timestamps do not align to a regular observation grid.",
      call. = FALSE
    )
  }

  if (is.null(windows)) {
    windows <- default_windows(frequency_info)
  }

  if (is.null(annual_period)) {
    annual_period <- default_annual_period(frequency_info)
  }

  if (
    !is.numeric(windows) ||
      length(windows) == 0L ||
      any(!is.finite(windows)) ||
      any(windows < 1) ||
      any(windows > .Machine$integer.max) ||
      any(windows != floor(windows))
  ) {
    stop(
      "windows must contain positive integers.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(annual_period) ||
      length(annual_period) != 1L ||
      !is.finite(annual_period) ||
      annual_period < 1 ||
      annual_period > .Machine$integer.max ||
      annual_period != floor(annual_period)
  ) {
    stop(
      "annual_period must be a positive integer.",
      call. = FALSE
    )
  }

  windows <- sort(unique(as.integer(windows)))

  annual_period <- as.integer(annual_period)

  # CONSTRUCT OBSERVATION GRID -----------------------------------------

  all_dates <- expected_timestamps(
    data,
    info = frequency_info
  )

  if (exclude_last) {
    all_dates <- all_dates[-length(all_dates)]

    data <- data |>
      dplyr::filter(
        date %in% .env$all_dates
      )
  }

  if (length(all_dates) < 3L) {
    stop(
      "At least three observation periods are required.",
      call. = FALSE
    )
  }

  competitive_data <- tidyr::expand_grid(
    keyword = keywords,
    date = all_dates
  ) |>
    dplyr::left_join(
      data,
      by = c("keyword", "date"),
      relationship = "one-to-one"
    ) |>
    dplyr::arrange(keyword, date)

  # IDENTIFY COMMON COMPLETE OBSERVATIONS ------------------------------

  competitive_data <- competitive_data |>
    dplyr::group_by(date) |>
    dplyr::mutate(
      complete_date = all(is.finite(observed))
    ) |>
    dplyr::ungroup()

  n_complete <- competitive_data |>
    dplyr::filter(complete_date) |>
    dplyr::distinct(date) |>
    nrow()

  if (n_complete < 3L) {
    stop(
      "At least three common complete observations are required.",
      call. = FALSE
    )
  }

  # STANDARDIZE KEYWORD INTEREST ---------------------------------------

  scaling <- competitive_data |>
    dplyr::filter(complete_date) |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      mean_interest = mean(observed),

      sd_interest = stats::sd(observed),

      .groups = "drop"
    )

  invalid_keywords <- scaling |>
    dplyr::filter(
      !is.finite(mean_interest) |
        !is.finite(sd_interest) |
        sd_interest <= 0
    ) |>
    dplyr::pull(keyword)

  if (length(invalid_keywords) > 0L) {
    stop(
      "Cannot standardize constant or invalid series: ",
      paste(
        invalid_keywords,
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  competitive_data <- competitive_data |>
    dplyr::left_join(
      scaling,
      by = "keyword",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      standardized = (observed - mean_interest) / sd_interest,

      standardized = dplyr::if_else(
        is.finite(standardized),
        standardized,
        NA_real_
      )
    )

  if (
    any(
      competitive_data$complete_date &
        !is.finite(competitive_data$standardized)
    )
  ) {
    stop(
      "Unable to standardize common complete observations.",
      call. = FALSE
    )
  }

  # CONSTRUCT LEAVE-ONE-OUT BENCHMARK -----------------------------------

  competitive_data <- competitive_data |>
    dplyr::group_by(date) |>
    dplyr::mutate(
      competitive_benchmark = if (all(complete_date)) {
        (sum(standardized) - standardized) /
          (.env$n_keywords - 1L)
      } else {
        NA_real_
      }
    ) |>
    dplyr::ungroup()

  # ESTIMATE COMPETITIVE MODELS ----------------------------------------

  competitive_data <- competitive_data |>
    dplyr::group_by(keyword) |>
    dplyr::group_modify(function(.x, .y) {
      valid <- is.finite(.x$standardized) &
        is.finite(.x$competitive_benchmark)

      model_data <- .x[valid, ]

      n_model <- nrow(model_data)

      # Undefined model output

      invalid_model <- function() {
        .x |>
          dplyr::mutate(
            competitive_alpha = NA_real_,
            competitive_beta = NA_real_,
            competitive_correlation = NA_real_,
            r_squared = NA_real_,
            residual_sd = NA_real_,
            n_model = .env$n_model,
            fitted_standardized = NA_real_,
            residual = NA_real_,
            fitted_interest = NA_real_,
            residual_interest = NA_real_
          )
      }

      benchmark_sd <- stats::sd(
        model_data$competitive_benchmark
      )

      valid_model <- n_model >= 3L &&
        is.finite(benchmark_sd) &&
        benchmark_sd > sqrt(.Machine$double.eps)

      if (!valid_model) {
        return(invalid_model())
      }

      model <- stats::lm(
        standardized ~ competitive_benchmark,
        data = model_data
      )

      coefficients <- stats::coef(model)

      if (
        model$rank < 2L ||
          length(coefficients) != 2L ||
          any(!is.finite(coefficients))
      ) {
        return(invalid_model())
      }

      alpha <- unname(coefficients[1L])

      beta <- unname(coefficients[2L])

      correlation <- stats::cor(
        model_data$standardized,
        model_data$competitive_benchmark
      )

      # For simple OLS with an intercept,
      # R-squared equals squared Pearson correlation.

      r_squared <- correlation^2

      residual_sd <- stats::sd(
        stats::residuals(model)
      )

      if (
        !is.finite(correlation) ||
          !is.finite(r_squared) ||
          !is.finite(residual_sd)
      ) {
        return(invalid_model())
      }

      .x |>
        dplyr::mutate(
          competitive_alpha = .env$alpha,

          competitive_beta = .env$beta,

          competitive_correlation = .env$correlation,

          r_squared = .env$r_squared,

          residual_sd = .env$residual_sd,

          n_model = .env$n_model,

          fitted_standardized = .env$alpha +
            .env$beta * competitive_benchmark,

          residual = standardized -
            fitted_standardized,

          fitted_interest = mean_interest +
            fitted_standardized * sd_interest,

          residual_interest = observed -
            fitted_interest
        )
    }) |>
    dplyr::ungroup() |>
    dplyr::arrange(keyword, date)

  # HELPER FUNCTIONS ---------------------------------------------------

  period_mean <- function(
    x,
    window,
    offset = 0L
  ) {
    n <- length(x)

    if (
      offset > n ||
        window > n - offset
    ) {
      return(NA_real_)
    }

    end <- n - offset

    start <- end - window + 1L

    values <- x[seq.int(start, end)]

    if (any(!is.finite(values))) {
      return(NA_real_)
    }

    result <- mean(values)

    if (is.finite(result)) {
      result
    } else {
      NA_real_
    }
  }

  # SUMMARISE COMPETITIVE PERFORMANCE ----------------------------------

  competitive_summary <- competitive_data |>
    dplyr::group_by(keyword) |>
    dplyr::summarise(
      start_date = min(date),

      end_date = max(date),

      n_periods = dplyr::n(),

      n_observed = sum(is.finite(observed)),

      n_residuals = sum(is.finite(residual)),

      latest_residual = dplyr::last(residual),

      latest_residual_interest = dplyr::last(
        residual_interest
      ),

      competitive_alpha = dplyr::first(
        competitive_alpha
      ),

      competitive_beta = dplyr::first(
        competitive_beta
      ),

      competitive_correlation = dplyr::first(
        competitive_correlation
      ),

      r_squared = dplyr::first(r_squared),

      residual_sd = dplyr::first(residual_sd),

      n_model = dplyr::first(n_model),

      .groups = "drop"
    )

  # CALCULATE RESIDUAL MOMENTUM -----------------------------------------

  for (w in windows) {
    window_summary <- competitive_data |>
      dplyr::group_by(keyword) |>
      dplyr::summarise(
        recent_residual = period_mean(
          residual,
          window = .env$w
        ),

        previous_residual = period_mean(
          residual,
          window = .env$w,
          offset = .env$w
        ),

        year_ago_residual = period_mean(
          residual,
          window = .env$w,
          offset = .env$annual_period
        ),

        .groups = "drop"
      ) |>
      dplyr::mutate(
        residual_momentum = recent_residual -
          previous_residual,

        residual_yoy = recent_residual -
          year_ago_residual
      ) |>
      dplyr::select(
        keyword,
        recent_residual,
        residual_momentum,
        residual_yoy
      ) |>
      dplyr::rename_with(
        ~ paste0(.x, "_", w),
        -keyword
      )

    competitive_summary <- competitive_summary |>
      dplyr::left_join(
        window_summary,
        by = "keyword",
        relationship = "one-to-one"
      )
  }

  competitive_summary <- competitive_summary |>
    dplyr::arrange(
      dplyr::desc(competitive_correlation),
      keyword
    )

  # CALCULATE CORRELATION MATRIX ---------------------------------------

  correlation_data <- competitive_data |>
    dplyr::filter(complete_date) |>
    dplyr::select(
      date,
      keyword,
      standardized
    ) |>
    tidyr::pivot_wider(
      names_from = keyword,
      values_from = standardized,
      names_prefix = "series_"
    ) |>
    dplyr::arrange(date) |>
    dplyr::select(
      dplyr::all_of(
        paste0("series_", keywords)
      )
    )

  correlations <- stats::cor(
    as.matrix(correlation_data)
  )

  dimnames(correlations) <- list(
    keywords,
    keywords
  )

  # CONFIGURATION ------------------------------------------------------

  config <- list(
    value = value,

    keywords = keywords,

    n_keywords = n_keywords,

    frequency = frequency_info$frequency,

    interval_seconds = frequency_info$interval_seconds,

    windows = windows,

    annual_period = annual_period,

    exclude_last = exclude_last,

    start_date = min(all_dates),

    end_date = max(all_dates),

    n_periods = length(all_dates),

    n_complete = n_complete,

    coverage = n_complete / length(all_dates),

    benchmark_method = "leave_one_out_mean",

    standardization = "z_score"
  )

  # FINAL OUTPUT -------------------------------------------------------

  list(
    summary = competitive_summary,
    data = competitive_data,
    correlations = correlations,
    config = config
  )
}
