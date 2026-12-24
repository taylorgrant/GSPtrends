#' Assess Google Trends Measurement Quality
#'
#' Evaluates measurement resolution, availability and completeness
#' separately for each keyword-query combination.
#'
#' @param data A data frame containing parsed Google Trends
#'   observations with columns `query`, `keyword`, `hits`
#'   and `hits_status`.
#' @param target_error Maximum acceptable relative quantization
#'   RMSE. Defaults to 0.05.
#' @param max_pct_zero Maximum acceptable proportion of reported
#'   zero observations. Defaults to 0.05.
#' @param max_pct_censored Maximum acceptable proportion of
#'   censored observations. Defaults to 0.05.
#' @param max_pct_missing Maximum acceptable proportion of
#'   missing observations. Defaults to 0.05.
#'
#' @details
#' Relative quantization RMSE is calculated as
#' `1 / (sqrt(12) * mean_hits)`, assuming uniformly distributed
#' rounding error with a unit quantization step.
#'
#' This metric is invariant to multiplicative calibration and
#' is therefore calculated using uncalibrated search interest.
#'
#' Quantization RMSE is a theoretical measurement resolution
#' diagnostic, not an estimate of total measurement error.
#' It does not incorporate sampling variability, censoring
#' error or calibration ambiguity.
#'
#' Measurement quality is classified using the following
#' mutually exclusive categories, evaluated in order:
#'
#' - `"unavailable"`: all observations are missing.
#' - `"unresolved"`: maximum search interest is zero.
#' - `"incomplete"`: missingness exceeds the specified threshold.
#' - `"low_resolution"`: reported zeros, censored observations
#'   or relative quantization RMSE exceed their respective
#'   thresholds.
#' - `"adequate"`: all quality criteria are satisfied.
#'
#' All proportions are calculated relative to the number of
#' supplied observations. Missing timestamps that are entirely
#' absent from the input are not counted as missing observations.
#'
#' Mean search interest includes reported zeros and substituted
#' censored values but excludes missing observations.
#'
#' Thresholds are inclusive: a diagnostic equal to its specified
#' maximum is considered acceptable.
#'
#' @return A tibble containing one row per keyword-query
#'   combination, with the following columns:
#'   \describe{
#'     \item{query}{Query identifier.}
#'     \item{keyword}{Search keyword.}
#'     \item{n}{Number of supplied observations.}
#'     \item{mean_hits}{Mean uncalibrated search interest.}
#'     \item{max_hits}{Maximum uncalibrated search interest.}
#'     \item{n_distinct_hits}{Number of distinct non-missing
#'       search interest values.}
#'     \item{pct_zero}{Proportion of reported zero observations.}
#'     \item{pct_censored}{Proportion of censored observations.}
#'     \item{pct_missing}{Proportion of missing observations.}
#'     \item{relative_quantization_rmse}{Estimated relative
#'       quantization RMSE under the rounding model.}
#'     \item{quality}{Measurement quality classification.}
#'     \item{needs_refinement}{Whether measurement quality
#'       is inadequate.}
#'   }
#'
#' @seealso [parse_trends()], [get_trends()]
#'
#' @examples
#' data <- data.frame(
#'   query = "q1",
#'   keyword = "BMW",
#'   hits = c(20, 30, 40, 50),
#'   hits_status = "observed"
#' )
#'
#' assess_quality(data)
#'
#' @export
assess_quality <- function(
  data,
  target_error = 0.05,
  max_pct_zero = 0.05,
  max_pct_censored = 0.05,
  max_pct_missing = 0.05
) {
  # VALIDATE INPUT -------------------------------------------------------

  required_cols <- c(
    "query",
    "keyword",
    "hits",
    "hits_status"
  )

  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

  missing_cols <- setdiff(required_cols, names(data))

  if (length(missing_cols) > 0L) {
    stop(
      "Missing required columns: ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  if (nrow(data) == 0L) {
    stop("No observations supplied.", call. = FALSE)
  }

  if (
    anyNA(data$query) ||
      anyNA(data$keyword)
  ) {
    stop(
      "query and keyword must not contain missing values.",
      call. = FALSE
    )
  }

  if (!is.numeric(data$hits)) {
    stop("hits must be numeric.", call. = FALSE)
  }

  if (
    any(
      !is.na(data$hits) &
        (!is.finite(data$hits) |
          data$hits < 0 |
          data$hits > 100)
    )
  ) {
    stop(
      "Non-missing hits must be finite and between 0 and 100.",
      call. = FALSE
    )
  }

  valid_status <- c(
    "observed",
    "censored",
    "reported_zero",
    "missing"
  )

  if (
    anyNA(data$hits_status) ||
      any(!data$hits_status %in% valid_status)
  ) {
    stop("Invalid hits_status values.", call. = FALSE)
  }

  # VERIFY MEASUREMENT STATUS --------------------------------------------

  invalid_status <-
    (data$hits_status == "missing") != is.na(data$hits)

  if (any(invalid_status)) {
    stop(
      "hits and hits_status are inconsistent.",
      call. = FALSE
    )
  }

  nonmissing <- !is.na(data$hits)

  if (
    any(
      data$hits_status[nonmissing] == "reported_zero" &
        data$hits[nonmissing] != 0
    ) ||
      any(
        data$hits_status[nonmissing] == "censored" &
          (data$hits[nonmissing] <= 0 |
            data$hits[nonmissing] >= 1)
      ) ||
      any(
        data$hits_status[nonmissing] == "observed" &
          data$hits[nonmissing] <= 0
      )
  ) {
    stop(
      "hits and hits_status are inconsistent.",
      call. = FALSE
    )
  }

  # VALIDATE THRESHOLDS --------------------------------------------------

  if (
    !is.numeric(target_error) ||
      length(target_error) != 1L ||
      !is.finite(target_error) ||
      target_error <= 0
  ) {
    stop(
      "target_error must be a finite positive number.",
      call. = FALSE
    )
  }

  thresholds <- list(
    max_pct_zero = max_pct_zero,
    max_pct_censored = max_pct_censored,
    max_pct_missing = max_pct_missing
  )

  for (nm in names(thresholds)) {
    threshold <- thresholds[[nm]]

    if (
      !is.numeric(threshold) ||
        length(threshold) != 1L ||
        !is.finite(threshold) ||
        threshold < 0 ||
        threshold > 1
    ) {
      stop(
        nm,
        " must be a number between 0 and 1.",
        call. = FALSE
      )
    }
  }

  # SUMMARIZE MEASUREMENT QUALITY ----------------------------------------

  data |>
    dplyr::ungroup() |>
    dplyr::group_by(query, keyword) |>
    dplyr::summarise(
      n = dplyr::n(),

      mean_hits = if (all(is.na(hits))) {
        NA_real_
      } else {
        mean(hits, na.rm = TRUE)
      },

      max_hits = if (all(is.na(hits))) {
        NA_real_
      } else {
        max(hits, na.rm = TRUE)
      },

      n_distinct_hits = dplyr::n_distinct(
        hits,
        na.rm = TRUE
      ),

      pct_zero = mean(
        hits_status == "reported_zero"
      ),

      pct_censored = mean(
        hits_status == "censored"
      ),

      pct_missing = mean(is.na(hits)),

      .groups = "drop"
    ) |>

    # CLASSIFY MEASUREMENT QUALITY ---------------------------------------

    dplyr::mutate(
      relative_quantization_rmse = dplyr::if_else(
        is.finite(mean_hits) & mean_hits > 0,
        1 / (sqrt(12) * mean_hits),
        Inf
      ),

      quality = dplyr::case_when(
        pct_missing == 1 ~ "unavailable",
        max_hits == 0 ~ "unresolved",
        pct_missing > .env$max_pct_missing ~ "incomplete",
        pct_zero > .env$max_pct_zero ~ "low_resolution",
        pct_censored > .env$max_pct_censored ~ "low_resolution",
        relative_quantization_rmse > .env$target_error ~ "low_resolution",
        TRUE ~ "adequate"
      ),

      needs_refinement = quality != "adequate"
    ) |>
    dplyr::arrange(mean_hits)
}
