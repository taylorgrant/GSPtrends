#' Summarize Contiguous Anomaly Episodes
#'
#' Consolidates individual anomalous observations into
#' contiguous episodes and summarizes their duration,
#' magnitude, direction, and cumulative excess interest.
#'
#' @param data A data frame containing `date`, `keyword`,
#'   `observed`, `expected`, `remainder`, `anomaly_score`,
#'   `anomaly`, `anomaly_direction`, and
#'   `relative_deviation`, typically returned by
#'   [detect_anomalies()].
#'
#' @details
#' Anomaly episodes are identified independently for
#' each keyword.
#'
#' An episode consists of consecutive anomalous
#' observations with the same anomaly direction.
#'
#' A new episode begins following a non-anomalous
#' observation, an undefined anomaly classification,
#' a change in anomaly direction, or a gap in the
#' expected observation sequence.
#'
#' The sampling frequency is inferred from the full
#' supplied dataset using [infer_frequency()].
#' Timestamps must align to a regular observation grid,
#' although individual observations may be missing.
#'
#' The input should contain the complete anomaly
#' detection output rather than only anomalous rows,
#' so that sampling frequency can be inferred reliably.
#'
#' Peak observations are identified by the largest
#' absolute anomaly score within each episode.
#' Ties are resolved using the earliest timestamp.
#'
#' Mean observed interest, expected interest, and
#' relative deviation are calculated using finite
#' observations.
#'
#' Cumulative observed interest, expected interest,
#' and excess interest require all contributing values
#' to be finite. Otherwise, the corresponding cumulative
#' measure is returned as NA.
#'
#' Cumulative excess is calculated as the sum of
#' the supplied remainder component:
#'
#' \deqn{C = \sum_{t=1}^{n} R_t}
#'
#' Relative excess is calculated as:
#'
#' \deqn{C_{rel} = \frac{\sum_{t=1}^{n} R_t}
#' {\sum_{t=1}^{n} E_t}}
#'
#' Relative excess requires finite cumulative excess
#' and strictly positive finite cumulative expected
#' interest.
#'
#' When the additive decomposition identity holds,
#' relative excess is equivalent to an expected-interest
#' weighted mean relative deviation.
#'
#' Cumulative interest measures are expressed in
#' interest-period units, not absolute search counts.
#' They should not be interpreted as estimates of
#' incremental search volume.
#'
#' Episode duration is measured in observation periods.
#' For fixed-interval observations, elapsed duration
#' is calculated as the number of observation periods
#' multiplied by the inferred sampling interval.
#'
#' This represents the duration covered by the episode,
#' rather than the elapsed time between its first and
#' last timestamps.
#'
#' Monthly observations have variable calendar duration.
#' Duration in seconds, minutes, hours, and days is
#' therefore returned as NA for monthly episodes.
#'
#' Episode identifiers are sequential within each
#' keyword and are specific to the supplied dataset.
#'
#' Anomaly episodes are descriptive and retrospective.
#' They do not establish causal effects or statistical
#' significance.
#'
#' @return A tibble containing one row per anomaly
#'   episode:
#' \describe{
#'   \item{keyword}{Search keyword.}
#'   \item{episode_id}{Sequential episode identifier
#'     within keyword.}
#'   \item{anomaly_direction}{Positive or negative.}
#'   \item{start_date}{First anomalous timestamp.}
#'   \item{end_date}{Last anomalous timestamp.}
#'   \item{duration}{Number of anomalous observation
#'     periods in the episode.}
#'   \item{peak_date}{Timestamp of the largest absolute
#'     anomaly score.}
#'   \item{peak_score}{Signed anomaly score at the peak.}
#'   \item{mean_observed}{Mean finite observed interest.}
#'   \item{mean_expected}{Mean finite expected interest.}
#'   \item{mean_deviation}{Mean finite relative deviation.}
#'   \item{cumulative_observed}{Sum of observed interest.}
#'   \item{cumulative_expected}{Sum of expected interest.}
#'   \item{cumulative_excess}{Sum of remainder values.}
#'   \item{relative_excess}{Cumulative excess divided by
#'     cumulative expected interest.}
#'   \item{frequency}{Inferred sampling frequency.}
#'   \item{interval_seconds}{Inferred sampling interval.}
#'   \item{duration_seconds}{Episode duration in seconds.}
#'   \item{duration_minutes}{Episode duration in minutes.}
#'   \item{duration_hours}{Episode duration in hours.}
#'   \item{duration_days}{Episode duration in days.}
#' }
#'
#' If no anomaly episodes are present, a typed empty
#' tibble is returned.
#'
#' Results are ordered by keyword and episode start.
#'
#' @seealso [detect_anomalies()], [decompose_trends()],
#'   [infer_frequency()]
#'
#' @examples
#' remainder <- rep(c(-2, -1, 0, 1, 2), 20)
#' remainder[25:27] <- c(15, 20, 12)
#' remainder[75:76] <- c(-15, -20)
#'
#' data <- data.frame(
#'   date = seq(
#'     as.Date("2024-01-07"),
#'     by = "week",
#'     length.out = length(remainder)
#'   ),
#'   keyword = "BMW",
#'   trend = 50,
#'   seasonal = 5,
#'   remainder = remainder
#' )
#'
#' data$observed <- with(
#'   data,
#'   trend + seasonal + remainder
#' )
#'
#' data |>
#'   detect_anomalies() |>
#'   summarise_anomalies()
#'
#' @export
summarise_anomalies <- function(data) {
  # VALIDATE INPUTS ----------------------------------------------------

  if (!is.data.frame(data)) {
    stop(
      "data must be a data frame.",
      call. = FALSE
    )
  }

  required_cols <- c(
    "date",
    "keyword",
    "observed",
    "expected",
    "remainder",
    "anomaly_score",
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

  numeric_cols <- c(
    "observed",
    "expected",
    "remainder",
    "anomaly_score",
    "relative_deviation"
  )

  numeric_valid <- vapply(
    data[numeric_cols],
    is.numeric,
    logical(1)
  )

  if (!all(numeric_valid)) {
    stop(
      "Anomaly measurement columns must be numeric: ",
      paste(
        numeric_cols[!numeric_valid],
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  if (!is.logical(data$anomaly)) {
    stop(
      "anomaly must be logical.",
      call. = FALSE
    )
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

  data <- data |>
    tibble::as_tibble() |>
    dplyr::ungroup() |>
    dplyr::select(
      dplyr::all_of(required_cols)
    )

  if (anyDuplicated(data[c("keyword", "date")]) > 0L) {
    stop(
      "Data must contain one observation per keyword per timestamp.",
      call. = FALSE
    )
  }

  # VALIDATE ANOMALY CLASSIFICATIONS -----------------------------------

  flagged <- which(data$anomaly %in% TRUE)

  if (
    any(!is.finite(data$anomaly_score[flagged])) ||
      any(
        !data$anomaly_direction[flagged] %in%
          c("positive", "negative")
      )
  ) {
    stop(
      paste(
        "Anomalous observations require finite scores",
        "and valid anomaly directions."
      ),
      call. = FALSE
    )
  }

  positive <- flagged[
    data$anomaly_direction[flagged] == "positive"
  ]

  negative <- flagged[
    data$anomaly_direction[flagged] == "negative"
  ]

  if (
    any(data$anomaly_score[positive] <= 0) ||
      any(data$anomaly_score[negative] >= 0)
  ) {
    stop(
      "Anomaly directions must agree with anomaly score signs.",
      call. = FALSE
    )
  }

  # EMPTY OUTPUT TEMPLATE ---------------------------------------------

  empty_result <- tibble::tibble(
    keyword = data$keyword[0],
    episode_id = integer(),
    anomaly_direction = character(),
    start_date = data$date[0],
    end_date = data$date[0],
    duration = integer(),
    peak_date = data$date[0],
    peak_score = double(),
    mean_observed = double(),
    mean_expected = double(),
    mean_deviation = double(),
    cumulative_observed = double(),
    cumulative_expected = double(),
    cumulative_excess = double(),
    relative_excess = double(),
    frequency = character(),
    interval_seconds = double(),
    duration_seconds = double(),
    duration_minutes = double(),
    duration_hours = double(),
    duration_days = double()
  )

  if (nrow(data) == 0L) {
    return(empty_result)
  }

  # IDENTIFY TEMPORAL RESOLUTION ---------------------------------------

  if (dplyr::n_distinct(data$date) < 2L) {
    stop(
      "At least two distinct timestamps are required.",
      call. = FALSE
    )
  }

  frequency_info <- infer_frequency(data)

  if (!frequency_info$aligned) {
    stop(
      "Timestamps do not align to a regular observation grid.",
      call. = FALSE
    )
  }

  input_frequency <- frequency_info$frequency
  interval <- as.numeric(
    frequency_info$interval_seconds
  )

  if (
    input_frequency != "monthly" &&
      (!is.finite(interval) || interval <= 0)
  ) {
    stop(
      "Unable to determine a valid sampling interval.",
      call. = FALSE
    )
  }

  if (length(flagged) == 0L) {
    return(empty_result)
  }

  # IDENTIFY CONTIGUOUS EPISODES ---------------------------------------

  episodes <- data |>
    dplyr::arrange(keyword, date) |>
    dplyr::mutate(
      timestamp = lubridate::with_tz(
        as.POSIXct(date, tz = "UTC"),
        tzone = "UTC"
      ),

      period_id = if (.env$input_frequency == "monthly") {
        lubridate::year(timestamp) * 12 + lubridate::month(timestamp)
      } else {
        as.numeric(timestamp)
      },

      is_anomaly = dplyr::coalesce(anomaly, FALSE)
    ) |>
    dplyr::group_by(keyword) |>
    dplyr::mutate(
      contiguous = if (.env$input_frequency == "monthly") {
        period_id - dplyr::lag(period_id) == 1
      } else {
        period_id - dplyr::lag(period_id) == .env$interval
      },

      new_episode = is_anomaly &
        (!dplyr::lag(
          is_anomaly,
          default = FALSE
        ) |

          dplyr::coalesce(
            anomaly_direction != dplyr::lag(anomaly_direction),
            TRUE
          ) |

          !dplyr::coalesce(
            contiguous,
            FALSE
          )),

      episode_id = cumsum(new_episode)
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(is_anomaly)

  # HELPER FUNCTIONS ---------------------------------------------------

  safe_mean <- function(x) {
    x <- x[is.finite(x)]

    if (length(x) == 0L) {
      NA_real_
    } else {
      mean(x)
    }
  }

  safe_sum <- function(x) {
    if (
      length(x) == 0L ||
        any(!is.finite(x))
    ) {
      return(NA_real_)
    }

    total <- sum(x)

    if (is.finite(total)) {
      as.numeric(total)
    } else {
      NA_real_
    }
  }

  safe_ratio <- function(numerator, denominator) {
    if (
      !is.finite(numerator) ||
        !is.finite(denominator) ||
        denominator <= 0
    ) {
      return(NA_real_)
    }

    ratio <- numerator / denominator

    if (is.finite(ratio)) {
      ratio
    } else {
      NA_real_
    }
  }

  # SUMMARISE EPISODES -------------------------------------------------

  result <- episodes |>
    dplyr::group_by(
      keyword,
      episode_id,
      anomaly_direction
    ) |>
    dplyr::summarise(
      start_date = min(date),

      end_date = max(date),

      duration = dplyr::n(),

      peak_date = date[
        which.max(abs(anomaly_score))
      ],

      peak_score = as.numeric(
        anomaly_score[
          which.max(abs(anomaly_score))
        ]
      ),

      mean_observed = safe_mean(observed),

      mean_expected = safe_mean(expected),

      mean_deviation = safe_mean(relative_deviation),

      cumulative_observed = safe_sum(observed),

      cumulative_expected = safe_sum(expected),

      cumulative_excess = safe_sum(remainder),

      relative_excess = safe_ratio(
        cumulative_excess,
        cumulative_expected
      ),

      .groups = "drop"
    )

  # ADD TEMPORAL METADATA ----------------------------------------------

  result <- result |>
    dplyr::mutate(
      frequency = .env$input_frequency,

      interval_seconds = .env$interval,

      duration_seconds = duration * interval_seconds,

      duration_minutes = duration_seconds / 60,

      duration_hours = duration_seconds / 3600,

      duration_days = duration_seconds / 86400
    )

  # FINAL OUTPUT -------------------------------------------------------

  result |>
    dplyr::select(
      dplyr::all_of(names(empty_result))
    ) |>
    dplyr::arrange(
      keyword,
      start_date
    )
}
