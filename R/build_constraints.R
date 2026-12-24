#' Construct Cross-Query Calibration Constraints
#'
#' Calculates feasible multiplicative scaling intervals between
#' Google Trends queries using overlapping keywords and timestamps.
#'
#' @param data A data frame containing the columns `query`, `date`,
#'   `keyword`, `hits` and `hits_status`.
#'
#' @details
#' For each pair of queries, observations are matched by keyword
#' and timestamp. Only observations classified as `"observed"`
#' with search interest values of at least 1 are used.
#'
#' Under a nearest-integer rounding model, a matched pair of
#' reported values x and y implies a feasible scaling interval
#' from (x - 0.5) / (y + 0.5) to (x + 0.5) / (y - 0.5).
#'
#' The scaling factor maps the target query onto the reference
#' query's scale.
#'
#' Intervals are intersected across all matched observations
#' for each overlapping keyword. A constraint is feasible when
#' its lower bound does not exceed its upper bound.
#'
#' These bounds represent deterministic feasibility intervals
#' under the rounding model, not statistical confidence intervals.
#' Infeasible constraints may arise from sampling variability,
#' temporal misalignment or violations of the rounding model.
#'
#' Partial or otherwise unsuitable observations should be
#' excluded before calling this function.
#'
#' @return A tibble containing one row per query pair and
#'   overlapping keyword, with the following columns:
#'   \describe{
#'     \item{reference}{Reference query identifier.}
#'     \item{target}{Target query identifier.}
#'     \item{feasible}{Whether the scaling interval is non-empty.}
#'     \item{keyword}{Overlapping keyword.}
#'     \item{n}{Number of matched observations.}
#'     \item{lower_bound}{Lower bound of the scaling interval.}
#'     \item{upper_bound}{Upper bound of the scaling interval.}
#'   }
#'
#'   Returns a zero-row tibble if fewer than two queries are
#'   supplied or no eligible observations overlap.
#'
#' @keywords internal
#' @noRd
build_constraints <- function(data) {
  # VALIDATE INPUT -------------------------------------------------------

  required_columns <- c(
    "query",
    "date",
    "keyword",
    "hits",
    "hits_status"
  )

  if (
    !is.data.frame(data) ||
      !all(required_columns %in% names(data))
  ) {
    stop(
      "data must contain: ",
      paste(required_columns, collapse = ", "),
      call. = FALSE
    )
  }

  if (!is.numeric(data$hits)) {
    stop("hits must be numeric.", call. = FALSE)
  }

  if (
    anyNA(data$query) ||
      anyNA(data$date) ||
      anyNA(data$keyword)
  ) {
    stop(
      "query, date and keyword must not contain missing values.",
      call. = FALSE
    )
  }

  if (
    anyDuplicated(
      data[c("query", "date", "keyword")]
    ) >
      0L
  ) {
    stop(
      "Duplicate query-date-keyword observations detected.",
      call. = FALSE
    )
  }

  # INITIALIZE OUTPUT ----------------------------------------------------

  empty_constraints <- tibble::tibble(
    reference = character(),
    target = character(),
    feasible = logical(),
    keyword = character(),
    n = integer(),
    lower_bound = double(),
    upper_bound = double()
  )

  queries <- unique(as.character(data$query))

  if (length(queries) < 2L) {
    return(empty_constraints)
  }

  # SELECT ELIGIBLE OBSERVATIONS -----------------------------------------

  eligible <- data |>
    dplyr::ungroup() |>
    dplyr::mutate(
      query = as.character(query),
      keyword = as.character(keyword)
    ) |>
    dplyr::filter(
      hits_status == "observed",
      hits >= 1
    )

  if (
    any(!is.finite(eligible$hits)) ||
      any(eligible$hits > 100) ||
      any(eligible$hits != floor(eligible$hits))
  ) {
    stop(
      "Eligible hits must be finite integer values from 1 to 100.",
      call. = FALSE
    )
  }

  # CONSTRUCT QUERY PAIRS ------------------------------------------------

  pairs <- utils::combn(
    queries,
    2L,
    simplify = FALSE
  )

  # CALCULATE FEASIBLE INTERVALS ------------------------------------------

  constraints <- purrr::map_dfr(
    pairs,
    function(p) {
      x <- eligible |>
        dplyr::filter(query == p[1L]) |>
        dplyr::select(date, keyword, x = hits)

      y <- eligible |>
        dplyr::filter(query == p[2L]) |>
        dplyr::select(date, keyword, y = hits)

      matched <- dplyr::inner_join(
        x,
        y,
        by = c("date", "keyword"),
        relationship = "one-to-one"
      )

      if (nrow(matched) == 0L) {
        return(empty_constraints)
      }

      matched |>
        dplyr::group_by(keyword) |>
        dplyr::summarise(
          n = dplyr::n(),
          lower_bound = max((x - 0.5) / (y + 0.5)),
          upper_bound = min((x + 0.5) / (y - 0.5)),
          .groups = "drop"
        ) |>
        dplyr::mutate(
          reference = p[1L],
          target = p[2L],
          feasible = lower_bound <= upper_bound,
          .before = 1
        )
    }
  )

  dplyr::bind_rows(
    empty_constraints,
    constraints
  )
}
