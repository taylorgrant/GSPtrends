#' Automotive Google Trends Search Interest
#'
#' A calibrated dataset of weekly Google Trends search interest
#' for ten luxury automotive brands in the United States, covering
#' December 19, 2021 through December 20, 2026.
#'
#' @format A tibble with 2,620 rows and 13 variables:
#' \describe{
#'   \item{date}{Observation timestamp in UTC, representing the
#'     start of the weekly reporting period.}
#'   \item{hits}{Numeric search interest on the original query's
#'     normalized scale.}
#'   \item{hits_raw}{Character representation of the search
#'     interest value prior to numeric parsing.}
#'   \item{hits_status}{Measurement status: observed, censored,
#'     reported_zero, or missing.}
#'   \item{keyword}{Search term associated with the automotive brand.}
#'   \item{geo}{Geographic region (US).}
#'   \item{time}{Requested Google Trends date range.}
#'   \item{gprop}{Google search property (web).}
#'   \item{category}{Google Trends category identifier.
#'     The dataset uses category 47 (Autos & Vehicles).}
#'   \item{is_partial}{Logical indicator of whether Google
#'     identifies the reporting period as incomplete.}
#'   \item{query}{Identifier of the source query selected
#'     during consolidation.}
#'   \item{scale}{Multiplicative cross-query calibration factor.}
#'   \item{hits_calibrated}{Calibrated search interest, calculated
#'     as hits multiplied by scale.}
#' }
#'
#' @details
#' The dataset contains weekly search interest for Acura, Audi,
#' BMW, Cadillac, Genesis, Lexus, Lincoln, Mercedes,
#' Porsche, and Volvo.
#'
#' The search term Mercedes is used to represent Mercedes-Benz.
#'
#' Search interest was retrieved using multiple overlapping
#' Google Trends queries, calibrated onto a common relative
#' scale, and consolidated using measurement quality and
#' resolution criteria.
#'
#' The dataset is intended to demonstrate retrieval, calibration,
#' share of search, temporal analysis, anomaly detection,
#' competitive dynamics, and visualization.
#'
#' Calibrated search interest represents relative search
#' intensity, not absolute search volume. Searches are restricted
#' to the Autos & Vehicles category to reduce contamination
#' from non-automotive searches associated with ambiguous
#' search terms. Category filtering reduces, but does not
#' necessarily eliminate, semantic ambiguity.
#'
#' The dataset is a static snapshot. Repeating the original
#' Google Trends queries may produce different results due to
#' sampling and historical data revisions.
#'
#' @source
#' Google Trends (\url{https://trends.google.com/}).
#' Search interest data were retrieved and calibrated using GSPtrends.
#' The package's MIT license applies to its original software code
#' and does not grant additional rights to the underlying
#' Google Trends data.
#'
#' @seealso [get_trends()], [calculate_share()], [query_summary()],
#'   [decompose_trends()], [plot_interest()]
#'
#' @examples
#' data(automotive_trends)
#'
#' head(automotive_trends)
#'
#' plot_interest(automotive_trends)
"automotive_trends"

#' Google Trends category taxonomy
#'
#' A hierarchical reference dataset containing Google Trends category
#' identifiers, category names, and their relationships within the
#' Google Trends classification system.
#'
#' @format A tibble with five variables:
#' \describe{
#'   \item{category_id}{Integer Google Trends category identifier.}
#'   \item{category}{Category name.}
#'   \item{parent_id}{Identifier of the immediate parent category.
#'     Missing for the root category.}
#'   \item{depth}{Hierarchical depth, with zero representing the
#'     root category.}
#'   \item{category_path}{Full hierarchical path from the root
#'     to the category.}
#' }
#'
#' @details
#' Category identifiers can be supplied to the `category` argument
#' of [get_trends()] and [fetch_trends()].
#'
#' Category zero represents all categories.
#'
#' Categories may appear under multiple parent categories or
#' hierarchical paths. Consequently, `category_id` is not a unique
#' row identifier.
#'
#' The dataset represents a static snapshot of the Google Trends
#' category taxonomy retrieved on December 23, 2026. Category
#' definitions and availability may change over time.
#'
#' @source
#' Google Trends (\url{https://trends.google.com/}).
#' Retrieved from the Google Trends category picker endpoint.
#' The package's MIT license does not grant additional rights
#' to the underlying Google Trends data.
#'
#' @examples
#' # Find automotive categories
#' subset(trends_categories, grepl("Autos & Vehicles", category_path))
#'
#' # List top-level categories
#' subset(trends_categories, depth == 1)
#'
#' # Look up a specific category
#' subset(trends_categories, category_id == 47)
"trends_categories"
