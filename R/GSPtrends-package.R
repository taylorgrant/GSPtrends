#' GSPtrends: Google Trends Retrieval, Calibration, and Search Interest Analysis
#'
#' @description
#' GSPtrends provides tools for retrieving, calibrating, analyzing,
#' and visualizing Google Trends search interest data.
#'
#' The package addresses limitations associated with independently
#' normalized queries, restricted comparison sizes, and integer-valued
#' interest scores through adaptive query planning, cross-query
#' calibration, and measurement quality assessment.
#'
#' Its analytical functions support competitive search interest analysis,
#' including share of search, performance measurement, time series
#' decomposition, momentum, seasonality, anomaly detection, event
#' analysis, and competitive benchmarking.
#'
#' @section Retrieval and calibration:
#'
#' - [get_trends()]: Retrieve and calibrate search interest across
#'   multiple queries, with adaptive refinement and checkpoint support.
#' - [fetch_trends()]: Retrieve search interest for an individual
#'   Google Trends comparison.
#' - [search_topics()]: Discover Google Trends topic identifiers.
#' - [parse_trends()]: Parse reported interest values and preserve
#'   measurement status information.
#'
#' For most applications, [get_trends()] is the recommended entry point.
#' It coordinates retrieval, calibration, measurement quality assessment,
#' and adaptive refinement.
#'
#' @section Measurement quality and temporal structure:
#'
#' - [assess_quality()]: Evaluate measurement resolution, estimated
#'   relative quantization error, and observation completeness.
#' - [infer_frequency()]: Identify sampling frequency, temporal
#'   regularity, and seasonal characteristics.
#'
#' Calibration bounds describe feasible scaling factors under an
#' assumed rounding model. They are not statistical confidence intervals.
#' Measurement quality diagnostics characterize the resolution of
#' reported interest values rather than their validity as measures
#' of consumer demand.
#'
#' @section Data preparation and transformation:
#'
#' - [calculate_share()]: Calculate share of search across a
#'   defined competitive set.
#' - [transform_interest()]: Transform interest using baseline
#'   indexing, conventional standardization, or robust standardization.
#' - [smooth_interest()]: Calculate moving averages over configurable
#'   observation windows.
#'
#' @section Performance measurement:
#'
#' - [query_summary()]: Summarize search interest, share, recent
#'   performance, period-over-period changes, and year-over-year changes.
#' - [period_summary()]: Aggregate search interest into calendar
#'   periods and calculate comparative performance metrics.
#'
#' @section Time series decomposition and momentum:
#'
#' - [decompose_trends()]: Separate observed search interest into
#'   underlying trend, seasonal, and remainder components using STL.
#' - [decomposition_summary()]: Summarize trend strength, seasonal
#'   strength, underlying growth, and trend momentum.
#' - [momentum_summary()]: Compare recent performance across observed,
#'   seasonally adjusted, and underlying trend components.
#'
#' These functions help distinguish changes in observed interest from
#' recurring seasonal patterns and longer-term movements.
#'
#' @section Seasonal profiling:
#'
#' - [seasonal_profile()]: Estimate recurring patterns in search
#'   interest across seasonal positions.
#' - [seasonal_summary()]: Summarize seasonal timing, magnitude,
#'   amplitude, and observation coverage.
#'
#' @section Anomaly detection:
#'
#' - [detect_anomalies()]: Identify unusual deviations from estimated
#'   trend and seasonal components using robust standardized residuals.
#' - [summarise_anomalies()]: Consolidate consecutive anomalous
#'   observations into episodes and summarize their duration and magnitude.
#'
#' Anomaly scores are descriptive diagnostic measures rather than
#' formal statistical hypothesis tests.
#'
#' @section Event analysis and competitive dynamics:
#'
#' - [event_analysis()]: Evaluate changes in search interest during
#'   and following a specified event relative to a pre-event baseline.
#' - [competitive_dynamics()]: Estimate relationships between individual
#'   search interest series and leave-one-out competitive benchmarks.
#'
#' These methods characterize historical patterns and relative
#' performance. They do not establish causal relationships or isolate
#' the incremental effects of marketing activity.
#'
#' @section Visualization:
#'
#' GSPtrends provides visualization functions that return customizable
#' ggplot2 objects:
#'
#' - [plot_interest()]: Observed, smoothed, and transformed interest.
#' - [plot_share()]: Competitive share of search.
#' - [plot_summary()]: Comparative performance scatterplots and
#'   bubble charts.
#' - [plot_decomposition()]: Time series decomposition components.
#' - [plot_trend()]: Underlying trends and seasonally adjusted interest.
#' - [plot_seasonal_profile()]: Recurring seasonal patterns.
#' - [plot_anomalies()]: Observed and expected interest with anomalies.
#' - [plot_event()]: Search interest surrounding a specified event.
#'
#' @section Example dataset:
#'
#' The [automotive_trends] dataset contains five years of calibrated
#' weekly search interest for ten luxury automotive brands in the
#' United States.
#'
#' The dataset supports reproducible examples without requiring
#' additional Google Trends requests.
#'
#' @section Typical analytical workflow:
#'
#' 1. Retrieve and calibrate search interest using [get_trends()].
#' 2. Review calibration factors and measurement quality diagnostics.
#' 3. Calculate share of search, transformations, and moving averages.
#' 4. Summarize comparative performance across relevant time horizons.
#' 5. Decompose search interest to distinguish trend and seasonality.
#' 6. Investigate unusual movements using anomaly detection,
#'    event analysis, and competitive benchmarking.
#' 7. Visualize and interpret results in their broader business context.
#'
#' @section Interpretation and limitations:
#'
#' Google Trends reports relative search activity rather than absolute
#' search counts. Calibrated interest remains a relative measure.
#'
#' Share of search is conditional on the selected competitive set and
#' should not be interpreted as sales market share.
#'
#' Search-term selection, geography, category, search property,
#' temporal resolution, and retrieval date can influence results.
#' Calibration improves comparability under its assumptions but
#' does not eliminate Google Trends sampling variability or other
#' sources of measurement uncertainty.
#'
#' GSPtrends relies on Google Trends web endpoints whose availability
#' and behavior may change. Requests may be subject to rate limiting.
#'
#' @seealso
#' [get_trends()], [automotive_trends]
#'
#' @keywords internal
"_PACKAGE"
