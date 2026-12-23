
<!-- README.md is generated from README.Rmd. Please edit that file. -->

# GSPtrends

**Google Trends retrieval, calibration, and search interest analysis.**

GSPtrends is an R package for retrieving, calibrating, and analyzing
Google Trends search interest data.

Google Trends provides a valuable measure of consumer search behavior,
but its five-term comparison limit, independent query normalization, and
integer-valued search interest scores introduce challenges when
analyzing larger competitive sets.

GSPtrends addresses these challenges through adaptive query planning,
cross-query calibration, and measurement quality assessment, alongside a
comprehensive suite of analytical and visualization tools.

## Key capabilities

- Retrieval across more than five search terms
- Cross-query calibration onto a common relative scale
- Adaptive refinement of low-resolution measurements
- Measurement quality assessment
- Share of search analysis
- Period-over-period and year-over-year comparisons
- Time series decomposition and momentum analysis
- Seasonal profiling
- Anomaly detection
- Event analysis
- Competitive dynamics
- Support for multiple temporal resolutions

## Installation

Install the development version from GitHub:

``` r
# Replace OWNER with the GitHub repository owner.
remotes::install_github(
  "OWNER/GSPtrends",
  ref = "v2_rewrite"
)
```

## Getting started

``` r
library(GSPtrends)
library(dplyr)
```

### Retrieving search interest

The following example retrieves five years of weekly Google Trends
search interest for ten luxury automotive brands in the United States.

Searches are restricted to the Autos & Vehicles category to reduce
ambiguity associated with search terms such as Lincoln and Genesis.

``` r
keywords <- c(
  "Acura",
  "Audi",
  "BMW",
  "Cadillac",
  "Genesis",
  "Lexus",
  "Lincoln",
  "Mercedes",
  "Porsche",
  "Volvo"
)

automotive_results <- get_trends(
  keywords = keywords,
  anchor = "BMW",
  geo = "US",
  time = "2021-12-19 2026-12-20",
  category = 47,
  max_refinements = 5L,
  delay = 90,
  checkpoint = "automotive_checkpoint.rds"
)
```

GSPtrends automatically divides the search terms into overlapping
queries, estimates calibration factors, assesses measurement quality,
and requests additional comparisons when necessary and feasible.

### Cross-query calibration

Google Trends independently normalizes each query, meaning that search
interest values from separate queries cannot be directly compared.

GSPtrends uses overlapping search terms to estimate multiplicative
calibration factors that place observations on a common relative scale.

``` r
automotive_results$queries
#> $q1
#> [1] "BMW"      "Acura"    "Audi"     "Cadillac" "Genesis" 
#> 
#> $q2
#> [1] "BMW"      "Lexus"    "Lincoln"  "Mercedes" "Porsche" 
#> 
#> $q3
#> [1] "BMW"   "Volvo"
```

``` r
automotive_results$factors
#> # A tibble: 3 × 5
#>   query lower upper scale relative_width
#>   <chr> <dbl> <dbl> <dbl>          <dbl>
#> 1 q1    1      1        1         0     
#> 2 q2    0.990  1.01     1         0.0200
#> 3 q3    0.990  1.01     1         0.0200
```

The lower and upper bounds represent feasible calibration factors under
the assumed rounding model. They are not statistical confidence
intervals.

### Measurement quality

Search terms with relatively low search interest can suffer from limited
measurement resolution when compared with substantially more popular
terms.

GSPtrends assesses measurement quality and can adaptively retrieve
additional comparisons to improve resolution.

``` r
automotive_results$preferred |>
  select(
    keyword,
    query,
    mean_hits,
    relative_quantization_rmse,
    quality
  ) |>
  arrange(desc(mean_hits))
#> # A tibble: 10 × 5
#>    keyword  query mean_hits relative_quantization_rmse quality 
#>    <chr>    <chr>     <dbl>                      <dbl> <chr>   
#>  1 BMW      q1         84.4                    0.00342 adequate
#>  2 Lexus    q2         57.3                    0.00503 adequate
#>  3 Mercedes q2         55.2                    0.00523 adequate
#>  4 Audi     q1         48.1                    0.00600 adequate
#>  5 Cadillac q1         33.0                    0.00876 adequate
#>  6 Porsche  q2         31.8                    0.00909 adequate
#>  7 Acura    q1         28.3                    0.0102  adequate
#>  8 Volvo    q3         23.9                    0.0121  adequate
#>  9 Genesis  q1         15.6                    0.0185  adequate
#> 10 Lincoln  q2         13.8                    0.0209  adequate
```

## Example dataset

GSPtrends includes a calibrated dataset containing 2,620 weekly
observations across ten automotive brands, covering December 2021
through December 2026.

The remaining examples use this bundled dataset and do not require live
requests to Google Trends.

``` r
data(automotive_trends)

automotive_trends |>
  select(date, keyword, hits, scale, hits_calibrated) |>
  head(10)
#> # A tibble: 10 × 5
#>    date                keyword  hits scale hits_calibrated
#>    <dttm>              <chr>   <dbl> <dbl>           <dbl>
#>  1 2021-12-19 00:00:00 Acura      27     1              27
#>  2 2021-12-26 00:00:00 Acura      28     1              28
#>  3 2022-01-02 00:00:00 Acura      26     1              26
#>  4 2022-01-09 00:00:00 Acura      25     1              25
#>  5 2022-01-16 00:00:00 Acura      26     1              26
#>  6 2022-01-23 00:00:00 Acura      26     1              26
#>  7 2022-01-30 00:00:00 Acura      28     1              28
#>  8 2022-02-06 00:00:00 Acura      29     1              29
#>  9 2022-02-13 00:00:00 Acura      29     1              29
#> 10 2022-02-20 00:00:00 Acura      30     1              30
```

## Search interest

Calibrated search interest allows direct relative comparisons across
search terms retrieved from multiple queries.

``` r
plot_interest(automotive_trends)
```

<img src="man/figures/README-search-interest-1.png" alt="" width="100%" />

### Smoothed search interest

Moving averages help distinguish underlying movements in search interest
from short-term fluctuations.

``` r
smoothed <- smooth_interest(
  automotive_trends,
  window = 13
)

plot_interest(smoothed, value = "hits_smoothed")
```

<img src="man/figures/README-smoothed-interest-1.png" alt="" width="100%" />

## Share of search

Share of search expresses each search term’s calibrated interest as a
proportion of total calibrated interest across the selected competitive
set.

``` r
shares <- calculate_share(automotive_trends)

plot_share(shares)
```

<img src="man/figures/README-share-of-search-1.png" alt="" width="100%" />

Share of search is conditional on the selected search terms and should
not be interpreted as market share or share of all automotive searches.

## Performance summaries

GSPtrends summarizes search interest, share of search, recent
performance, period-over-period changes, and year-over-year changes
across configurable time horizons.

``` r
summary <- query_summary(automotive_trends)

summary |>
  select(
    keyword,
    mean_interest,
    mean_share,
    period_change_13,
    yoy_change_13
  )
#> # A tibble: 10 × 5
#>    keyword  mean_interest mean_share period_change_13 yoy_change_13
#>    <chr>            <dbl>      <dbl>            <dbl>         <dbl>
#>  1 BMW               84.4     0.216           -0.105        0.0144 
#>  2 Lexus             57.3     0.146           -0.117        0.0321 
#>  3 Mercedes          55.2     0.141           -0.173       -0.0518 
#>  4 Audi              48.1     0.123           -0.109       -0.0253 
#>  5 Cadillac          33.0     0.0842          -0.150       -0.00935
#>  6 Porsche           31.7     0.0811          -0.0585      -0.0337 
#>  7 Acura             28.3     0.0723          -0.136       -0.00865
#>  8 Volvo             23.9     0.0612          -0.142       -0.0211 
#>  9 Genesis           15.6     0.0398          -0.113       -0.0200 
#> 10 Lincoln           13.8     0.0354          -0.128       -0.0298
```

### Competitive performance visualization

Compare brands on their relative search interest and recent performance.

``` r
plot_summary(
  summary,
  x = "mean_share",
  y = "yoy_change_13",
  size = "mean_interest"
)
```

<img src="man/figures/README-performance-plot-1.png" alt="" width="100%" />

## Calendar period comparisons

Aggregate search interest into calendar periods and calculate
period-over-period and year-over-year changes.

``` r
quarterly <- period_summary(
  automotive_trends,
  period = "quarterly"
)

quarterly |>
  filter(keyword == "BMW") |>
  select(
    keyword,
    period_start,
    mean_interest,
    mean_share,
    period_change,
    yoy_change
  ) |>
  tail(8)
#> # A tibble: 8 × 6
#>   keyword period_start        mean_interest mean_share period_change yoy_change
#>   <chr>   <dttm>                      <dbl>      <dbl>         <dbl>      <dbl>
#> 1 BMW     2024-10-01 00:00:00          82.8      0.214      -0.0652     0.0477 
#> 2 BMW     2025-01-01 00:00:00          84.8      0.214       0.0242     0.0251 
#> 3 BMW     2025-04-01 00:00:00          90.3      0.220       0.0653     0.0271 
#> 4 BMW     2025-07-01 00:00:00          89.8      0.216      -0.00596    0.0139 
#> 5 BMW     2025-10-01 00:00:00          79.8      0.210      -0.111     -0.0353 
#> 6 BMW     2026-01-01 00:00:00          86.3      0.215       0.0809     0.0181 
#> 7 BMW     2026-04-01 00:00:00          92.5      0.216       0.0713     0.0239 
#> 8 BMW     2026-07-01 00:00:00          90.5      0.213      -0.0216     0.00771
```

## Time series decomposition

Separate observed search interest into underlying trend, seasonal
patterns, and irregular fluctuations using STL decomposition.

``` r
decomposed <- decompose_trends(automotive_trends)

plot_decomposition(
  decomposed,
  keywords = c("BMW", "Mercedes")
)
```

<img src="man/figures/README-decomposition-1.png" alt="" width="100%" />

### Underlying trends

Compare underlying trends across competing brands while reducing the
influence of recurring seasonal patterns.

``` r
plot_trend(
  decomposed,
  keywords = c("BMW", "Mercedes", "Audi", "Lexus")
)
```

<img src="man/figures/README-underlying-trends-1.png" alt="" width="100%" />

### Trend and seasonal strength

Quantify the relative strength of underlying trends and seasonal
patterns for each search term.

``` r
decomposition_summary(decomposed) |>
  select(
    keyword,
    trend_strength,
    seasonal_strength,
    trend_change
  )
#> # A tibble: 10 × 4
#>    keyword  trend_strength seasonal_strength trend_change
#>    <chr>             <dbl>             <dbl>        <dbl>
#>  1 Acura             0.370             0.679      0.0402 
#>  2 Audi              0.177             0.648      0.00481
#>  3 BMW               0.492             0.718      0.0849 
#>  4 Cadillac          0.599             0.608      0.0492 
#>  5 Genesis           0.181             0.627      0.0857 
#>  6 Lexus             0.873             0.448      0.374  
#>  7 Lincoln           0.359             0.642     -0.0890 
#>  8 Mercedes          0.180             0.613     -0.0700 
#>  9 Porsche           0.722             0.455      0.150  
#> 10 Volvo             0.154             0.618     -0.0223
```

## Momentum analysis

Observed search interest can change because of underlying growth,
recurring seasonality, or short-term fluctuations.

GSPtrends compares momentum across observed, seasonally adjusted, and
trend components.

``` r
momentum_summary(decomposed) |>
  select(
    keyword,
    observed_momentum_13,
    adjusted_momentum_13,
    trend_momentum_13
  )
#> # A tibble: 10 × 4
#>    keyword  observed_momentum_13 adjusted_momentum_13 trend_momentum_13
#>    <chr>                   <dbl>                <dbl>             <dbl>
#>  1 BMW                   -0.105              -0.00788          -0.00297
#>  2 Lexus                 -0.117              -0.0619            0.00536
#>  3 Mercedes              -0.173              -0.0703           -0.00996
#>  4 Audi                  -0.109              -0.0175           -0.00768
#>  5 Cadillac              -0.150              -0.0360           -0.00225
#>  6 Porsche               -0.0585             -0.00187          -0.00671
#>  7 Acura                 -0.136              -0.0237           -0.00490
#>  8 Volvo                 -0.142              -0.0160           -0.0112 
#>  9 Genesis               -0.113              -0.0453           -0.00941
#> 10 Lincoln               -0.128              -0.0328           -0.00559
```

## Seasonal profiling

Identify recurring patterns in search behavior and compare seasonal
effects across brands.

``` r
seasonality <- seasonal_profile(decomposed)

plot_seasonal_profile(
  seasonality,
  type = "heatmap"
)
```

<img src="man/figures/README-seasonal-profile-1.png" alt="" width="100%" />

### Seasonal strength and timing

``` r
seasonal_summary(seasonality)
#> # A tibble: 10 × 18
#>    keyword  frequency method peak_period peak_label peak_effect peak_index
#>    <chr>    <chr>     <chr>        <dbl> <chr>            <dbl>      <dbl>
#>  1 Genesis  weekly    median           6 W06             0.534        153.
#>  2 Cadillac weekly    median          29 W29             0.133        113.
#>  3 Acura    weekly    median          29 W29             0.113        111.
#>  4 Volvo    weekly    median          30 W30             0.113        111.
#>  5 Mercedes weekly    median          32 W32             0.111        111.
#>  6 Lincoln  weekly    median          33 W33             0.0973       110.
#>  7 BMW      weekly    median          32 W32             0.0891       109.
#>  8 Audi     weekly    median          31 W31             0.0851       109.
#>  9 Porsche  weekly    median          21 W21             0.0931       109.
#> 10 Lexus    weekly    median          33 W33             0.0701       107.
#> # ℹ 11 more variables: trough_period <dbl>, trough_label <chr>,
#> #   trough_effect <dbl>, trough_index <dbl>, amplitude <dbl>,
#> #   seasonal_sd <dbl>, mean_abs_effect <dbl>, n_periods <int>, min_n <dbl>,
#> #   median_n <dbl>, max_n <dbl>
```

## Anomaly detection

Identify unusually high or low search interest relative to the estimated
trend and seasonal components using robust standardized residuals.

``` r
anomalies <- detect_anomalies(decomposed)

plot_anomalies(
  anomalies,
  keywords = c("BMW", "Mercedes", "Lexus")
)
```

<img src="man/figures/README-anomalies-1.png" alt="" width="100%" />

Consecutive anomalous observations can also be consolidated into
episodes to characterize their duration, magnitude, and cumulative
deviation from expected interest.

``` r
summarise_anomalies(anomalies) |>
  arrange(desc(abs(cumulative_excess))) |>
  head(10)
#> # A tibble: 10 × 21
#>    keyword  episode_id anomaly_direction start_date          end_date           
#>    <chr>         <int> <chr>             <dttm>              <dttm>             
#>  1 Genesis           5 positive          2023-02-12 00:00:00 2023-02-19 00:00:00
#>  2 Cadillac          4 positive          2026-04-26 00:00:00 2026-05-03 00:00:00
#>  3 Lexus             1 positive          2023-06-04 00:00:00 2023-06-11 00:00:00
#>  4 Lexus             3 positive          2026-07-12 00:00:00 2026-07-12 00:00:00
#>  5 BMW               2 positive          2024-06-09 00:00:00 2024-06-09 00:00:00
#>  6 BMW               3 positive          2026-07-26 00:00:00 2026-07-26 00:00:00
#>  7 Genesis          12 positive          2026-02-15 00:00:00 2026-02-22 00:00:00
#>  8 Mercedes          4 positive          2026-04-12 00:00:00 2026-04-12 00:00:00
#>  9 BMW               1 positive          2022-02-13 00:00:00 2022-02-13 00:00:00
#> 10 Mercedes          3 positive          2026-03-29 00:00:00 2026-03-29 00:00:00
#> # ℹ 16 more variables: duration <int>, peak_date <dttm>, peak_score <dbl>,
#> #   mean_observed <dbl>, mean_expected <dbl>, mean_deviation <dbl>,
#> #   cumulative_observed <dbl>, cumulative_expected <dbl>,
#> #   cumulative_excess <dbl>, relative_excess <dbl>, frequency <chr>,
#> #   interval_seconds <dbl>, duration_seconds <dbl>, duration_minutes <dbl>,
#> #   duration_hours <dbl>, duration_days <dbl>
```

## Event analysis

Examine changes in search interest surrounding a defined event, relative
to a pre-event baseline.

``` r
event <- event_analysis(
  automotive_trends,
  event_start = "2025-02-09",
  event_name = "Super Bowl LIX",
  pre_periods = 8,
  post_periods = 8
)

plot_event(
  event,
  keywords = c("BMW", "Mercedes", "Lexus", "Cadillac"),
  metric = "lift"
)
```

<img src="man/figures/README-event-analysis-1.png" alt="" width="100%" />

``` r
event$summary |>
  select(
    keyword,
    event_lift,
    peak_lift,
    post_lift,
    retained_lift
  )
#> # A tibble: 10 × 5
#>    keyword  event_lift peak_lift post_lift retained_lift
#>    <chr>         <dbl>     <dbl>     <dbl>         <dbl>
#>  1 Genesis      0.460     0.460    0.0635          0.138
#>  2 BMW         -0.0667   -0.0667   0.0727         NA    
#>  3 Lincoln     -0.0680   -0.0680   0.0583         NA    
#>  4 Volvo       -0.0833   -0.0833   0.0521         NA    
#>  5 Acura       -0.0877   -0.0877   0.0702         NA    
#>  6 Cadillac    -0.0902   -0.0902   0.110          NA    
#>  7 Audi        -0.111    -0.111    0.0491         NA    
#>  8 Mercedes    -0.111    -0.111    0.0139         NA    
#>  9 Lexus       -0.124    -0.124   -0.00811        NA    
#> 10 Porsche     -0.128    -0.128   -0.00376        NA
```

Event analysis measures deviations from a historical baseline. It does
not establish that the event caused the observed changes in search
interest.

## Competitive dynamics

Distinguish brand-specific search interest movements from broader
movements across the competitive set.

GSPtrends constructs a leave-one-out competitive benchmark for each
search term and estimates its relationship with that benchmark.

``` r
competitive <- competitive_dynamics(automotive_trends)

competitive$summary |>
  select(
    keyword,
    competitive_beta,
    competitive_correlation,
    r_squared,
    residual_sd
  )
#> # A tibble: 10 × 5
#>    keyword  competitive_beta competitive_correlation r_squared residual_sd
#>    <chr>               <dbl>                   <dbl>     <dbl>       <dbl>
#>  1 Acura               1.24                    0.877    0.769        0.481
#>  2 BMW                 1.21                    0.856    0.733        0.517
#>  3 Audi                1.18                    0.834    0.696        0.552
#>  4 Volvo               1.05                    0.751    0.565        0.660
#>  5 Cadillac            1.01                    0.726    0.527        0.688
#>  6 Mercedes            0.862                   0.629    0.396        0.777
#>  7 Lexus               0.750                   0.553    0.306        0.833
#>  8 Porsche             0.744                   0.549    0.301        0.836
#>  9 Lincoln             0.725                   0.536    0.287        0.844
#> 10 Genesis             0.280                   0.217    0.0469       0.976
```

### Brand-specific movements

``` r
library(ggplot2)

competitive$data |>
  filter(keyword %in% c("BMW", "Mercedes", "Lexus")) |>
  ggplot(aes(date, residual, color = keyword)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(linewidth = 0.7) +
  facet_wrap(~keyword, ncol = 1) +
  labs(
    title = "Brand-specific search interest movements",
    subtitle = "Residual deviations from competitive benchmarks",
    x = NULL,
    y = "Standardized residual",
    color = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "none")
```

<img src="man/figures/README-competitive-residuals-1.png" alt="" width="100%" />

These residuals represent movements not explained by the specified
competitive benchmark. They should not be interpreted as causal
estimates of marketing effectiveness.

## Data source

Google Trends (<https://trends.google.com/>).

The example data represents a static snapshot. Repeating the original
queries may produce different results due to sampling and historical
data revisions.
