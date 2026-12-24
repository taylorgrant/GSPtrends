
<!-- README.md is generated from README.Rmd. Please edit that file. -->

# GSPtrends

**Google Trends retrieval, calibration, and competitive search interest
analysis in R.**

Google Trends provides a valuable measure of relative search behavior,
but independently normalized queries, a five-term comparison limit, and
integer-valued interest scores make it difficult to analyze larger
competitive sets reliably.

GSPtrends addresses these challenges through adaptive query planning,
cross-query calibration, and measurement quality assessment. It also
provides analytical tools for distinguishing changes in competitive
position, underlying trends, recurring seasonality, and unusual search
activity.

## Key capabilities

- Retrieve and calibrate search interest across more than five search
  terms.
- Adaptively refine queries to improve measurement resolution.
- Assess measurement quality and feasible calibration bounds.
- Analyze share of search, indexed growth, and standardized interest.
- Summarize period-over-period and year-over-year performance.
- Decompose time series and compare observed, adjusted, and trend
  momentum.
- Identify seasonal patterns, anomalies, and event-related changes.
- Benchmark individual brands against their competitive set.
- Visualize results with customizable ggplot2 graphics.

GSPtrends supports multiple temporal resolutions, from intraday to
monthly observations. Analytical windows adapt to the available sampling
frequency; some methods, such as seasonal decomposition, require
sufficient history.

## Installation

Install the development version from GitHub:

``` r
# install.packages("remotes")
remotes::install_github(
  "taylorgrant/GSPtrends"
)
```

## Getting started

``` r
library(GSPtrends)
library(dplyr)
library(ggplot2)
library(stringr)
```

### Retrieving search interest

The following example retrieves five years of weekly Google Trends
search interest for ten luxury automotive brands in the United States.
The search terms are restricted to the Autos & Vehicles category to
reduce ambiguity associated with names such as Lincoln and Genesis.

A fixed date range makes the example reproducible in scope, although
Google Trends values may change between retrievals.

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

GSPtrends divides the search terms into overlapping queries, estimates
calibration factors, assesses measurement quality, and requests
additional comparisons when necessary and feasible.

The delay and checkpoint support a more conservative, resumable
retrieval workflow. Google Trends can still rate-limit requests, so a
fixed delay does not guarantee successful retrieval. Check the returned
status, stop reason, and measurement diagnostics before analyzing new
results.

The retrieval chunk above is not evaluated when building this README.
The calibration and quality examples below use the saved retrieval
snapshot.

### Specifying date ranges

The `time` argument accepts standard Google Trends relative date ranges
or explicit start and end dates. The requested date range influences the
temporal resolution of the returned observations.

| Time argument             | Date range        | Typical granularity |
|:--------------------------|:------------------|:--------------------|
| `"now 1-H"`               | Past hour         | Minute              |
| `"now 4-H"`               | Past four hours   | Minute              |
| `"now 1-d"`               | Past day          | Minute              |
| `"now 7-d"`               | Past seven days   | Hourly              |
| `"today 1-m"`             | Past 30 days      | Daily               |
| `"today 3-m"`             | Past 90 days      | Daily               |
| `"today 12-m"`            | Past 12 months    | Weekly              |
| `"today+5-y"`             | Past five years   | Weekly              |
| `"all"`                   | 2004 to present   | Monthly             |
| `"2022-01-01 2025-12-31"` | Custom date range | Range-dependent     |

The five-year date range is the default. For reproducible research,
explicit start and end dates are recommended because relative date
ranges shift with each retrieval.

Temporal resolution is determined by Google Trends and may vary. Use
`infer_frequency()` to inspect the frequency, regularity, and seasonal
characteristics of the returned observations.

``` r
infer_frequency(automotive_trends)
#> $frequency
#> [1] "weekly"
#> 
#> $interval_seconds
#> [1] 604800
#> 
#> $start
#> [1] "2021-12-19 UTC"
#> 
#> $end
#> [1] "2026-12-20 UTC"
#> 
#> $n_observations
#> [1] 262
#> 
#> $n_expected
#> [1] 262
#> 
#> $n_missing
#> [1] 0
#> 
#> $coverage
#> [1] 1
#> 
#> $regular
#> [1] TRUE
#> 
#> $aligned
#> [1] TRUE
#> 
#> $periods
#> hour  day week year 
#>   NA   NA    1   52 
#> 
#> $seasonal_period
#> [1] 52
#> 
#> $seasonal_cycles
#> [1] 5.038462
#> 
#> $stl_eligible
#> [1] TRUE
```

### Selecting search categories

By default, Google Trends retrieves search interest across all
categories (`category = 0`). Restricting a query to a specific category
can help disambiguate search terms that have multiple meanings and focus
the analysis on a relevant industry or subject area.

GSPtrends includes `trends_categories`, a hierarchical reference dataset
containing Google Trends category identifiers, names, parent
identifiers, hierarchical depth, and full category paths.

The top-level categories provide a useful starting point for exploring
the taxonomy.

``` r
trends_categories |>
  filter(depth == 1) |>
  select(category_id, category) |>
  arrange(category) |>
  knitr::kable(
    col.names = c("Category ID", "Category")
  )
```

| Category ID | Category                |
|------------:|:------------------------|
|           3 | Arts & Entertainment    |
|          47 | Autos & Vehicles        |
|          44 | Beauty & Fitness        |
|          22 | Books & Literature      |
|          12 | Business & Industrial   |
|           5 | Computers & Electronics |
|           7 | Finance                 |
|          71 | Food & Drink            |
|           8 | Games                   |
|          45 | Health                  |
|          65 | Hobbies & Leisure       |
|          11 | Home & Garden           |
|          13 | Internet & Telecom      |
|         958 | Jobs & Education        |
|          19 | Law & Government        |
|          16 | News                    |
|         299 | Online Communities      |
|          14 | People & Society        |
|          66 | Pets & Animals          |
|          29 | Real Estate             |
|         533 | Reference               |
|         174 | Science                 |
|          18 | Shopping                |
|          20 | Sports                  |
|          67 | Travel                  |

The full hierarchical paths allow users to explore more specific
categories within a broader subject area. For example, the following
identifies the immediate subcategories of Autos & Vehicles (category
47).

``` r
trends_categories |>
  filter(parent_id == 47) |>
  select(category_id, category) |>
  arrange(category) |>
  knitr::kable(
    col.names = c("Category ID", "Category")
  )
```

| Category ID | Category                         |
|------------:|:---------------------------------|
|        1190 | Automotive Industry              |
|        1191 | Bicycles & Accessories           |
|        1140 | Boats & Watercraft               |
|        1213 | Campers & RVs                    |
|        1013 | Classic Vehicles                 |
|        1214 | Commercial Vehicles              |
|         806 | Custom & Performance Vehicles    |
|         810 | Hybrid & Alternative Vehicles    |
|        1317 | Microcars & City Cars            |
|         273 | Motorcycles                      |
|         148 | Off-Road Vehicles                |
|        1147 | Personal Aircraft                |
|        1212 | Scooters & Mopeds                |
|         610 | Trucks & SUVs                    |
|         815 | Vehicle Brands                   |
|        1294 | Vehicle Codes & Driving Laws     |
|         170 | Vehicle Licensing & Registration |
|         138 | Vehicle Maintenance              |
|          89 | Vehicle Parts & Accessories      |
|         473 | Vehicle Shopping                 |
|         803 | Vehicle Shows                    |

To search across the entire taxonomy, filter by category name or
hierarchical path.

``` r
trends_categories |>
  filter(
    str_detect(category, regex("luxury", ignore_case = TRUE))
  ) |>
  select(category_id, category_path) |>
  knitr::kable(
    col.names = c("Category ID", "Category path")
  )
```

| Category ID | Category path                              |
|------------:|:-------------------------------------------|
|         696 | All categories \> Shopping \> Luxury Goods |

The selected category identifier can then be supplied to the `category`
argument of `get_trends()` or `fetch_trends()`.

Categories may appear under multiple hierarchical paths, so category
identifiers are not necessarily unique within the reference dataset.

Category filtering can improve the contextual relevance of search
interest data, but it does not guarantee that all unrelated search
activity is excluded.

*Source: Google Trends. The category taxonomy represents a static
snapshot and may change over time.*

### Cross-query calibration

Google Trends independently normalizes each comparison. A value of 50 in
one query does not necessarily represent the same relative search
interest as a value of 50 in another.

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

The reference query has a scale of one. Each other query is multiplied
by its estimated scale to obtain calibrated interest.

The lower and upper bounds represent feasible calibration factors under
the assumed rounding model. Relative width expresses the width of this
interval relative to the estimated factor. These are not statistical
confidence intervals and do not account for Google Trends sampling
error.

**In this example:** BMW is the highest-interest search term in each of
the three initial comparisons. The estimated scale factors are
approximately one, with feasible bounds of approximately 0.99 to 1.01
for the other two queries. This is consistent with little scaling
ambiguity in this particular competitive set. Comparisons between terms
of substantially different popularity can require much smaller factors
and additional refinement.

### Measurement quality

Low-interest terms can lose meaningful variation when compared with much
more popular terms because Google Trends reports interest on a
restricted, integer-valued scale.

GSPtrends assesses the quality of each available measurement and can
construct additional queries to improve the resolution of weaker series.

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

Relative quantization RMSE estimates rounding error relative to the mean
reported interest of a term under a uniform rounding-error model. Lower
values indicate better measurement resolution. The quality
classification also considers missing, censored, and reported-zero
observations.

**In this example:** Estimated relative quantization RMSE ranges from
0.34% for BMW to 2.09% for Lincoln. All ten brands satisfy the default
quality criteria, so additional refinement is unnecessary.

These diagnostics assess measurement resolution rather than the validity
of a search term as a measure of consumer demand.

## Example dataset

GSPtrends includes a frozen, calibrated dataset containing 2,620 weekly
observations across ten automotive brands, spanning December 2021
through December 2026. The remaining examples can be run without
retrieving any additional Google Trends data.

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

The original `hits` column contains the reported search interest, while
`hits_calibrated` expresses interest on the common reference scale.
Calibration makes terms comparable across queries; it does not convert
the series into absolute search volumes.

For the descriptive charts, we exclude observations marked as partial.
The analytical summaries below retain their own default handling of
potentially incomplete final observations.

``` r
plot_data <- automotive_trends |>
  filter(!is_partial)

# Reuse named colors so brands are recognizable across charts.
brand_colors <- c(
  Acura = "#E15759",
  Audi = "#F28E2B",
  BMW = "#4E79A7",
  Cadillac = "#59A14F",
  Genesis = "#B07AA1",
  Lexus = "#008C95",
  Lincoln = "#9C755F",
  Mercedes = "#7C6FBB",
  Porsche = "#374151",
  Volvo = "#E377C2"
)

selected_brands <- c("BMW", "Mercedes", "Audi", "Lexus")
```

## Search interest

Calibrated search interest allows direct relative comparisons across the
search terms, regardless of the query from which each series was
retrieved.

``` r
plot_interest(plot_data, colors = brand_colors) +
  ggplot2::labs(caption = "Source: Google Trends")
```

<img src="man/figures/README-search-interest-1.png" alt="" width="100%" />

**In this example:** BMW consistently generates the highest search
interest. Lexus grows over the five-year period and overtakes Mercedes,
while Audi and Mercedes exhibit comparatively limited sustained growth.

### Smoothed search interest

A moving average reduces short-term volatility and emphasizes broader
movements. A right-aligned average uses only the current and preceding
observations.

``` r
smoothed <- smooth_interest(
  plot_data,
  window = 13,
  align = "right"
)

plot_interest(
  smoothed,
  value = "hits_smoothed",
  colors = brand_colors
) +
  ggplot2::labs(caption = "Source: Google Trends")
```

<img src="man/figures/README-smoothed-interest-1.png" alt="" width="100%" />

**In this example:** The divergence between Lexus and Mercedes becomes
clearer, as do the recurring rises and falls shared across the
competitive set. Smoothing makes these patterns easier to see, but does
not remove seasonality.

### Indexed growth

Relative scale and relative growth answer different questions. Indexing
each brand to its own baseline makes it possible to compare changes in
interest independently of differences in starting size.

``` r
indexed <- transform_interest(
  plot_data,
  method = "index",
  baseline = c("2022-01-01", "2022-12-31")
)

indexed |>
  smooth_interest(
    value = "hits_transformed",
    window = 13,
    align = "right"
  ) |>
  plot_interest(
    value = "hits_smoothed",
    colors = brand_colors,
    title = "Relative Growth in Search Interest",
    subtitle = "2022 average = 100 | 13-week trailing moving average"
  ) +
  ggplot2::labs(caption = "Source: Google Trends")
```

<img src="man/figures/README-indexed-interest-1.png" alt="" width="100%" />

An index of 120 represents interest 20% above the brand’s baseline
average. A brand with a higher index has grown more relative to its own
baseline; it does not necessarily have greater absolute search interest.

The same transformation function also supports conventional and robust
z-scores, useful for comparing departures from each series’ typical
level.

## Share of search

Share of search expresses each term’s calibrated interest as a
proportion of total calibrated interest across the competitive set. A
brand can gain search interest but lose share if its competitors grow
faster.

### Competitive composition

A stacked area plot shows the distribution of search interest across the
entire competitive set.

``` r
shares <- calculate_share(plot_data)

plot_share(
  shares,
  type = "area",
  colors = brand_colors
) +
  ggplot2::labs(caption = "Source: Google Trends")
```

<img src="man/figures/README-share-of-search-1.png" alt="" width="100%" />

**In this example:** BMW accounts for roughly one-fifth of search
interest across the selected brands. The competitive structure appears
relatively stable in the area chart, although Lexus gradually expands
its position.

### Individual share trajectories

The area chart is useful for composition, but small changes in
individual share can be difficult to see. Faceted lines make those
movements much more visible.

``` r
smoothed_shares <- smooth_interest(
  shares,
  value = "share",
  window = 13,
  align = "right"
)

plot_share(
  smoothed_shares,
  value = "hits_smoothed",
  type = "line",
  facet = TRUE,
  free_y = TRUE,
  show_observed = TRUE,
  colors = brand_colors,
  title = "Individual Share of Search Trajectories"
) +
  ggplot2::labs(caption = "Source: Google Trends")
```

<img src="man/figures/README-share-facets-1.png" alt="" width="100%" />

The lighter lines show weekly observations, while the heavier lines show
13-week moving averages. Independent y-axis scales emphasize
within-brand changes; the panel heights should not be used to compare
the magnitude of different brands’ shares.

To compare selected competitors on a common axis instead, use an
unfaceted line plot:

``` r
plot_share(
  smoothed_shares,
  value = "hits_smoothed",
  keywords = selected_brands,
  type = "line",
  colors = brand_colors
) +
  ggplot2::labs(caption = "Source: Google Trends")
```

Share is calculated across all ten brands before selecting terms for
visualization. Subsetting this result does not change the denominator.
Share of search is conditional on the chosen terms and should not be
interpreted as sales market share or share of all automotive searches.

## Performance summaries

`query_summary()` summarizes search interest, share of search, and
recent performance over configurable observation windows. For weekly
observations, the default windows include 4, 13, 26, and 52 weeks.

| Metric | Interpretation |
|:---|:---|
| Mean interest | Average calibrated interest over the analysis period |
| Mean share | Average of the individual period shares across the analysis period |
| 13-period change | Change in average interest relative to the preceding 13 observations |
| 13-period YoY change | Change in average interest relative to the corresponding 13 observations one year earlier |

``` r
performance <- query_summary(automotive_trends)

performance |>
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

**In this example:** All ten brands experience declining interest
relative to the preceding 13 weeks. Lexus and BMW, however, record
positive year-over-year growth of 3.2% and 1.4%, respectively.

The contrast illustrates why a sequential decline should not
automatically be interpreted as deterioration in brand performance.

### Competitive performance visualization

Position brands on two complementary measures: competitive scale and
recent year-over-year growth.

``` r
plot_summary(
  performance,
  x = "mean_share",
  y = "yoy_change_13",
  size = NULL,
  colors = brand_colors
) +
  ggplot2::labs(caption = "Source: Google Trends")
```

<img src="man/figures/README-performance-plot-1.png" alt="" width="100%" />

**In this example:** BMW combines the highest mean share with modest
positive year-over-year growth. Lexus has the strongest recent
year-over-year growth, whereas Mercedes retains substantial scale but
shows the largest year-over-year decline.

A scatterplot is used here because average share already represents
scale. The optional `size` argument supports bubble charts when a third
metric adds useful information.

## Calendar period comparisons

`period_summary()` aggregates observations into calendar periods to
support business reporting cycles, including quarterly and annual
comparisons. The function assesses period coverage and supports
comparisons with the preceding period and the corresponding prior-year
period.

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

**In this example:** BMW’s mean search interest falls by 11.1% in Q4
2025, then increases by 8.1% and 7.1% in the first two quarters of 2026.
Its mean share remains between approximately 21% and 22% across the
displayed quarters. This suggests that much of the fluctuation in search
interest is shared with the competitive set.

## Time series decomposition

STL (seasonal and trend decomposition using LOESS) separates the
observed series into underlying trend, recurring seasonal patterns, and
irregular variation.

| Component | Interpretation |
|:---|:---|
| Observed | Calibrated search interest |
| Trend | Estimated underlying level of interest |
| Seasonal | Recurring variation associated with the seasonal cycle |
| Remainder | Variation not captured by the trend and seasonal components |
| Seasonally adjusted | Observed interest minus the seasonal component |

``` r
decomposed <- decompose_trends(automotive_trends)

plot_decomposition(
  decomposed,
  keywords = c("BMW", "Mercedes")
) +
  ggplot2::labs(caption = "Source: Google Trends")
```

<img src="man/figures/README-decomposition-1.png" alt="" width="100%" />

**In this example:** BMW and Mercedes both exhibit recurring seasonal
fluctuations, but their underlying trends differ. BMW shows gradual
growth across the period, whereas Mercedes shows a gradual decline.

The seasonal period is inferred from the sampling frequency unless
specified explicitly. For these weekly data, the default seasonal cycle
is approximately one year (52 observations). STL requires complete,
regular observations spanning more than two seasonal cycles.

### Underlying trends

``` r
plot_trend(
  decomposed,
  keywords = selected_brands
) +
  scale_color_manual(values = brand_colors) +
  ggplot2::labs(caption = "Source: Google Trends")
```

<img src="man/figures/README-underlying-trends-1.png" alt="" width="100%" />

**In this example:** Lexus overtakes Mercedes in underlying search
interest around the beginning of 2024 and continues to grow thereafter.
This more clearly distinguishes its sustained growth from seasonal
fluctuations that are common across brands.

### Trend and seasonal strength

``` r
decomposition_summary(decomposed) |>
  select(
    keyword,
    trend_strength,
    seasonal_strength,
    trend_change
  ) |>
  arrange(desc(trend_change))
#> # A tibble: 10 × 4
#>    keyword  trend_strength seasonal_strength trend_change
#>    <chr>             <dbl>             <dbl>        <dbl>
#>  1 Lexus             0.873             0.448      0.374  
#>  2 Porsche           0.722             0.455      0.150  
#>  3 Genesis           0.181             0.627      0.0857 
#>  4 BMW               0.492             0.718      0.0849 
#>  5 Cadillac          0.599             0.608      0.0492 
#>  6 Acura             0.370             0.679      0.0402 
#>  7 Audi              0.177             0.648      0.00481
#>  8 Volvo             0.154             0.618     -0.0223 
#>  9 Mercedes          0.180             0.613     -0.0700 
#> 10 Lincoln           0.359             0.642     -0.0890
```

Trend and seasonal strength are bounded descriptive measures comparing
the variance of the remainder with that of the respective component plus
the remainder. Values closer to one indicate a more prominent component
relative to irregular variation. The measures are not additive shares of
total explained variance.

Trend change compares the estimated final trend level with the initial
trend level.

**In this example:** Lexus exhibits the strongest underlying growth
(+37.4%) and particularly high trend strength (0.873). Porsche also
exhibits substantial underlying growth (+15.0%), while Mercedes (-7.0%)
and Lincoln (-8.9%) decline. BMW’s relatively strong seasonality (0.718)
indicates that recurring patterns are important when interpreting
changes in its observed search interest.

## Momentum analysis

The same recent-period comparison can be applied to observed interest,
seasonally adjusted interest, and the estimated trend.

| Measure | Question |
|:---|:---|
| Observed momentum | How has actual search interest changed? |
| Adjusted momentum | How has interest changed after removing estimated seasonality? |
| Trend momentum | How has the estimated underlying level changed? |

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

Each measure compares the mean of the most recent 13 observations with
the mean of the preceding 13 observations.

**In this example:** BMW’s observed momentum is -10.5%, but seasonally
adjusted momentum is only -0.8% and underlying trend momentum is -0.3%.
Lexus exhibits slightly positive trend momentum (+0.5%) despite an
observed decline of 11.7%.

The distinction is useful when communicating brand performance:
substantial declines in observed interest do not necessarily indicate
comparable declines in the underlying trend. Recent STL trend estimates,
particularly near the end of a series, may be revised as additional
observations become available.

## Seasonal profiling

Seasonal profiles identify recurring periods of higher and lower
interest. The default median method aggregates detrended observations
within seasonal positions, while the STL method summarizes the estimated
seasonal component.

Relative seasonal effects are expressed against each term’s average
underlying trend, making effects comparable across brands of different
sizes.

``` r
seasonality <- seasonal_profile(decomposed)

plot_seasonal_profile(
  seasonality,
  type = "heatmap"
) +
  ggplot2::labs(caption = "Source: Google Trends")
```

<img src="man/figures/README-seasonal-profile-1.png" alt="" width="100%" />

**In this example:** Most brands exhibit elevated search interest during
the summer and weaker interest toward the end of the year. BMW, Audi,
Mercedes, and Lexus exhibit broadly similar seasonal timing. Genesis has
a distinctive February peak, which is likely tied to its hosting the PGA
Genesis Invitational, typically played in mid-to-late February.

### Seasonal strength and timing

``` r
seasonal_summary(seasonality) |>
  select(
    keyword,
    peak_label,
    peak_effect,
    peak_index,
    trough_label,
    trough_effect,
    amplitude,
    min_n
  ) |>
  print(width = Inf)
#> # A tibble: 10 × 8
#>    keyword  peak_label peak_effect peak_index trough_label trough_effect
#>    <chr>    <chr>            <dbl>      <dbl> <chr>                <dbl>
#>  1 Genesis  W06             0.534        153. W43                -0.131 
#>  2 Cadillac W29             0.133        113. W48                -0.124 
#>  3 Acura    W29             0.113        111. W47                -0.132 
#>  4 Volvo    W30             0.113        111. W47                -0.121 
#>  5 Mercedes W32             0.111        111. W44                -0.107 
#>  6 Lincoln  W33             0.0973       110. W49                -0.105 
#>  7 BMW      W32             0.0891       109. W44                -0.104 
#>  8 Audi     W31             0.0851       109. W44                -0.104 
#>  9 Porsche  W21             0.0931       109. W44                -0.0892
#> 10 Lexus    W33             0.0701       107. W48                -0.0802
#>    amplitude min_n
#>        <dbl> <dbl>
#>  1     0.665     5
#>  2     0.257     5
#>  3     0.245     5
#>  4     0.235     5
#>  5     0.218     5
#>  6     0.202     5
#>  7     0.193     5
#>  8     0.189     5
#>  9     0.182     5
#> 10     0.150     5
```

The seasonal index expresses estimated seasonal interest around a
reference level of 100. Peak and trough effects describe the largest
positive and negative relative seasonal deviations, respectively.
Amplitude is the difference between these effects, and `min_n` describes
the minimum number of contributing observations across the reported
seasonal positions.

**In this example:** BMW’s peak seasonal index is approximately 109,
indicating that interest in its strongest seasonal week is typically
around 9% above its mean underlying trend level. Genesis has a peak
index of approximately 153 in week six. With only about five years of
history, individual seasonal positions should not be treated as precise
forecasts of future behavior.

## Anomaly detection

Anomaly detection identifies unusually large deviations from the
estimated trend and recurring seasonal pattern. The anomaly score
standardizes decomposition residuals using their median and median
absolute deviation. By default, absolute scores of at least 3.5 are
flagged.

``` r
anomalies <- detect_anomalies(decomposed)

plot_anomalies(
  anomalies,
  keywords = c("BMW", "Mercedes", "Lexus")
) +
  ggplot2::labs(caption = "Source: Google Trends")
```

<img src="man/figures/README-anomalies-1.png" alt="" width="100%" />

The blue line represents expected interest (trend plus seasonality), and
the grey line represents observed interest. Positive and negative
anomalies are marked separately. A high observed value is not
necessarily an anomaly if elevated interest is typical for that time of
year.

Consecutive anomalies of the same direction can be grouped into
episodes, allowing isolated spikes to be distinguished from sustained
deviations.

``` r
summarise_anomalies(anomalies) |>
  arrange(desc(abs(cumulative_excess))) |>
  select(
    keyword,
    anomaly_direction,
    start_date,
    duration,
    peak_score,
    cumulative_excess,
    relative_excess
  ) |>
  head(10) |>
  print(width = Inf)
#> # A tibble: 10 × 7
#>    keyword  anomaly_direction start_date          duration peak_score
#>    <chr>    <chr>             <dttm>                 <int>      <dbl>
#>  1 Genesis  positive          2023-02-12 00:00:00        2      30.6 
#>  2 Cadillac positive          2026-04-26 00:00:00        2       8.74
#>  3 Lexus    positive          2023-06-04 00:00:00        2       4.42
#>  4 Lexus    positive          2026-07-12 00:00:00        1       4.52
#>  5 BMW      positive          2024-06-09 00:00:00        1       3.87
#>  6 BMW      positive          2026-07-26 00:00:00        1       3.78
#>  7 Genesis  positive          2026-02-15 00:00:00        2      14.6 
#>  8 Mercedes positive          2026-04-12 00:00:00        1       5.34
#>  9 BMW      positive          2022-02-13 00:00:00        1       3.58
#> 10 Mercedes positive          2026-03-29 00:00:00        1       5.10
#>    cumulative_excess relative_excess
#>                <dbl>           <dbl>
#>  1             20.4            0.458
#>  2             19.3            0.277
#>  3             19.3            0.183
#>  4             10.0            0.150
#>  5              9.96           0.117
#>  6              9.74           0.108
#>  7              9.67           0.246
#>  8              9.63           0.180
#>  9              9.21           0.123
#> 10              9.21           0.174
```

Duration is measured in observations (weeks in this example). Peak score
describes the greatest absolute standardized deviation within an
episode. Cumulative excess is the sum of deviations from expected
interest, in index-period units; relative excess expresses that
deviation as a proportion of cumulative expected interest. Ranking by
cumulative excess emphasizes the absolute size of departures on the
common calibrated scale, whereas relative excess describes their
magnitude relative to the brand’s expected interest.

**In this example:** Genesis exhibits one of the largest positive
episodes in February 2023. Cadillac and Lexus also exhibit notable
multi-week departures, while BMW has several isolated positive
anomalies. These periods identify opportunities for further
investigation, not formal hypothesis tests or evidence of any specific
cause.

## Event analysis

Event analysis compares interest during and following a specified event
with the average interest during a preceding baseline period.

The following example examines search interest around Super Bowl LVIII,
using an eight-week pre-event baseline and eight-week post-event window.

``` r
event <- event_analysis(
  automotive_trends,
  event_start = "2024-02-11",
  event_name = "Super Bowl LVIII",
  pre_periods = 8,
  post_periods = 8
)

plot_event(
  event,
  keywords = c("Genesis", "BMW", "Lexus", "Cadillac"),
  metric = "lift",
  colors = brand_colors
) +
  ggplot2::labs(caption = "Source: Google Trends")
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
#>  1 Genesis     0.846     0.846     0.0342         0.0404
#>  2 Audi        0.00524   0.00524   0.0366         7.00  
#>  3 BMW         0.00471   0.00471   0.0785        16.7   
#>  4 Lexus      -0.00219  -0.00219   0             NA     
#>  5 Cadillac   -0.0123   -0.0123    0.00823       NA     
#>  6 Lincoln    -0.0189   -0.0189    0.00943       NA     
#>  7 Volvo      -0.0213   -0.0213    0.0160        NA     
#>  8 Acura      -0.0226   -0.0226    0.0543        NA     
#>  9 Porsche    -0.0538   -0.0538   -0.0358        NA     
#> 10 Mercedes   -0.0706   -0.0706    0             NA
```

| Metric | Interpretation |
|:---|:---|
| Event lift | Change in mean event-window interest relative to the pre-event mean |
| Peak lift | Relative deviation of the highest event-window observation from the baseline |
| Post lift | Change in mean post-event interest relative to the pre-event mean |
| Retained lift | Post lift divided by positive event lift; undefined when event lift is non-positive |

**In this example:** Two distinct patterns of search behavior emerge
around Super Bowl LVIII. Genesis exhibits an 84.6% increase in search
interest during the event week, followed by a rapid return toward
baseline. However, the Genesis Invitational took place February 15–18,
overlapping with the Super Bowl observation week. This increase is
consistent with the recurring February peak identified in the seasonal
analysis.

BMW, which advertised during the Super Bowl, exhibits a markedly
different pattern. Despite negligible event-week lift (+0.5%), search
interest averages 7.9% above its pre-event baseline over the subsequent
eight weeks — the strongest post-event performance among the ten
automotive brands. The visualization reveals a sustained elevation in
search interest rather than an isolated spike.

The contrast illustrates the importance of examining both the magnitude
and persistence of changes in search interest. An immediate spike does
not necessarily translate into sustained interest, and a limited
immediate response does not preclude stronger subsequent performance.

These patterns provide useful diagnostic evidence for evaluating
marketing activity, although the historical baseline is a descriptive
reference rather than a causal counterfactual.

Note the retained lift for BMW and Audi - roughly 1,670% and 700% lift -
retained lift is most informative when the event produces a meaningful
positive initial response. Ratios can become disproportionately large
when event-week lift is close to zero.

## Competitive dynamics

Competitive benchmarking helps distinguish movements shared across a
competitive set from movements that are unusual relative to that set.

GSPtrends standardizes each series, constructs an equally weighted
leave-one-out benchmark from the other standardized series, and
estimates the focal term’s relationship to its benchmark.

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

| Metric | Interpretation |
|:---|:---|
| Competitive beta | Fitted change in focal standardized interest for a one-unit increase in the benchmark |
| Competitive correlation | Historical co-movement between the focal series and its benchmark |
| R-squared | Proportion of focal variation accounted for by the fitted benchmark |
| Residual SD | Typical dispersion of unexplained variation, in standardized interest units |

**In this example:** Acura, BMW, and Audi exhibit strong competitive
co-movement, with the fitted benchmark accounting for approximately 77%,
73%, and 70% of their historical variation, respectively. Lexus exhibits
weaker co-movement (R-squared of 0.306), and Genesis exhibits very
little (0.047).

These differences indicate that some series move much more closely with
the selected competitive set than others. The models describe historical
relationships and do not isolate the effects of competitive activity.

### Brand-specific movements

The model residual is the difference between observed standardized
interest and the value fitted from the competitive benchmark.

``` r
competitive$data |>
  filter(keyword %in% c("BMW", "Mercedes", "Lexus")) |>
  ggplot(aes(date, residual, color = keyword)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(linewidth = 0.7) +
  facet_wrap(~keyword, ncol = 1) +
  scale_color_manual(values = brand_colors) +
  labs(
    title = "Brand-specific Search Interest Movements",
    subtitle = "Residual deviations from competitive benchmarks",
    caption = "Source: Google Trends",
    x = NULL,
    y = "Standardized residual",
    color = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "none")
```

<img src="man/figures/README-competitive-residuals-1.png" alt="" width="100%" />

**In this example:** Lexus exhibits increasingly positive deviations
from its competitive benchmark, while Mercedes exhibits increasingly
negative deviations. BMW generally fluctuates around its fitted
benchmark, with occasional larger deviations.

This complements the underlying trend analysis by highlighting sustained
differences relative to competitive movement. Residuals can reflect
brand-specific developments, differences in seasonality, search-term
ambiguity, or other omitted influences; they are not causal estimates of
marketing effectiveness.

## What the example demonstrates

Taken together, these methods provide several complementary perspectives
on search behavior:

- **Scale and share:** BMW leads the selected competitive set, while
  Lexus gains competitive ground.
- **Underlying growth:** Lexus shows the strongest sustained growth;
  Mercedes and Lincoln exhibit declining underlying interest.
- **Recent performance:** Much of the late-period decline in observed
  interest becomes smaller following seasonal adjustment.
- **Diagnostic insights:** Seasonal patterns, unusual episodes, and
  competitive benchmark residuals identify periods and brands worthy of
  further investigation.

The objective is not simply to retrieve search interest, but to
distinguish between different types of movement before drawing strategic
conclusions.

## Data source and responsible use

Data source: [Google Trends](https://trends.google.com/).

GSPtrends retrieves publicly available search interest data from Google
Trends. All underlying search interest data are sourced from Google
Trends.

The package is an independent, unofficial implementation and is not
affiliated with or endorsed by Google. It relies on undocumented
endpoints that may change or become unavailable without notice.

Users are responsible for complying with Google’s Terms of Service,
respecting rate limits, and appropriately attributing Google Trends when
publishing results.

The package’s MIT license applies to its original software code and does
not grant additional rights to underlying Google Trends data.
