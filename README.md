# jaspDescriptivesNg

Prototype port of Classic `jaspDescriptives` (main `Descriptives` analysis) to the NEO JASP R Next-Generation SDK ([`RensDofferhoff/jaspNg`](https://github.com/RensDofferhoff/jaspNg) + [`RensDofferhoff/jaspGraphsNg`](https://github.com/RensDofferhoff/jaspGraphsNg)).

## Features Included
- **Descriptive Statistics (`R/stats.R`, `R/descriptives.R`):**
  - Central tendency (Mean, Median, Mode, Sum), dispersion (SD, Variance, Range, IQR, MAD, MAD robust, SE of mean, Coefficient of variation, Min/Max), skewness & kurtosis (+ SE), quantiles / equal-group cutpoints / custom percentiles, Shapiro-Wilk normality, bootstrapped & normal-theory CIs for mean/median/SD/variance, trimmed & Winsorized means, frequency tables (optional split-by grouping), and transposed table layout.
  - Per-variable content-addressed step caching (`jaspNg::jasp_step(cache = "auto")`) + automatic data-output columns (standardized / centered scores).
- **Interactive Vega-Lite v6 Plots (`R/plots.R` via `jaspGraphsNg`):**
  - Distribution plots (histogram with Sturges / Scott / Doane / Freedman-Diaconis / manual bins + optional density overlay, categorical bar charts), Boxplots (box / violin / jitter / outlier labels / colorblind & ColorBrewer palettes), Scatter plots (marginal density or histogram above/right, linear or LOESS smooth regression + CI ribbon, shared legend), Frequency plots (density / stacked / dodged / identity / proportions), Correlation matrix, Q-Q plots, Interval plots, Dot plots, Pie charts, Pareto charts, Likert plots, and Heatmaps.
- **Verification:**
  - Wired 1:1 to upstream `Descriptives.qml` (`inst/qml/`, verified with 0 warnings via `jaspNg::jasp_check()`).
  - Verified against Classic JASP MCP oracle fixtures (`tests/testthat/fixtures/classic_descriptives_oracle.json`, **388/388** `testthat` assertions passing).

## Installation & Testing

```r
remotes::install_github("RensDofferhoff/jaspNg")
remotes::install_github("RensDofferhoff/jaspGraphsNg")
remotes::install_github("RensDofferhoff/jaspDescriptivesNg")

# Run full test suite (includes strict QML check + Classic parity oracle)
testthat::test_local(".")
```
