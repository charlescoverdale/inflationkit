# inflationkit

An R package for inflation analysis. Decompose headline inflation into
component contributions, compute core measures (trimmed mean, weighted
median, exclusion-based), estimate how persistent inflation is, fit
Phillips curves, and extract the underlying trend from noisy price data.

## Installation

``` r

install.packages("inflationkit")

# Or install the development version from GitHub
# install.packages("devtools")
devtools::install_github("charlescoverdale/inflationkit")
```

## Why inflationkit?

Headline inflation is noisy. Food and energy prices swing from month to
month, which makes it hard to tell whether inflation is rising or
reacting to a temporary shock. “Core” measures (trimmed means, weighted
medians, indices that leave items out), persistence, diffusion and trend
estimates are the usual ways to look through that noise.

In R these tools are scattered. The CRAN package
[Inflation](https://CRAN.R-project.org/package=Inflation) (last updated
in 2017) computes core measures. Filters and forecast tests sit in
general time-series packages such as
[mFilter](https://CRAN.R-project.org/package=mFilter) and
[forecast](https://CRAN.R-project.org/package=forecast). `inflationkit`
puts them in one place, for price data from any country.

## A worked example: UK inflation

This builds UK consumer price inflation from its 12 divisions, with
prices and basket weights from the Office for National Statistics
through the [ons](https://CRAN.R-project.org/package=ons) package.

``` r

library(ons)
library(inflationkit)

divisions <- data.frame(
  item   = c("Food", "Alcohol and tobacco", "Clothing", "Housing and fuels",
             "Household goods", "Health", "Transport", "Communication",
             "Recreation", "Education", "Restaurants and hotels", "Other"),
  index  = c("D7BU", "D7BV", "D7BW", "D7BX", "D7BY", "D7BZ",
             "D7C2", "D7C3", "D7C4", "D7C5", "D7C6", "D7C7"),
  weight = c("CHZR", "CHZS", "CHZT", "CHZU", "CHZV", "CHZW",
             "CHZX", "CHZY", "CHZZ", "CJUU", "CJUV", "CJUW")
)

uk <- do.call(rbind, lapply(seq_len(12), function(i) {
  price <- ons_get(divisions$index[i])
  basket <- ons_get(divisions$weight[i])   # one per year, in parts per 1,000
  year <- match(format(price$date, "%Y"), format(basket$date, "%Y"))
  data.frame(
    date = price$date[-1],
    item = divisions$item[i],
    weight = basket$value[year][-1] / 1000,
    price_change = price$value[-1] / head(price$value, -1) - 1
  )
}))
uk <- uk[uk$date >= as.Date("2017-01-01") & uk$date <= as.Date("2026-11-01"), ]
```

``` r

drivers <- ik_decompose(uk)
drivers
#> 
#> -- Inflation Decomposition -----------------------------------------------------
#> * Period: 2017-01-01 to 2026-11-01
#> * Number of items: 12
#> * Mean headline inflation: 0.3%

plot(drivers, main = "What moved UK consumer prices each month",
     ylab = "Contribution (1 = 100%)")
```

![Stacked bars of the contribution of each of the 12 divisions to
monthly UK inflation, December 2024 to November
2026](reference/figures/README-uk-decompose-1.png)

The headline built this way is within 0.11 percentage points of the
published monthly figure in every month from January 2017 to November
2026, and within 0.14 points over any 12 months. It cannot match
exactly, if only because the indices are published to one decimal place.

## Examples

The rest of this page uses made-up data that comes with the package: 10
CPI components over 120 months, and quarterly inflation, unemployment
and output gap over 20 years.

``` r

d <- ik_sample_data("components")
head(d)
#>         date item weight price_change
#> 1 2015-01-01 Food   0.15     0.008484
#> 2 2015-02-01 Food   0.15     0.000741
#> 3 2015-03-01 Food   0.15     0.004453
#> 4 2015-04-01 Food   0.15     0.005531
#> 5 2015-05-01 Food   0.15     0.004617
#> 6 2015-06-01 Food   0.15     0.002576
h <- ik_sample_data("headline")
head(h)
#>         date inflation output_gap unemployment
#> 1 2005-01-01     2.500      0.000        5.500
#> 2 2005-04-01     2.275      0.685        5.056
#> 3 2005-07-01     1.963      0.796        5.303
#> 4 2005-10-01     2.466      1.313        4.946
#> 5 2006-01-01     2.760      0.888        5.536
#> 6 2006-04-01     2.224     -0.073        5.446
```

### How noisy is headline inflation?

Compare four core measures side by side. The trimmed mean, weighted
median and asymmetric trim let each month’s distribution decide what to
leave out. The exclusion method drops the same items every month.

``` r

# Cleveland Fed style: 8% off each tail
tm <- ik_core(d, method = "trimmed_mean", trim = 0.08)

# Weighted median: the middle of the basket, by weight
wm <- ik_core(d, method = "weighted_median")

# Exclusion: drop food and transport
ex <- ik_core(d, method = "exclusion", exclude = c("Food", "Transport"))

# Dallas Fed style: 24% off the bottom, 31% off the top
at <- ik_core(d, method = "asymmetric_trim")

comp <- ik_compare(tm, wm, ex, at,
                   labels = c("Trimmed mean", "Weighted median",
                              "Ex food & transport", "Asymmetric trim"))
comp
#> 
#> -- Core Inflation Comparison ---------------------------------------------------
#> 
#> -- Summary Statistics --
#> 
#> * Trimmed mean: mean = 0.27%, SD = 0.00127
#> * Weighted median: mean = 0.27%, SD = 0.00158
#> * Ex food & transport: mean = 0.26%, SD = 0.0014
#> * Asymmetric trim: mean = 0.25%, SD = 0.00138
#> * Headline: mean = 0.26%
plot(comp)
```

![Four core inflation measures and the headline rate, sample
data](reference/figures/README-core-1.png)

A core measure is not always calmer than the headline: with only 10
items the weighted median often rests on a single one.

### How persistent is inflation?

Measure how quickly inflation returns to its mean after a shock. The
more persistent it is, the longer a shock lasts.

``` r

ik_persistence(h$inflation, method = "sum_ar")
#> 
#> -- Inflation Persistence -------------------------------------------------------
#> * Method: Sum of AR Coefficients
#> * AR order: 1
#> * Persistence value: 0.647
#> * Moderate persistence (sum of AR coefficients 0.5 to 0.8)

# Half-life: how many quarters until a shock has halved for good?
ik_persistence(h$inflation, method = "half_life")
#> 
#> -- Inflation Persistence -------------------------------------------------------
#> * Method: Half-Life
#> * AR order: 1
#> * Persistence value: 1.592
#> * Low persistence (half-life < 4 periods)
```

### Is there a Phillips curve?

Estimate the relationship between inflation and unemployment. A negative
slope means higher unemployment goes with lower inflation.

``` r

pc <- ik_phillips(h$inflation, h$unemployment, type = "traditional", lags = 4)
pc
#> 
#> -- Phillips Curve Estimation ---------------------------------------------------
#> * Type: Traditional
#> * Slope estimate: -0.1475 (p = 0.0801) *
#> * R-squared: 0.4342
#> * Observations: 76

# Newey-West standard errors
ik_phillips(h$inflation, h$unemployment, lags = 4, robust_se = "HAC")
#> 
#> -- Phillips Curve Estimation ---------------------------------------------------
#> * Type: Traditional
#> * Slope estimate: -0.1475 (p = 0.0293) **
#> * R-squared: 0.4342
#> * Observations: 76

plot(pc, xlab = "Unemployment (%)", ylab = "Inflation (%)")
```

![Scatter of inflation against unemployment with the estimated slope,
sample data](reference/figures/README-phillips-1.png)

### What is the inflation trend?

Separate a smooth trend from short-run movements with the
Hodrick-Prescott filter, or split permanent from transitory changes with
the Beveridge-Nelson decomposition.

``` r

hp <- ik_trend(h$inflation, method = "hp")
hp
#> 
#> -- Trend Inflation -------------------------------------------------------------
#> * Method: Hodrick-Prescott (lambda = 1600)
#> * Mean trend: 1.526
#> * Cycle volatility (SD): 0.3405
#> * Observations: 80
plot(hp)
```

![Inflation and its Hodrick-Prescott trend, sample
data](reference/figures/README-trend-1.png)

``` r


bn <- ik_trend(h$inflation, method = "beveridge_nelson")
bn
#> 
#> -- Trend Inflation -------------------------------------------------------------
#> * Method: Beveridge-Nelson Decomposition
#> * Mean trend: 1.5139
#> * Cycle volatility (SD): 0.0444
#> * Observations: 80
```

### Are these inflation forecasts any good?

Test whether forecasts are right on average and move one for one with
the outcome (Mincer-Zarnowitz), or compare two competing forecasts
(Diebold-Mariano).

``` r

actual <- c(2.1, 2.3, 2.5, 2.2, 2.8, 3.0, 2.7, 2.4)
forecast1 <- c(2.0, 2.2, 2.3, 2.1, 2.5, 2.8, 2.6, 2.3)
forecast2 <- c(1.8, 2.0, 2.6, 2.3, 2.4, 3.2, 2.5, 2.1)

ik_forecast_eval(actual, forecast1, test = "bias")
#> 
#> -- Forecast Evaluation ---------------------------------------------------------
#> * Test: Mincer-Zarnowitz Bias Test
#> * Test statistic: F(2, 6) = 18.8543
#> * p-value: 0.0026
#> * Reject H0 (alpha = 0 and beta = 1): the forecasts are off on average, or move
#>   too much or too little.
#> * Coefficients: alpha = -0.179, beta = 1.14

# Is forecast1 better than forecast2?
ik_forecast_eval(actual, forecast1, test = "dm", forecast2 = forecast2)
#> 
#> -- Forecast Evaluation ---------------------------------------------------------
#> * Test: Diebold-Mariano Test
#> * Test statistic: t(7) = -2.4607
#> * p-value: 0.0434
#> * Forecast 1 is significantly more accurate than Forecast 2.
#> * Coefficients: mean_loss_diff = -0.0387
```

For forecasts made more than one period ahead, set `horizon`: errors
then overlap, and ordinary standard errors are too small.

## What data do I need?

Four functions
([`ik_decompose()`](https://charlescoverdale.github.io/inflationkit/reference/ik_decompose.md),
[`ik_core()`](https://charlescoverdale.github.io/inflationkit/reference/ik_core.md),
[`ik_diffusion()`](https://charlescoverdale.github.io/inflationkit/reference/ik_diffusion.md)
and
[`ik_sticky_flexible()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sticky_flexible.md))
take a data frame with one row per item and period:

| Column | What it is |
|----|----|
| `date` | Date of the observation, as a `Date`, or text or a number that sorts in time order (`"2024-01"`, `2024`) |
| `item` | Component name (e.g. `"Food"`, `"Housing"`, `"Transport"`) |
| `weight` | Basket weight as a proportion (0.15 = 15%). Should sum to 1 within each period; if not, the functions rescale with a warning. |
| `price_change` | Price change over the period as a proportion (0.003 = 0.3%). |

If your columns have other names, say which is which:

``` r

mine <- setNames(d, c("month", "category", "share", "pct_change"))
ik_decompose(mine, date_col = "month", item_col = "category",
             weight_col = "share", change_col = "pct_change")
#> 
#> -- Inflation Decomposition -----------------------------------------------------
#> * Period: 2015-01-01 to 2024-12-01
#> * Number of items: 10
#> * Mean headline inflation: 0.26%
```

[`ik_compare()`](https://charlescoverdale.github.io/inflationkit/reference/ik_compare.md)
takes results from
[`ik_core()`](https://charlescoverdale.github.io/inflationkit/reference/ik_core.md).
The others
([`ik_persistence()`](https://charlescoverdale.github.io/inflationkit/reference/ik_persistence.md),
[`ik_phillips()`](https://charlescoverdale.github.io/inflationkit/reference/ik_phillips.md),
[`ik_trend()`](https://charlescoverdale.github.io/inflationkit/reference/ik_trend.md),
[`ik_forecast_eval()`](https://charlescoverdale.github.io/inflationkit/reference/ik_forecast_eval.md),
[`ik_breakeven()`](https://charlescoverdale.github.io/inflationkit/reference/ik_breakeven.md))
take plain numeric vectors.

### Where to find CPI data

| Source | Coverage | How to get into R |
|----|----|----|
| ONS (UK CPI) | United Kingdom | [ons](https://CRAN.R-project.org/package=ons) |
| BLS (US CPI) | United States | [fred](https://CRAN.R-project.org/package=fred): for example `CPIUFDSL` (food), `CPIHOSSL` (housing), `CPITRNSL` (transportation) |
| ECB (HICP) | Euro area | [readecb](https://CRAN.R-project.org/package=readecb) |
| OECD | OECD members and others | [readoecd](https://CRAN.R-project.org/package=readoecd) |
| World Bank | Most countries | [WDI](https://CRAN.R-project.org/package=WDI) |
| Statistics offices | Any country | Download from the national statistics website |

## Functions

| Function | Description |
|----|----|
| [`ik_decompose()`](https://charlescoverdale.github.io/inflationkit/reference/ik_decompose.md) | Weighted contributions of CPI components to headline inflation |
| [`ik_core()`](https://charlescoverdale.github.io/inflationkit/reference/ik_core.md) | Core inflation (trimmed mean, weighted median, exclusion, asymmetric trim) |
| [`ik_sticky_flexible()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sticky_flexible.md) | Sticky and flexible price inflation, on a split you supply |
| [`ik_persistence()`](https://charlescoverdale.github.io/inflationkit/reference/ik_persistence.md) | Inflation persistence (sum of AR coefficients, half-life, largest root) |
| [`ik_diffusion()`](https://charlescoverdale.github.io/inflationkit/reference/ik_diffusion.md) | Diffusion index (share of the basket, or of the items, with rising prices) |
| [`ik_phillips()`](https://charlescoverdale.github.io/inflationkit/reference/ik_phillips.md) | Phillips curve estimation (traditional, expectations-augmented, hybrid) |
| [`ik_breakeven()`](https://charlescoverdale.github.io/inflationkit/reference/ik_breakeven.md) | Breakeven inflation from nominal and real bond yields |
| [`ik_trend()`](https://charlescoverdale.github.io/inflationkit/reference/ik_trend.md) | Trend extraction (HP filter, Beveridge-Nelson, exponential smoothing, moving average) |
| [`ik_forecast_eval()`](https://charlescoverdale.github.io/inflationkit/reference/ik_forecast_eval.md) | Forecast evaluation (Mincer-Zarnowitz, predictability of errors, Diebold-Mariano) |
| [`ik_compare()`](https://charlescoverdale.github.io/inflationkit/reference/ik_compare.md) | Compare core inflation measures side by side |
| [`ik_sample_data()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sample_data.md) | Made-up CPI and macro data for examples |

Every function except
[`ik_sample_data()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sample_data.md)
returns an object with a [`print()`](https://rdrr.io/r/base/print.html)
method. All but
[`ik_persistence()`](https://charlescoverdale.github.io/inflationkit/reference/ik_persistence.md)
and
[`ik_forecast_eval()`](https://charlescoverdale.github.io/inflationkit/reference/ik_forecast_eval.md)
also have a [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
method, which takes your own titles, axis labels and limits.

## Academic references

- Bryan, M.F. & Cecchetti, S.G. (1994). “Measuring Core Inflation.” In
  *Monetary Policy*, ed. N.G. Mankiw, University of Chicago Press,
  195-219. (NBER Working Paper
  [w4303](https://www.nber.org/papers/w4303))
- Bryan, M.F. & Meyer, B. (2010). “Are Some Prices in the CPI More
  Forward Looking Than Others? We Think So.” Federal Reserve Bank of
  Cleveland, *Economic Commentary* 2010-02.
  [doi:10.26509/frbc-ec-201002](https://doi.org/10.26509/frbc-ec-201002)
- Marques, C.R. (2004). “Inflation Persistence: Facts or Artefacts?” ECB
  Working Paper No. 371.
- Beveridge, S. & Nelson, C.R. (1981). “A New Approach to Decomposition
  of Economic Time Series into Permanent and Transitory Components with
  Particular Attention to Measurement of the ‘Business Cycle’.” *Journal
  of Monetary Economics*, 7(2), 151-174.
  [doi:10.1016/0304-3932(81)90040-4](https://doi.org/10.1016/0304-3932(81)90040-4)
- Diebold, F.X. & Mariano, R.S. (1995). “Comparing Predictive Accuracy.”
  *Journal of Business & Economic Statistics*, 13(3), 253-263.
  [doi:10.1080/07350015.1995.10524599](https://doi.org/10.1080/07350015.1995.10524599)
- Lazarus, E., Lewis, D.J., Stock, J.H. & Watson, M.W. (2018). “HAR
  Inference: Recommendations for Practice.” *Journal of Business &
  Economic Statistics*, 36(4), 541-559.
  [doi:10.1080/07350015.2018.1506926](https://doi.org/10.1080/07350015.2018.1506926)

Each help page lists the sources for its own method.

## Related packages

| Package | Description |
|----|----|
| [inflateR](https://github.com/charlescoverdale/inflateR) | Adjust monetary values for inflation (simpler companion) |
| [ons](https://github.com/charlescoverdale/ons) | UK Office for National Statistics data (CPI, CPIH, RPI, GDP and more) |
| [fred](https://github.com/charlescoverdale/fred) | Federal Reserve Economic Data (includes US CPI) |
| [readecb](https://github.com/charlescoverdale/readecb) | European Central Bank data (includes HICP) |
| [readoecd](https://github.com/charlescoverdale/readoecd) | OECD data (includes consumer prices) |
| [nowcast](https://github.com/charlescoverdale/nowcast) | Economic nowcasting |
| [mpshock](https://github.com/charlescoverdale/mpshock) | Monetary policy shock series |

## Issues

Found a bug or have a feature request? Open an issue at
<https://github.com/charlescoverdale/inflationkit/issues>.
