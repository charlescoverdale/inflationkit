# inflationkit

**This package is experimental.** The methods are published ones, but
some details are the package’s own, such as where high persistence
starts.

Analyse inflation in R: what is driving it, core inflation, how
persistent it is, its underlying trend, and how good forecasts of it
were.

## What the package does

Inflation figures move a lot from month to month, because the prices of
food and energy do. Economists use a few standard methods to look past
that. `inflationkit` has functions for these:

- Contributions: how much each group of goods and services added to the
  total
- Core inflation: the trimmed mean, the weighted median, and measures
  that leave out chosen items
- Persistence: how long a change in inflation takes to fade
- Trend: the underlying rate, estimated from the noisy one
- Phillips curve: the relationship between inflation and unemployment
- Forecast tests: which of two forecasts was more accurate

You supply the price data, which can be from any country. The package
doesn’t download anything.

## How is this different from what already exists?

``` r

# Without inflationkit: a trimmed mean, leaving out 8% of the basket at each end
sapply(split(uk, uk$date), function(month) {
  month <- month[order(month$price_change), ]
  upper <- cumsum(month$weight)
  lower <- upper - month$weight
  kept <- pmax(0, pmin(upper, 0.92) - pmax(lower, 0.08))
  sum(kept * month$price_change) / sum(kept)
})

# With inflationkit
ik_core(uk, method = "trimmed_mean", trim = 0.08)
```

Several R packages cover part of this:

- [Inflation](https://CRAN.R-project.org/package=Inflation) (last
  updated in 2017) computes four core measures, two of which, double
  weighting and the triple filter, are not here
- [hicp](https://CRAN.R-project.org/package=hicp) downloads and combines
  Eurostat’s price indices, and
  [piar](https://CRAN.R-project.org/package=piar) builds a price index
  from individual prices. Both compute contributions. Use them if you
  are making an index, and `inflationkit` once you have one
- [mFilter](https://CRAN.R-project.org/package=mFilter) has more filters
  for trends, and
  [forecast](https://CRAN.R-project.org/package=forecast) makes
  forecasts as well as comparing them

We built `inflationkit` to bring the steps together. You start with one
table of prices and weights, for any country, and can go from there to
contributions, core inflation, persistence and the trend.

## Installation

``` r

install.packages("inflationkit")

# Or install the development version from GitHub
# install.packages("devtools")
devtools::install_github("charlescoverdale/inflationkit")
```

This page describes the development version, and some results differ
from the version on CRAN: see the [change
log](https://charlescoverdale.github.io/inflationkit/news/).

## Examples

### 1. What is driving inflation?

The Office for National Statistics splits UK consumer prices into 12
divisions. This builds the table that most functions need, one row per
item and month, with the [ons](https://CRAN.R-project.org/package=ons)
package:

``` r

library(inflationkit)
library(ons)

divisions <- data.frame(
  item   = c("Food", "Alcohol and tobacco", "Clothing", "Housing and fuels",
             "Household goods", "Health", "Transport", "Communication",
             "Recreation", "Education", "Restaurants and hotels", "Other"),
  index  = c("D7BU", "D7BV", "D7BW", "D7BX", "D7BY", "D7BZ",
             "D7C2", "D7C3", "D7C4", "D7C5", "D7C6", "D7C7"),
  weight = c("CHZR", "CHZS", "CHZT", "CHZU", "CHZV", "CHZW",
             "CHZX", "CHZY", "CHZZ", "CJUU", "CJUV", "CJUW")
)

uk <- do.call(rbind, lapply(1:12, function(i) {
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
tail(uk, 3)
#>            date  item    weight price_change
#> 5590 2026-09-01 Other 0.0948886  0.001571092
#> 5591 2026-10-01 Other 0.0948886  0.003137255
#> 5592 2026-11-01 Other 0.0948886  0.001563722
```

[`ik_decompose()`](https://charlescoverdale.github.io/inflationkit/reference/ik_decompose.md)
multiplies each price change by its weight, which gives the points it
adds to the headline. Adding up the last 12 months:

``` r

drivers <- ik_decompose(uk)

year <- subset(drivers$contributions, date > as.Date("2025-11-01"))
sort(round(100 * tapply(year$contribution, year$item, sum), 2), decreasing = TRUE)
#>              Transport      Housing and fuels Restaurants and hotels 
#>                   0.89                   0.68                   0.50 
#>                  Other             Recreation    Alcohol and tobacco 
#>                   0.32                   0.32                   0.20 
#>                   Food              Education          Communication 
#>                   0.17                   0.13                   0.12 
#>                 Health        Household goods               Clothing 
#>                   0.10                   0.07                   0.05

# plot(drivers) shows the contributions month by month
```

![Bar chart of how much each of the 12 divisions added to UK consumer
price inflation over the year to November 2026. Transport added the
most, then housing and fuels. Clothing added the
least.](reference/figures/README-uk-decompose-1.png)

_(The code for the charts on this page is in [README.Rmd](https://github.com/charlescoverdale/inflationkit/blob/main/README.Rmd).)

Transport and housing did the most, with 0.9 and 0.7 points, but prices
rose in all 12 divisions.

Adding up is a shortcut. It leaves out compounding, which matters when
inflation is high: for October 2022 it gives 10.5 per cent, and the
published rate was 11.1. That is the largest difference in these data,
0.60 points. If the monthly totals are compounded instead, the largest
is 0.14. The help page
[`?ik_decompose`](https://charlescoverdale.github.io/inflationkit/reference/ik_decompose.md)
shows how to compound the contribution of each division.

### 2. How noisy is headline inflation?

Compare three core measures side by side. The trimmed mean and the
weighted median let each month’s prices decide what to leave out. The
exclusion method drops the same items every month.

``` r

# Cleveland Fed style: 8% off each end
trimmed <- ik_core(uk, method = "trimmed_mean", trim = 0.08)

# The middle of the basket, by weight
median <- ik_core(uk, method = "weighted_median")

# Leave out food, and housing with its gas and electricity bills
excluded <- ik_core(uk, method = "exclusion", exclude = c("Food", "Housing and fuels"))

compared <- ik_compare(trimmed, median, excluded,
                       labels = c("Trimmed mean", "Weighted median", "Without food and housing"))
compared
#> 
#> -- Core Inflation Comparison ---------------------------------------------------
#> 
#> -- Summary Statistics --
#> 
#> * Trimmed mean: mean = 0.29%, SD = 0.38 pp
#> * Weighted median: mean = 0.26%, SD = 0.3 pp
#> * Without food and housing: mean = 0.27%, SD = 0.44 pp
#> * Headline: mean = 0.3%

# plot(compared) draws a quick version of this chart
```

![Line chart of the monthly change in UK consumer prices from 2021 to
2026, for all items and for the weighted median. All items jump in April
and October 2022, when the weighted median rises much
less.](reference/figures/README-core-1.png)

Over the last 12 months the trimmed mean rose by 3.1 per cent and the
weighted median by 3.0. So a few large increases explain part of the 3.6
per cent, but not most of the gap to the target. The third measure is no
lower than the headline: which items you leave out matters.

### 3. How persistent is inflation?

Measure how long a shock lasts. The half-life is the number of periods
until half of it has gone for good.

``` r

cpi <- ons_get("D7G7")   # official rate over 12 months
cpi <- cpi[cpi$date >= as.Date("1997-01-01") & cpi$date <= as.Date("2026-11-01"), ]
```

``` r

half_life <- ik_persistence(cpi$value, method = "half_life")
half_life
#> 
#> -- Inflation Persistence -------------------------------------------------------
#> * Method: Half-Life
#> * AR order: 4
#> * Persistence value: 25.7094
#> * High persistence (half-life > 12 periods), by a rule of thumb
```

About two years. Some of that is built in, because each 12-month rate
shares 11 months with the one before. Even so, history says that
inflation this far from target does not usually fix itself in a few
months.

### 4. Is there a Phillips curve?

Estimate the relationship between inflation and unemployment. A negative
slope means that higher unemployment goes with lower inflation.

``` r

jobs <- ons_get("MGSX", frequency = "quarterly")

quarter <- as.Date(cut(cpi$date, "quarter"))
prices <- data.frame(date = unique(quarter), inflation = tapply(cpi$value, quarter, mean))
both <- merge(prices, jobs, by = "date")   # keeps the quarters that both have
```

``` r

curve <- ik_phillips(both$inflation, both$value, lags = 4, robust_se = "HAC")
curve
#> 
#> -- Phillips Curve Estimation ---------------------------------------------------
#> * Type: Traditional
#> * Slope estimate: -0.0232 (p = 0.58)
#> * R-squared: 0.9278
#> * Observations: 115

# plot(curve) draws a quick version of this chart
```

![Scatter chart of UK inflation against unemployment for each quarter
since 1997. The highest inflation, in 2022 and 2023, came with low
unemployment. The other quarters show no clear
pattern.](reference/figures/README-phillips-1.png)

Not one you could use. Once past inflation is allowed for, the slope for
the UK since 1997 is close to zero and could be chance (p = 0.58). The
high R-squared comes from past inflation, not from unemployment.

### 5. Are inflation forecasts any good?

Here are two simple ways to forecast inflation a year ahead: assume it
stays where it is, or assume it will be 2 per cent, the target. The
Diebold-Mariano test asks whether one has been better than the other.

``` r

outcome <- cpi$value[cpi$date >= as.Date("2005-01-01")]
no_change <- cpi$value[cpi$date >= as.Date("2004-01-01")][seq_along(outcome)]
target <- rep(2, length(outcome))

sqrt(mean((outcome - no_change)^2))   # typical miss, in points
#> [1] 2.372434
sqrt(mean((outcome - target)^2))
#> [1] 2.303395

ik_forecast_eval(outcome, no_change, test = "dm", forecast2 = target, horizon = 12)
#> 
#> -- Forecast Evaluation ---------------------------------------------------------
#> * Test: Diebold-Mariano Test
#> * Test statistic: t(262) = 0.1619
#> * p-value: 0.8715
#> * No significant difference in predictive accuracy between the two forecasts.
#> * Horizon 12; variance: equal-weight long-run variance (lag 11)
#> * Coefficients: mean_loss_diff = 0.3228
```

Neither: both have missed by more than two points on this measure, and
the difference could be chance. `horizon = 12` matters. Forecasts for
the year ahead overlap from one month to the next, and ordinary standard
errors would be too small.

## Functions

### Take inflation apart

| Function | What it does |
|----|----|
| [`ik_decompose()`](https://charlescoverdale.github.io/inflationkit/reference/ik_decompose.md) | The points that each item adds to headline inflation |
| [`ik_diffusion()`](https://charlescoverdale.github.io/inflationkit/reference/ik_diffusion.md) | The share of the basket, or of the items, with rising prices |
| [`ik_sticky_flexible()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sticky_flexible.md) | Inflation for prices that change rarely and prices that change often, on a split you supply |

### Find the underlying rate

| Function | What it does |
|----|----|
| [`ik_core()`](https://charlescoverdale.github.io/inflationkit/reference/ik_core.md) | Core inflation: trimmed mean, weighted median, exclusion or asymmetric trim |
| [`ik_compare()`](https://charlescoverdale.github.io/inflationkit/reference/ik_compare.md) | Core measures side by side |
| [`ik_trend()`](https://charlescoverdale.github.io/inflationkit/reference/ik_trend.md) | The trend in any series: Hodrick-Prescott, Beveridge-Nelson, exponential smoothing or moving average |

### Explain and predict

| Function | What it does |
|----|----|
| [`ik_persistence()`](https://charlescoverdale.github.io/inflationkit/reference/ik_persistence.md) | How long shocks last: sum of autoregressive coefficients, half-life or largest root |
| [`ik_phillips()`](https://charlescoverdale.github.io/inflationkit/reference/ik_phillips.md) | Phillips curves: traditional, expectations-augmented or hybrid |
| [`ik_breakeven()`](https://charlescoverdale.github.io/inflationkit/reference/ik_breakeven.md) | The inflation rate that bond yields imply |
| [`ik_forecast_eval()`](https://charlescoverdale.github.io/inflationkit/reference/ik_forecast_eval.md) | Tests of forecasts: right on average, or better than a rival |

### Data to practise on

| Function | What it does |
|----|----|
| [`ik_sample_data()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sample_data.md) | Made-up data: 10 items over 120 months, or inflation, unemployment and the output gap over 80 quarters |

### Good to know

- [`ik_decompose()`](https://charlescoverdale.github.io/inflationkit/reference/ik_decompose.md),
  [`ik_core()`](https://charlescoverdale.github.io/inflationkit/reference/ik_core.md),
  [`ik_diffusion()`](https://charlescoverdale.github.io/inflationkit/reference/ik_diffusion.md)
  and
  [`ik_sticky_flexible()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sticky_flexible.md)
  take a table with the columns `date`, `item`, `weight` and
  `price_change`. If yours have other names, say so:
  `ik_core(mine, item_col = "category")`
- Price changes and weights are proportions: 0.003 is 0.3 per cent.
  Weights should sum to 1 in each period; if not, they are rescaled with
  a warning
- The other functions take plain series, in per cent or proportions as
  you like
- Use the most detailed items you can get. With 12 large groups, a
  weighted median often rests on a single one
- The ONS series used here are not seasonally adjusted, so some of the
  movement from month to month comes back every year. Compare 12-month
  rates, or the same month in different years
- Most results can be drawn with
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html), which takes
  your own titles, labels and limits. Persistence and forecast tests are
  only printed

## Academic references

- Bryan, M.F. and Cecchetti, S.G. (1994). “Measuring Core Inflation.” In
  N.G. Mankiw (ed.), *Monetary Policy*, University of Chicago Press,
  195-219. [NBER
  chapter](https://www.nber.org/books-and-chapters/monetary-policy/measuring-core-inflation).
  The case for the trimmed mean and the weighted median
- Marques, C.R. (2004). “Inflation Persistence: Facts or Artefacts?”
  *ECB Working Paper*, No. 371.
  [PDF](https://www.ecb.europa.eu/pub/pdf/scpwps/ecbwp371.pdf). How to
  measure persistence, and why the assumed mean matters
- Diebold, F.X. and Mariano, R.S. (1995). “Comparing Predictive
  Accuracy.” *Journal of Business & Economic Statistics*, 13(3),
  253-263.
  [doi:10.1080/07350015.1995.10524599](https://doi.org/10.1080/07350015.1995.10524599).
  The test of one forecast against another

The help page of each function lists the sources for its own method.

## Related packages

| Package | What it adds |
|----|----|
| [ons](https://github.com/charlescoverdale/ons) | UK official statistics, used above |
| [inflateR](https://github.com/charlescoverdale/inflateR) | Turns past amounts of money into today’s prices |
| [fred](https://github.com/charlescoverdale/fred) | US consumer prices, such as `CPIUFDSL` (food), `CPIHOSSL` (housing) and `CPITRNSL` (transport) |
| [readecb](https://github.com/charlescoverdale/readecb) | Euro area consumer prices |
| [readoecd](https://github.com/charlescoverdale/readoecd) | Inflation in the 38 OECD members |
| [nowcast](https://github.com/charlescoverdale/nowcast) | Estimates of the current quarter before the official figures |
| [mpshock](https://github.com/charlescoverdale/mpshock) | Monetary policy surprises for the US, UK and Australia |
| [WDI](https://CRAN.R-project.org/package=WDI) | World Bank data, including consumer prices for most countries |

## Licence

MIT. The examples contain public sector information from the Office for
National Statistics, licensed under the [Open Government Licence
v3.0](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/).

Please report problems at [GitHub
Issues](https://github.com/charlescoverdale/inflationkit/issues).

## Keywords

inflation, consumer prices, CPI, core inflation, trimmed mean, weighted
median, inflation decomposition, diffusion index, inflation persistence,
Phillips curve, breakeven inflation, trend inflation, forecast
evaluation, monetary policy
