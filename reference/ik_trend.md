# Estimate trend inflation

Extracts the trend component from an inflation series using one of four
methods: Hodrick-Prescott filter, Beveridge-Nelson decomposition,
exponential smoothing, or centred moving average.

## Usage

``` r
ik_trend(
  x,
  method = c("hp", "beveridge_nelson", "exponential_smooth", "moving_average"),
  frequency = c("quarterly", "monthly", "annual"),
  lambda = NULL,
  window = NULL
)
```

## Arguments

- x:

  Numeric vector. An inflation time series.

- method:

  Character. One of `"hp"`, `"beveridge_nelson"`,
  `"exponential_smooth"`, or `"moving_average"`.

- frequency:

  Character. Data frequency: `"quarterly"` (default), `"monthly"`, or
  `"annual"`. Used to set the HP filter lambda (when `lambda = NULL`)
  and moving average window (when `window = NULL`), and to tell a
  seasonal swing from a longer one in the Beveridge-Nelson trend.

- lambda:

  Numeric or `NULL`. Smoothing parameter for the HP filter. If `NULL`,
  defaults based on `frequency`: 6.25 for annual, 1600 for quarterly
  (Hodrick and Prescott, 1997), or 14400 for monthly, a common
  convention (1600 times the square of 3). The annual value follows Ravn
  and Uhlig (2002), whose rule gives 129600 for monthly data: set
  `lambda = 129600` for a monthly trend as smooth as the quarterly and
  annual defaults.

- window:

  Integer or `NULL`. Window size for the moving average method. Defaults
  to 4 for quarterly, 12 for monthly, or 3 for annual. An even window
  covers `window + 1` periods, with half weight on the first and last,
  so that it is centred (a 2 x 4 average for quarterly data).

## Value

An S3 object of class `"ik_trend"` with elements:

- trend:

  Numeric vector. The estimated trend component. `NA` at the start for
  `"beveridge_nelson"`, and at both ends for `"moving_average"`, where
  the window does not fit.

- cycle:

  Numeric vector. The cyclical component (original minus trend).

- method:

  Character. The method used.

- lambda:

  Numeric. HP filter lambda (if applicable).

- window:

  Integer. Moving average window (if applicable).

- alpha:

  Numeric. Exponential smoothing parameter (if applicable).

- original:

  Numeric vector. The original series.

## Details

The Beveridge-Nelson trend is where the series is heading: its value now
plus all the changes still to come, as an autoregression of the changes
predicts them. If the predicted changes do not die out there is no such
place, and the function stops with an error. That can happen when a
short series ends in a surge, as UK inflation from 2017 to July 2022
does. If they only swing back and forth within the year, which is common
in data with a seasonal pattern, there is a trend and a warning. When
they die out very slowly the trend exists but can be absurd. There is a
warning if it goes further beyond the data than the data's own range.

The parameter of the exponential smoothing is searched for between 0.01
and 0.99, so a value of 0.99 is the limit and not an estimate.

## References

Beveridge, S. and Nelson, C. R. (1981). "A New Approach to Decomposition
of Economic Time Series into Permanent and Transitory Components with
Particular Attention to Measurement of the 'Business Cycle'." Journal of
Monetary Economics, 7(2), 151-174.
[doi:10.1016/0304-3932(81)90040-4](https://doi.org/10.1016/0304-3932%2881%2990040-4)

Hodrick, R. J. and Prescott, E. C. (1997). "Postwar U.S. Business
Cycles: An Empirical Investigation." Journal of Money, Credit and
Banking, 29(1), 1-16.
[doi:10.2307/2953682](https://doi.org/10.2307/2953682)

Ravn, M. O. and Uhlig, H. (2002). "On Adjusting the Hodrick-Prescott
Filter for the Frequency of Observations." Review of Economics and
Statistics, 84(2), 371-376.
[doi:10.1162/003465302317411604](https://doi.org/10.1162/003465302317411604)

## Examples

``` r
data <- ik_sample_data("headline")
tr <- ik_trend(data$inflation, method = "hp")
print(tr)
#> 
#> ── Trend Inflation ─────────────────────────────────────────────────────────────
#> • Method: Hodrick-Prescott (lambda = 1600)
#> • Mean trend: 1.526
#> • Cycle volatility (SD): 0.3405
#> • Observations: 80
plot(tr)


tr_ma <- ik_trend(data$inflation, method = "moving_average", window = 4)
print(tr_ma)
#> 
#> ── Trend Inflation ─────────────────────────────────────────────────────────────
#> • Method: Moving Average (window = 4)
#> • Mean trend: 1.5069
#> • Cycle volatility (SD): 0.2027
#> • Observations: 80
```
