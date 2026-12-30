# Measure inflation persistence

Estimates the degree of persistence in an inflation series using one of
three methods: sum of AR coefficients, half-life, or largest
autoregressive root.

## Usage

``` r
ik_persistence(
  x,
  method = c("sum_ar", "half_life", "largest_root"),
  ar_order = NULL,
  max_order = 12L,
  ic = c("bic", "aic")
)
```

## Arguments

- x:

  Numeric vector. An inflation time series.

- method:

  Character. One of `"sum_ar"`, `"half_life"`, or `"largest_root"`.

- ar_order:

  Integer or `NULL`. The AR order to fit. If `NULL`, order is selected
  automatically using the information criterion specified by `ic`. The
  fit must leave residual degrees of freedom, so `ar_order` can be at
  most `(length(x) - 2) / 2`.

- max_order:

  Integer. Maximum AR order to consider when selecting automatically.
  Default `12`, and never more than a fifth of the series length: longer
  searches on short series pick orders that fit noise. Every order is
  compared on the same observations (those left after the first
  `max_order`), and the chosen order is then refitted on all it can use.

- ic:

  Character. Information criterion for order selection: `"bic"` or
  `"aic"`. Default `"bic"`.

## Value

An S3 object of class `"ik_persistence"` with elements:

- value:

  Numeric. The persistence measure.

- method:

  Character. The method used.

- ar_order:

  Integer. The AR order fitted.

- ar_coefficients:

  Numeric vector. The estimated AR coefficients.

- interpretation:

  Character. A plain-language interpretation ("High persistence",
  "Moderate persistence", or "Low persistence"). The cut-offs, given in
  the text, are rules of thumb without a source. They take no account of
  whether the data are monthly, quarterly or annual, and they differ
  between the methods: an AR(1) with a coefficient of 0.82 is "high" by
  the sum, "moderate" by the root and "low" by the half-life. Report
  `value`.

## Details

The half-life is the time after which the effect of a unit shock stays
below one half (Marques, 2004). It is read from the impulse response of
the fitted autoregression, with the crossing placed between two periods
by assuming geometric decay. For an AR(1) that is
`-log(2) / log(abs(rho))`. For higher orders it can be far from the
figure the largest root alone would give. It is `Inf` if the largest
root is 1 or more.

The coefficients are ordinary least squares, which is biased downwards
in short samples: with 80 observations and a true AR(1) coefficient of
0.90 the average estimate is about 0.85. Andrews and Chen (1994) give an
approximately median-unbiased estimator, which this function does not
use.

## References

Andrews, D. W. K. and Chen, H.-Y. (1994). "Approximately Median-Unbiased
Estimation of Autoregressive Models." Journal of Business and Economic
Statistics, 12(2), 187-204.
[doi:10.1080/07350015.1994.10510007](https://doi.org/10.1080/07350015.1994.10510007)

Marques, C. R. (2004). "Inflation Persistence: Facts or Artefacts?" ECB
Working Paper No. 371.
<https://www.ecb.europa.eu/pub/pdf/scpwps/ecbwp371.pdf>

## Examples

``` r
data <- ik_sample_data("headline")
p <- ik_persistence(data$inflation, method = "sum_ar")
print(p)
#> 
#> ── Inflation Persistence ───────────────────────────────────────────────────────
#> • Method: Sum of AR Coefficients
#> • AR order: 1
#> • Persistence value: 0.647
#> • Moderate persistence (sum of AR coefficients 0.5 to 0.8), by a rule of thumb

p_hl <- ik_persistence(data$inflation, method = "half_life")
print(p_hl)
#> 
#> ── Inflation Persistence ───────────────────────────────────────────────────────
#> • Method: Half-Life
#> • AR order: 1
#> • Persistence value: 1.592
#> • Low persistence (half-life < 4 periods), by a rule of thumb
```
