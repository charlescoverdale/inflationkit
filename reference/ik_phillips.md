# Estimate a Phillips curve

Fits a Phillips curve relating inflation to an economic slack measure
(output gap or unemployment rate). Supports traditional, expectations-
augmented, and hybrid specifications.

## Usage

``` r
ik_phillips(
  inflation,
  slack,
  expectations = NULL,
  type = c("traditional", "expectations_augmented", "hybrid"),
  lags = 4L,
  robust_se = FALSE
)
```

## Arguments

- inflation:

  Numeric vector. Inflation rate series.

- slack:

  Numeric vector. Slack measure (output gap or unemployment rate), same
  length as `inflation`.

- expectations:

  Numeric vector or `NULL`. Inflation expectations series, required for
  `"expectations_augmented"` and `"hybrid"` types. Must be the same
  length as `inflation`.

- type:

  Character. Phillips curve specification: `"traditional"`,
  `"expectations_augmented"`, or `"hybrid"`.

- lags:

  Integer. Number of lagged inflation terms to include. Default `4`. `0`
  leaves them out, and is not allowed for `"hybrid"`.

- robust_se:

  Logical or character. If `FALSE`, use OLS standard errors. If `TRUE`
  or `"HC1"`, compute HC1 heteroskedasticity-robust standard errors
  (MacKinnon and White, 1985). If `"HAC"`, compute heteroskedasticity
  and autocorrelation consistent standard errors with Bartlett weights
  (Newey and West, 1987) and the fixed lag
  `floor(4 * (n / 100)^(2 / 9))`. The lag depends on the sample size
  only: use `sandwich::NeweyWest()` for one chosen from the data. Upper
  or lower case; any other value is an error. Default `FALSE`.

## Value

An S3 object of class `"ik_phillips"` with elements:

- coefficients:

  Named numeric vector of estimated coefficients.

- std_errors:

  Named numeric vector of standard errors.

- p_values:

  Named numeric vector of p-values.

- r_squared:

  Numeric. R-squared of the regression.

- type:

  Character. The Phillips curve type.

- slope_estimate:

  Numeric. The estimated slope on the slack variable.

- n_obs:

  Integer. Number of observations used.

- residuals:

  Numeric vector. Regression residuals.

## Details

Every type regresses inflation on slack and `lags` lags of inflation;
`"expectations_augmented"` and `"hybrid"` add expectations. With the
same number of lags those two are therefore the same regression. For the
expectations-augmented curve of Friedman (1968) and Phelps (1967), which
has no lagged inflation, set `lags = 0`. Its residuals are usually
autocorrelated, which makes ordinary standard errors too small:
`robust_se = "HAC"` reduces that but does not remove it. A hybrid curve
needs at least one lag.

The line drawn by
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) has the
reported slope, with the other terms held at their means.

The first `lags` observations only supply lags, so the sample must have
at least `2 * lags + 3` observations, or `2 * lags + 4` with
expectations. Estimates near that limit mean very little.

## References

Friedman, M. (1968). "The Role of Monetary Policy." American Economic
Review, 58(1), 1-17.

MacKinnon, J. G. and White, H. (1985). "Some
Heteroskedasticity-Consistent Covariance Matrix Estimators with Improved
Finite Sample Properties." Journal of Econometrics, 29(3), 305-325.
[doi:10.1016/0304-4076(85)90158-7](https://doi.org/10.1016/0304-4076%2885%2990158-7)

Newey, W. K. and West, K. D. (1987). "A Simple, Positive Semi-Definite,
Heteroskedasticity and Autocorrelation Consistent Covariance Matrix."
Econometrica, 55(3), 703-708.
[doi:10.2307/1913610](https://doi.org/10.2307/1913610)

Phelps, E. S. (1967). "Phillips Curves, Expectations of Inflation and
Optimal Unemployment over Time." Economica, 34(135), 254-281.
[doi:10.2307/2552025](https://doi.org/10.2307/2552025)

## Examples

``` r
data <- ik_sample_data("headline")
pc <- ik_phillips(data$inflation, data$unemployment, type = "traditional")
print(pc)
#> 
#> ── Phillips Curve Estimation ───────────────────────────────────────────────────
#> • Type: Traditional
#> • Slope estimate: -0.1475 (p = 0.0801) *
#> • R-squared: 0.4342
#> • Observations: 76
plot(pc)
```
