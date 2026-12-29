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
  (MacKinnon and White, 1985). If `"HAC"`, compute standard errors that
  also allow for correlation over time, with the equal-weighted cosine
  estimator of Lazarus, Lewis, Stock and Watson (2018):
  `floor(0.4 * n^(2/3))` cosine terms (at least 2), and p-values from
  the *t* distribution with that many degrees of freedom. They are
  multiplied by `sqrt(n / (n - k))`, as in HC1, for the `k`
  coefficients. Upper or lower case; any other value is an error.
  Default `FALSE`.

## Value

An S3 object of class `"ik_phillips"` with elements:

- coefficients:

  Named numeric vector of estimated coefficients.

- std_errors:

  Named numeric vector of standard errors.

- p_values:

  Named numeric vector of p-values.

- df:

  Numeric. Degrees of freedom of the *t* distribution behind the
  p-values. A 95% interval is the estimate plus or minus `qt(0.975, df)`
  standard errors.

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
has no lagged inflation, set `lags = 0`. A hybrid curve needs at least
one lag.

## Which standard errors

With lags of inflation in the equation, little correlation is left in
the residuals and ordinary standard errors usually do well. With
`lags = 0` the residuals are usually correlated, ordinary standard
errors are far too small, and `"HAC"` is the better choice. None is
exact in a short sample. In simulations where slack has no effect and
both series are persistent (autoregressive coefficients of 0.7 for
inflation and 0.9 for slack), a test at a nominal 5% found an effect
this often:

|          |      |          |         |         |
|----------|------|----------|---------|---------|
| Quarters | Lags | Ordinary | `"HC1"` | `"HAC"` |
| 40       | 4    | 9%       | 11%     | 10%     |
| 80       | 4    | 7%       | 9%      | 8%      |
| 240      | 4    | 5%       | 6%      | 6%      |
| 40       | 0    | 30%      | 34%     | 13%     |
| 80       | 0    | 33%      | 35%     | 11%     |
| 240      | 0    | 35%      | 36%     | 9%      |

The more persistent the two series, the higher the rates. With
coefficients of 0.95 and 0.97, and 80 quarters, they were about 13% with
four lags. With `lags = 0` they were 24% for `"HAC"` and over 60% for
the other two. If the errors are larger when slack is far from normal,
ordinary standard errors go wrong with lags too (over 20% in the same
simulations), and `"HC1"` or `"HAC"` is better. Treat a p-value just
below 0.05 as weak evidence.

The line drawn by
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) has the
reported slope, with the other terms held at their means.

The first `lags` observations only supply lags, so the sample must have
at least `2 * lags + 3` observations, or `2 * lags + 4` with
expectations. Estimates near that limit mean very little.

## References

Friedman, M. (1968). "The Role of Monetary Policy." American Economic
Review, 58(1), 1-17.

Lazarus, E., Lewis, D. J., Stock, J. H. and Watson, M. W. (2018). "HAR
Inference: Recommendations for Practice." Journal of Business and
Economic Statistics, 36(4), 541-559.
[doi:10.1080/07350015.2018.1506926](https://doi.org/10.1080/07350015.2018.1506926)

MacKinnon, J. G. and White, H. (1985). "Some
Heteroskedasticity-Consistent Covariance Matrix Estimators with Improved
Finite Sample Properties." Journal of Econometrics, 29(3), 305-325.
[doi:10.1016/0304-4076(85)90158-7](https://doi.org/10.1016/0304-4076%2885%2990158-7)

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
