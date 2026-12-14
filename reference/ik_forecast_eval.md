# Evaluate inflation forecasts

Runs standard forecast evaluation tests. The bias test
(Mincer-Zarnowitz) checks whether forecasts are unbiased. The efficiency
test (Nordhaus) checks whether forecast errors can be predicted from
errors already known when the forecast was made. The Diebold-Mariano
test compares predictive accuracy of two competing forecasts.

## Usage

``` r
ik_forecast_eval(
  actual,
  forecast,
  test = c("bias", "efficiency", "dm"),
  forecast2 = NULL,
  horizon = 1L,
  alternative = c("two.sided", "less", "greater"),
  vcov = NULL
)
```

## Arguments

- actual:

  Numeric vector. Realised inflation values.

- forecast:

  Numeric vector. Forecast values, same length as `actual`.

- test:

  Character. One of `"bias"`, `"efficiency"`, or `"dm"`.

- forecast2:

  Numeric vector or `NULL`. Second forecast series (required for `"dm"`
  test), same length as `actual`.

- horizon:

  Integer. Forecast horizon `h`. Sets the HAC truncation lag (`h - 1`)
  for all three tests, the lag in the efficiency regression, and the
  Harvey-Leybourne-Newbold correction in the DM test. Default `1`.

- alternative:

  Character. Alternative hypothesis for the DM test: `"two.sided"`,
  `"less"`, or `"greater"`.

- vcov:

  Optional function taking the fitted `lm` object and returning a
  coefficient covariance matrix, used by the bias and efficiency tests
  in place of the default (for example `sandwich::NeweyWest`). Ignored
  by the DM test.

## Value

An S3 object of class `"ik_forecast_eval"` with elements:

- test:

  Character. The test performed.

- statistic:

  Numeric. The test statistic.

- p_value:

  Numeric. The p-value.

- coefficients:

  Named numeric vector (for bias and efficiency tests).

- vcov_type:

  Character. The covariance (or, for the DM test, long-run variance)
  estimator used.

- horizon:

  Integer. The forecast horizon.

- conclusion:

  Character. A plain-language summary of the result.

## Details

Errors from optimal `horizon`-step forecasts follow an MA(`horizon` - 1)
process, so with `horizon > 1` the bias and efficiency regressions have
autocorrelated scores and OLS standard errors over-reject. For
`horizon > 1` both tests therefore use the equal-weight (Hansen-Hodrick)
HAC covariance truncated at lag `horizon - 1`, falling back to Bartlett
weights with a warning if it is not positive definite. The efficiency
test regresses \\e_t\\ on \\e\_{t-h}\\ rather than \\e\_{t-1}\\. The
Hansen-Hodrick estimator is consistent but over-rejects in samples of
around 100; pass `vcov = sandwich::NeweyWest` (automatic bandwidth with
prewhitening) for better small-sample size.

The Diebold-Mariano test uses the same equal-weight long-run variance
with the Harvey, Leybourne and Newbold (1997) correction and *t*(n - 1)
p-values, and matches
[`forecast::dm.test()`](https://pkg.robjhyndman.com/forecast/reference/dm.test.html).
It assumes non-nested models; for nested models see Clark and West
(2007).

## References

Diebold, F. X. and Mariano, R. S. (1995). "Comparing Predictive
Accuracy." Journal of Business and Economic Statistics, 13(3), 253-263.
[doi:10.1080/07350015.1995.10524599](https://doi.org/10.1080/07350015.1995.10524599)

Hansen, L. P. and Hodrick, R. J. (1980). "Forward Exchange Rates as
Optimal Predictors of Future Spot Rates: An Econometric Analysis."
Journal of Political Economy, 88(5), 829-853.
[doi:10.1086/260910](https://doi.org/10.1086/260910)

Harvey, D., Leybourne, S. and Newbold, P. (1997). "Testing the Equality
of Prediction Mean Squared Errors." International Journal of
Forecasting, 13(2), 281-291.
[doi:10.1016/S0169-2070(96)00719-4](https://doi.org/10.1016/S0169-2070%2896%2900719-4)

Clark, T. E. and West, K. D. (2007). "Approximately Normal Tests for
Equal Predictive Accuracy in Nested Models." Journal of Econometrics,
138(1), 291-311.
[doi:10.1016/j.jeconom.2006.05.023](https://doi.org/10.1016/j.jeconom.2006.05.023)

## Examples

``` r
set.seed(42)
data <- ik_sample_data("headline")
actual <- data$inflation[5:80]
forecast1 <- data$inflation[4:79] + rnorm(76, 0, 0.2)
forecast2 <- data$inflation[4:79] + rnorm(76, 0, 0.4)

# Mincer-Zarnowitz bias test
bias <- ik_forecast_eval(actual, forecast1, test = "bias")
print(bias)
#> 
#> ── Forecast Evaluation ─────────────────────────────────────────────────────────
#> • Test: Mincer-Zarnowitz Bias Test
#> • Test statistic: 20.0156
#> • p-value: 0
#> • Reject H0: forecasts appear biased (alpha != 0 or beta != 1).
#> • Coefficients: alpha = 0.8062, beta = 0.4524

# Diebold-Mariano test
dm <- ik_forecast_eval(actual, forecast1, test = "dm", forecast2 = forecast2)
print(dm)
#> 
#> ── Forecast Evaluation ─────────────────────────────────────────────────────────
#> • Test: Diebold-Mariano Test
#> • Test statistic: -1.3613
#> • p-value: 0.1775
#> • No significant difference in predictive accuracy between the two forecasts.
#> • Coefficients: mean_loss_diff = -0.0547
```
