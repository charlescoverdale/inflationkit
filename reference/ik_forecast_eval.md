# Evaluate inflation forecasts

Runs one of three forecast evaluation tests. The bias test (Mincer and
Zarnowitz, 1969) regresses the outcome on the forecast and checks
whether the intercept is 0 and the slope is 1. The efficiency test
checks whether forecast errors can be predicted from errors already
known when the forecast was made. The Diebold-Mariano test compares the
accuracy of two forecasts.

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

  Integer. Forecast horizon `h`, in periods of the data: 12 for
  year-ahead forecasts made every month. Default `1`.

- alternative:

  Character. Alternative hypothesis for the DM test: `"two.sided"`,
  `"less"` (the first forecast is more accurate) or `"greater"` (the
  second is).

- vcov:

  Optional function taking the fitted `lm` object and returning a
  coefficient covariance matrix, used by the bias and efficiency tests
  in place of the default (for example `sandwich::NeweyWest`), with
  ordinary *F* and *t* critical values. Not used by the DM test.

## Value

An S3 object of class `"ik_forecast_eval"` with elements:

- test:

  Character. The test performed.

- statistic:

  Numeric. The test statistic: *F* for the bias test, *t* for the other
  two.

- df:

  Numeric. Its degrees of freedom.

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

The bias test is a joint one. It can reject because forecasts are too
high or too low on average, or because they move too much or too little.

The efficiency test regresses \\e_t\\ on \\e\_{t-h}\\. It is not the
test of Nordhaus (1987), which asks whether successive revisions to the
forecast of one event are related, and needs several forecasts of each
event.

Errors from optimal `horizon`-step forecasts are correlated up to
`horizon - 1` periods apart, so ordinary standard errors are too small
when `horizon > 1`. The bias and efficiency tests then use the
equal-weighted cosine test of Lazarus, Lewis, Stock and Watson (2018),
with `floor(0.4 * n^(2/3))` cosine terms (at least 2) and *F* critical
values that allow for the noise in the estimated variance.

It still rejects good forecasts too often when they are long-range, the
series is persistent and the sample is short. In simulations with an
optimal forecast of an AR(1) and 100 observations, the bias test at a
nominal 5% rejected 7% of the time (coefficient 0.5) to 13% (0.9) with
`horizon = 4`, and 7% to 17% with `horizon = 12`. Treat a rejection with
a long horizon and a short sample as weak evidence.

The Diebold-Mariano test uses the equal-weight long-run variance of the
original paper with the Harvey, Leybourne and Newbold (1997) correction
and *t*(n - 1) p-values. It matches
[`forecast::dm.test()`](https://pkg.robjhyndman.com/forecast/reference/dm.test.html)
when that variance is positive. When it is not, this function uses
Bartlett weights, with a warning. With `horizon = 12` and 100
observations it rejected equally accurate forecasts 10% of the time at a
nominal 5%. It assumes non-nested models; for nested models see Clark
and West (2007).

## References

Clark, T. E. and West, K. D. (2007). "Approximately Normal Tests for
Equal Predictive Accuracy in Nested Models." Journal of Econometrics,
138(1), 291-311.
[doi:10.1016/j.jeconom.2006.05.023](https://doi.org/10.1016/j.jeconom.2006.05.023)

Diebold, F. X. and Mariano, R. S. (1995). "Comparing Predictive
Accuracy." Journal of Business and Economic Statistics, 13(3), 253-263.
[doi:10.1080/07350015.1995.10524599](https://doi.org/10.1080/07350015.1995.10524599)

Harvey, D., Leybourne, S. and Newbold, P. (1997). "Testing the Equality
of Prediction Mean Squared Errors." International Journal of
Forecasting, 13(2), 281-291.
[doi:10.1016/S0169-2070(96)00719-4](https://doi.org/10.1016/S0169-2070%2896%2900719-4)

Lazarus, E., Lewis, D. J., Stock, J. H. and Watson, M. W. (2018). "HAR
Inference: Recommendations for Practice." Journal of Business and
Economic Statistics, 36(4), 541-559.
[doi:10.1080/07350015.2018.1506926](https://doi.org/10.1080/07350015.2018.1506926)

Mincer, J. A. and Zarnowitz, V. (1969). "The Evaluation of Economic
Forecasts." In J. A. Mincer (ed.), Economic Forecasts and Expectations:
Analysis of Forecasting Behavior and Performance, NBER, 3-46.
<https://www.nber.org/books-and-chapters/economic-forecasts-and-expectations-analysis-forecasting-behavior-and-performance/evaluation-economic-forecasts>

Nordhaus, W. D. (1987). "Forecasting Efficiency: Concepts and
Applications." The Review of Economics and Statistics, 69(4), 667-674.
[doi:10.2307/1935962](https://doi.org/10.2307/1935962)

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
#> • Test statistic: F(2, 74) = 20.0156
#> • p-value: 0
#> • Reject H0 (alpha = 0 and beta = 1): the forecasts are off on average, or move
#>   too much or too little.
#> • Coefficients: alpha = 0.8062, beta = 0.4524

# Diebold-Mariano test
dm <- ik_forecast_eval(actual, forecast1, test = "dm", forecast2 = forecast2)
print(dm)
#> 
#> ── Forecast Evaluation ─────────────────────────────────────────────────────────
#> • Test: Diebold-Mariano Test
#> • Test statistic: t(75) = -1.3613
#> • p-value: 0.1775
#> • No significant difference in predictive accuracy between the two forecasts.
#> • Coefficients: mean_loss_diff = -0.0547
```
