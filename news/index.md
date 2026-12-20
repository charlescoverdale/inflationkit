# Changelog

## inflationkit (development version)

- `ik_trend(method = "beveridge_nelson")` now returns the
  Beveridge-Nelson trend. The expected future change is a function of
  the last `p` demeaned differences, but the state vector held the AR
  residuals. With an AR(1) in first differences the trend should be
  `x[t] + phi / (1 - phi) * (dx[t] - mu)`. The trend is now also
  available for the first `p` periods that needed lagged residuals
  before.

- [`ik_forecast_eval()`](https://charlescoverdale.github.io/inflationkit/reference/ik_forecast_eval.md)
  now uses the `horizon` argument for all three tests. Errors from
  optimal `h`-step forecasts follow an MA(h - 1), but the bias
  (Mincer-Zarnowitz) and efficiency tests used OLS standard errors
  whatever the horizon. With `h = 4` overlapping forecasts the bias test
  rejected a true null about 43% of the time at nominal 5%. For
  `horizon > 1` both tests now use the equal-weight (Hansen-Hodrick) HAC
  covariance at lag `h - 1`, which is consistent under the null. They
  fall back to Newey-West weights, with a warning, if it is not positive
  definite. The efficiency test now regresses `e_t` on `e_{t-h}`,
  because errors fewer than `h` periods apart are correlated even for
  optimal forecasts. Results at `horizon = 1` are unchanged for these
  two tests.

- `ik_forecast_eval(test = "dm")` now applies the Harvey, Leybourne and
  Newbold (1997) correction with *t*(n - 1) p-values and the
  equal-weight long-run variance. It matches
  [`forecast::dm.test()`](https://pkg.robjhyndman.com/forecast/reference/dm.test.html)
  and `nowcast::nc_dm_test()`. Previously it used Bartlett weights, no
  correction and normal p-values, so statistics and p-values change at
  every horizon (the README example moves from -2.63 to -2.46).

- [`ik_forecast_eval()`](https://charlescoverdale.github.io/inflationkit/reference/ik_forecast_eval.md)
  gains a `vcov` argument that takes a covariance function such as
  `sandwich::NeweyWest` for the bias and efficiency tests. Results gain
  `vcov_type` and `horizon`. `horizon` is now validated.

- `forecast` added to Suggests for the cross-check tests.

- README: removed the link to the technical working paper, which was
  withdrawn from charlescoverdale.github.io on 5 December 2026 and now
  returns HTTP 404.

## inflationkit 0.1.1

CRAN release: 2026-11-01

Patch release. One fix, to a side effect rather than to any returned
value.

[`ik_sample_data()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sample_data.md)
called `set.seed(42L)` and did not restore the previous state, so
calling it reseeded the caller’s random stream: every later random draw
in the session was silently reset to a fixed sequence. The package’s own
test for this was failing. The seed now applies for the duration of the
call only, and `.Random.seed` is restored on exit (or removed, if the
session had none). The generated data are unchanged.

## inflationkit 0.1.0

CRAN release: 2026-03-26

- Initial release.
- CPI component decomposition into weighted contributions via
  [`ik_decompose()`](https://charlescoverdale.github.io/inflationkit/reference/ik_decompose.md).
- Core inflation measures (trimmed mean, weighted median,
  exclusion-based, asymmetric trim) via
  [`ik_core()`](https://charlescoverdale.github.io/inflationkit/reference/ik_core.md),
  following Bryan and Cecchetti (1994).
- Sticky vs flexible price decomposition via
  [`ik_sticky_flexible()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sticky_flexible.md),
  based on Atlanta Fed methodology (Bils and Klenow, 2004).
- Inflation persistence estimation (sum of AR coefficients, half-life
  via companion matrix, largest root) via
  [`ik_persistence()`](https://charlescoverdale.github.io/inflationkit/reference/ik_persistence.md).
- Diffusion indices via
  [`ik_diffusion()`](https://charlescoverdale.github.io/inflationkit/reference/ik_diffusion.md).
- Phillips curve estimation (traditional, expectations-augmented,
  hybrid) via
  [`ik_phillips()`](https://charlescoverdale.github.io/inflationkit/reference/ik_phillips.md).
  Newey-West HAC standard errors via `robust_se = "HAC"`.
- Breakeven inflation from nominal and real yields via
  [`ik_breakeven()`](https://charlescoverdale.github.io/inflationkit/reference/ik_breakeven.md).
- Trend inflation extraction (Hodrick-Prescott filter with
  frequency-based lambda, Beveridge-Nelson decomposition, exponential
  smoothing, moving average) via
  [`ik_trend()`](https://charlescoverdale.github.io/inflationkit/reference/ik_trend.md).
- Forecast evaluation (Mincer-Zarnowitz bias, Nordhaus efficiency,
  Diebold-Mariano test) via
  [`ik_forecast_eval()`](https://charlescoverdale.github.io/inflationkit/reference/ik_forecast_eval.md).
- Side-by-side comparison of core inflation measures via
  [`ik_compare()`](https://charlescoverdale.github.io/inflationkit/reference/ik_compare.md).
- Built-in sample data via
  [`ik_sample_data()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sample_data.md).
