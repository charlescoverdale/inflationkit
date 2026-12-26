# Changelog

## inflationkit (development version)

### Bug fixes

These came from an audit of every exported function against independent
calculations.

- [`ik_persistence()`](https://charlescoverdale.github.io/inflationkit/reference/ik_persistence.md)
  and `ik_trend(method = "beveridge_nelson")` no longer pick an AR order
  that leaves almost no degrees of freedom on short series. The
  automatic search now stops at a fifth of the series length, a limit
  chosen by simulation. **Results change** for series shorter than 60
  observations: 20 annual inflation rates between 0.9 and 3.3 gave an
  AR(10) with persistence -3.815, and now give an AR(2) with 0.441. A
  larger `max_order` is reduced with a message, and an `ar_order` that
  leaves no degrees of freedom is an error.

- The same two functions compare every AR order on the same
  observations, so the order no longer depends on the units of the data.
  **Results change** at any length: the built-in headline series gave
  0.647 (AR(1)) in per cent and 0.415 (AR(12)) in basis points, and now
  gives 0.647 in both.

- `ik_trend(method = "moving_average")` centres even windows, the
  default for quarterly and monthly data, by giving half weight to the
  first and last of `window + 1` periods. They were half a period off.
  The ends, where the window does not fit, are now `NA` for every window
  instead of a shorter average. **Results change**: for the line 1 to 20
  with `window = 4`, the trend at period 3 was 2.5 and is now 3.

- [`ik_core()`](https://charlescoverdale.github.io/inflationkit/reference/ik_core.md)
  leaves out items with a missing price change, with one warning, in
  every method. **Results change**: the weighted median used to count
  their weight (0.0023 with Food missing in the first sample month, now
  -0.0005), and the other methods gave `NA`.

- `ik_core(method = "weighted_median")` averages the two middle items
  when the cumulative weight is exactly one half. Rounding error used to
  decide between them. **Results change** in 14 of the 120 sample
  months: December 2016 was 0.00379 and is now 0.00360.

- [`ik_sticky_flexible()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sticky_flexible.md)
  gives `NA`, not 0, for a group with no items in a period. **Results
  change** in those periods.

- [`ik_diffusion()`](https://charlescoverdale.github.io/inflationkit/reference/ik_diffusion.md)
  has a `frequency` argument for `threshold = "target"`. The annual
  target was always turned into a monthly rate, so annual changes of
  0.5, 1, 1.5 and 5% against 2% gave an index of 1. With
  `frequency = "annual"` it is 0.25. The default is still monthly.

- [`ik_phillips()`](https://charlescoverdale.github.io/inflationkit/reference/ik_phillips.md)
  accepts `lags = 0`, which gives the expectations-augmented curve
  without lagged inflation. The help page now says that, with the same
  lags, `"expectations_augmented"` and `"hybrid"` are the same
  regression.

- [`ik_phillips()`](https://charlescoverdale.github.io/inflationkit/reference/ik_phillips.md)
  accepts `robust_se` in upper or lower case and stops on anything it
  does not know. `"hac"` used to give OLS standard errors.

- The
  [`ik_phillips()`](https://charlescoverdale.github.io/inflationkit/reference/ik_phillips.md)
  chart draws the reported slope. It drew the slope of a separate
  two-variable fit (-0.2373 against a reported -0.1475 on the sample
  data).

- The
  [`ik_decompose()`](https://charlescoverdale.github.io/inflationkit/reference/ik_decompose.md)
  chart draws negative contributions below zero. They were drawn as
  positive bars. The chart also accepts dates that are text or numbers.

- [`ik_decompose()`](https://charlescoverdale.github.io/inflationkit/reference/ik_decompose.md)
  warns when weights do not sum to 1, as
  [`ik_core()`](https://charlescoverdale.github.io/inflationkit/reference/ik_core.md)
  does, because contributions are then not weight times price change.
  The help page says so too.

- `date_col` and `item_col` work with any column name. Any name other
  than “date” and “item” gave an error.

- Missing weights, data with no rows, a negative `lambda`, and constant
  forecasts or errors in
  [`ik_forecast_eval()`](https://charlescoverdale.github.io/inflationkit/reference/ik_forecast_eval.md)
  give a clear error.

- Help and README:
  [`ik_trend()`](https://charlescoverdale.github.io/inflationkit/reference/ik_trend.md)
  gives the monthly lambda of Ravn and Uhlig (2002), 129600, beside the
  default of 14400;
  [`ik_breakeven()`](https://charlescoverdale.github.io/inflationkit/reference/ik_breakeven.md)
  says that yields are in per cent; the README no longer calls the
  quarterly sample data monthly or says that `ons::ons_cpi()` returns
  components.

### Earlier changes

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

### Corrected claims about sources

- The help for
  [`ik_sticky_flexible()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sticky_flexible.md)
  said that it follows the Atlanta Fed’s method. The split of the CPI
  into sticky and flexible prices is Bryan and Meyer’s (2010), which the
  Atlanta Fed publishes; the function uses whatever split you supply.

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
