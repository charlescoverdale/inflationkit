# Changelog

## inflationkit (development version)

### Efficiency test removed

- `ik_forecast_eval(test = "efficiency")` is gone. It was called the
  Nordhaus test, but Nordhaus (1987) tests revisions to several
  forecasts of the same event. This one looked at past errors instead,
  with no published source, and for forecasts more than one period ahead
  it almost always rejected good ones. To test one series of forecasts,
  use `test = "bias"`.

### Corrections from the last check

- `ik_trend(method = "beveridge_nelson")` stops if the predicted changes
  in the series do not die out, because the trend is then not defined.
  It returned a number that meant nothing: UK inflation from January
  2017 to July 2022, which ended at 10.1%, had a “trend” of -65.9%. If
  the changes only swing within the year, as in data with a seasonal
  pattern, there is a trend and a warning: set `frequency` so that the
  function knows how long a year is. There is also a warning when the
  trend goes far beyond the data. For UK inflation from June 2012 to May
  2022 it ends at -149. The figures in the paper are not affected.

- The printed verdict of
  [`ik_persistence()`](https://charlescoverdale.github.io/inflationkit/reference/ik_persistence.md)
  says that it is a rule of thumb, and the help says that the three
  methods can disagree about the same series.

- The paper no longer lists a test for serially correlated errors, which
  the package does not have, and says which variance the Diebold-Mariano
  test uses.

### Results that change

These came from an audit of every exported function against independent
calculations.

- `ik_phillips(robust_se = "HAC")` uses the equal-weighted cosine
  estimator of Lazarus, Lewis, Stock and Watson (2018), as
  [`ik_forecast_eval()`](https://charlescoverdale.github.io/inflationkit/reference/ik_forecast_eval.md)
  does. Newey-West with a short lag found effects that were not there in
  19% of samples of 40 quarters at a nominal 5%; the rate is now 10%.
  **Results change** for everyone who uses this option: with the
  built-in data the p-value of the slope was 0.029 and is now 0.079. The
  help gives the rates for each kind of standard error, and the result
  has a new element, `df`.

- [`?ik_decompose`](https://charlescoverdale.github.io/inflationkit/reference/ik_decompose.md)
  shows how to get contributions over a year. Adding up twelve monthly
  ones, as the README and paper did, falls short when inflation is high:
  UK housing in October 2022 came to 3.4 points, where the Office for
  National Statistics has 3.7. The paper and slides are corrected.

- [`print()`](https://rdrr.io/r/base/print.html) for
  [`ik_compare()`](https://charlescoverdale.github.io/inflationkit/reference/ik_compare.md)
  gives the standard deviation in percentage points, like the mean: 0.38
  pp, not 0.00377. The contributions chart uses colours that can be told
  apart when there are more than eight items.

- `ik_persistence(method = "half_life")` reads the half-life from the
  impulse response, as in Marques (2004). It used the largest root
  alone, which is right only for an AR(1). **Results change** when the
  order is above 1: AR coefficients of 1.3 and -0.4 gave 3.1 periods and
  now give 7.4, and US inflation over 12 months, January 2015 to March
  2026, gave 12.7 months and now gives 26.7. A negative AR(1)
  coefficient gave 0 and now gives the time for the size of the effect
  to halve.

- [`ik_decompose()`](https://charlescoverdale.github.io/inflationkit/reference/ik_decompose.md)
  returns the headline and contributions in date order. They came back
  in the order of the rows, so anything computed from the headline as a
  series, such as its persistence, was wrong unless the data were
  sorted.

- [`ik_sticky_flexible()`](https://charlescoverdale.github.io/inflationkit/reference/ik_sticky_flexible.md)
  stops unless the classification is `TRUE` or `FALSE` for every item. A
  column of 0 and 1 picked items by their position, without a message.

- The bias test in
  [`ik_forecast_eval()`](https://charlescoverdale.github.io/inflationkit/reference/ik_forecast_eval.md)
  uses `horizon`, which it ignored. Errors from good `h`-step forecasts
  are correlated up to `h - 1` periods apart, so with `horizon = 4` and
  100 observations it rejected optimal forecasts 24 to 51% of the time
  at a nominal 5%. For `horizon > 1` it now uses the equal-weighted
  cosine test of Lazarus, Lewis, Stock and Watson (2018). The rate is
  now 7 to 13%, and 7 to 17% with `horizon = 12`: better, but still a
  reason to treat a rejection with a long horizon and a short sample as
  weak evidence. Results at `horizon = 1` are unchanged.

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

### Input that is now refused or reported

- `rlang` is now installed with the package. On a computer without it,
  every error message was replaced by “there is no package called
  ‘rlang’”.

- [`ik_phillips()`](https://charlescoverdale.github.io/inflationkit/reference/ik_phillips.md)
  stops when there are too few observations to estimate the curve, or
  when a term does not vary. With the default 4 lags, 7 to 10
  observations gave an R-squared of 1 and no p-values, and printing
  failed.

- [`ik_persistence()`](https://charlescoverdale.github.io/inflationkit/reference/ik_persistence.md)
  stops on a constant series, which it called “low persistence”.
  [`ik_forecast_eval()`](https://charlescoverdale.github.io/inflationkit/reference/ik_forecast_eval.md)
  stops when every forecast is exact, which it called biased.

- The four functions that take component data stop on negative weights,
  weights that are all zero in a period, missing dates or items, and
  items that appear twice in a period. They warn about missing price
  changes, about text dates such as “Jan 2015” that sort alphabetically,
  and about price changes that are probably in per cent: above 100% for
  one item, or above 10% on average. UK prices for May 2026, entered in
  per cent, gave inflation of 19.1% in a month without a word. It was
  0.19%.

- Arguments that a method does not use now give a warning: `exclude`
  without `method = "exclusion"` returned a trimmed mean of everything,
  food included.
  [`ik_diffusion()`](https://charlescoverdale.github.io/inflationkit/reference/ik_diffusion.md)
  stops if `target` is not a proportion.

- [`ik_compare()`](https://charlescoverdale.github.io/inflationkit/reference/ik_compare.md)
  warns when the measures cover different periods.

### Printing and charts

- [`ik_breakeven()`](https://charlescoverdale.github.io/inflationkit/reference/ik_breakeven.md)
  with several yields and no maturity can be printed. It stopped with an
  error.

- Charts take your own title, axis labels and limits:
  `plot(x, main = "...")` was an error for every one of them. They also
  stay side by side after `par(mfrow = )`, which they reset.

- The core, comparison, diffusion and sticky-flexible charts accept
  years and text months. Years were drawn as days in 1970, and text
  stopped with an error.

- The breakeven chart sorts by maturity, legends no longer cover the
  data, and the decomposition chart’s labels are no longer cut off or
  overprinted.

### Help pages

- [`ik_persistence()`](https://charlescoverdale.github.io/inflationkit/reference/ik_persistence.md)
  says that its estimates are biased downwards in short samples and that
  the correction of Andrews and Chen (1994) is not applied.

- [`ik_diffusion()`](https://charlescoverdale.github.io/inflationkit/reference/ik_diffusion.md)
  says that its default index is a share of the basket by weight, not of
  the number of items. The monthly value of 14400 in
  [`ik_trend()`](https://charlescoverdale.github.io/inflationkit/reference/ik_trend.md)
  is no longer credited to Backus and Kehoe (1992).

- The papers cited in the help pages have a DOI or a link where one
  exists. The package description gives 1993 as the year of the Bryan
  and Cecchetti working paper it links to; 1994 is the year of the book
  chapter.

### Earlier changes

- `ik_trend(method = "beveridge_nelson")` now returns the
  Beveridge-Nelson trend. The expected future change is a function of
  the last `p` demeaned differences, but the state vector held the AR
  residuals. With an AR(1) in first differences the trend should be
  `x[t] + phi / (1 - phi) * (dx[t] - mu)`. The trend is now also
  available for the first `p` periods that needed lagged residuals
  before.

- `ik_forecast_eval(test = "dm")` now applies the Harvey, Leybourne and
  Newbold (1997) correction with *t*(n - 1) p-values and the
  equal-weight long-run variance. It matches
  [`forecast::dm.test()`](https://pkg.robjhyndman.com/forecast/reference/dm.test.html)
  and `nowcast::nc_dm_test()` when that variance is positive. Previously
  it used Bartlett weights, no correction and normal p-values, so
  statistics and p-values change at every horizon (one short example
  moves from -2.63 to -2.46).

- [`ik_forecast_eval()`](https://charlescoverdale.github.io/inflationkit/reference/ik_forecast_eval.md)
  gains a `vcov` argument that takes a covariance function such as
  `sandwich::NeweyWest` for the bias test. Results gain `df`,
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
