# Compute breakeven inflation rates

Calculates breakeven inflation as the nominal yield minus the real
(inflation-linked) yield: the average inflation rate at which the two
bonds would return about the same.

## Usage

``` r
ik_breakeven(nominal_yield, real_yield, maturity = NULL)
```

## Arguments

- nominal_yield:

  Numeric vector. Nominal bond yields in per cent (`4.5` for 4.5%, not
  `0.045`), as the printed output and the chart label them.

- real_yield:

  Numeric vector. Real (inflation-linked) bond yields, same length as
  `nominal_yield`.

- maturity:

  Numeric vector or `NULL`. Bond maturities in years. If provided, must
  be the same length as `nominal_yield`.

## Value

An S3 object of class `"ik_breakeven"` with elements:

- breakeven:

  If `maturity` is provided, a data.frame with columns: maturity,
  nominal, real, breakeven. Otherwise, a numeric vector of breakeven
  rates.

- maturity:

  The maturity vector (or `NULL`).

## Details

It is only a rough guide to expected inflation, because it also contains
an inflation risk premium and a liquidity premium. The function returns
the simple difference. The exact figure,
`(1 + nominal) / (1 + real) - 1` with yields as proportions, is slightly
lower when the real yield is positive.

## Examples

``` r
# Breakeven term structure
be <- ik_breakeven(
  nominal_yield = c(4.2, 4.5, 4.8, 5.0),
  real_yield = c(1.8, 2.0, 2.3, 2.5),
  maturity = c(2, 5, 10, 30)
)
print(be)
#> 
#> ── Breakeven Inflation Rates ───────────────────────────────────────────────────
#> • 2Y: 2.4% (nominal 4.2%, real 1.8%)
#> • 5Y: 2.5% (nominal 4.5%, real 2%)
#> • 10Y: 2.5% (nominal 4.8%, real 2.3%)
#> • 30Y: 2.5% (nominal 5%, real 2.5%)
plot(be)


# Simple breakeven (no maturity)
be2 <- ik_breakeven(nominal_yield = 4.5, real_yield = 2.0)
print(be2)
#> 
#> ── Breakeven Inflation Rates ───────────────────────────────────────────────────
#> • Breakeven rate: 2.5%
```
