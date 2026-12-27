# Compute an inflation diffusion index

Measures the breadth of price increases across CPI components. For each
period, computes the share of items with price changes above a
threshold, by weight or by number. With weights (the default), an index
above 0.5 means that items making up more than half of the basket are
above the threshold. With `weighted = FALSE` it means more than half of
the items.

## Usage

``` r
ik_diffusion(
  data,
  threshold = c("zero", "mean", "target"),
  target = 0.02,
  weighted = TRUE,
  date_col = "date",
  item_col = "item",
  change_col = "price_change",
  weight_col = "weight",
  frequency = c("monthly", "quarterly", "annual")
)
```

## Arguments

- data:

  A data.frame containing component-level inflation data: one row per
  item and period, with price changes as proportions (`0.003` for 0.3%).

- threshold:

  Character. The threshold rule: `"zero"` (price_change \> 0), `"mean"`
  (above the unweighted mean across items), or `"target"` (above an
  annualised target rate, converted to the period set by `frequency`).

- target:

  Numeric. Annualised inflation target as a proportion (for the
  `"target"` threshold only). Default `0.02` (2%).

- weighted:

  Logical. If `TRUE` (default), compute the weighted fraction. If
  `FALSE`, compute the simple (unweighted) fraction.

- date_col:

  Character. Name of the date column. Default `"date"`. Use `Date`
  values, or text or numbers that sort in time order (`"2015-01"`).

- item_col:

  Character. Name of the item/component column. Default `"item"`.

- change_col:

  Character. Name of the price change column. Default `"price_change"`.

- weight_col:

  Character. Name of the weight column. Default `"weight"`.

- frequency:

  Character. The period each price change covers: `"monthly"` (default),
  `"quarterly"`, or `"annual"`. Only used with `threshold = "target"`.
  Use `"annual"` for 12-month changes, even if they are published every
  month.

## Value

An S3 object of class `"ik_diffusion"` with elements:

- diffusion:

  data.frame with columns: date, diffusion_index.

- threshold:

  Character. The threshold type used.

- weighted:

  Logical. Whether weights were used.

## Details

A period with a missing price change is `NA`, with a warning.

## Examples

``` r
data <- ik_sample_data("components")

# Share of the basket with rising prices
d <- ik_diffusion(data, threshold = "zero")
print(d)
#> 
#> ── Inflation Diffusion Index ───────────────────────────────────────────────────
#> • Threshold: Price change > 0
#> • Weighted: TRUE
#> • Mean diffusion: 0.765
#> • Latest diffusion: 0.85
#> • Observations: 120
plot(d)
```
