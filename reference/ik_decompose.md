# Decompose inflation into weighted component contributions

Computes the weighted contribution of each CPI component to headline
inflation. The contribution of item i is `weight_i * price_change_i`,
and headline inflation is the sum of all contributions for each period.

## Usage

``` r
ik_decompose(
  data,
  date_col = "date",
  item_col = "item",
  change_col = "price_change",
  weight_col = "weight"
)
```

## Arguments

- data:

  A data.frame containing component-level inflation data: one row per
  item and period, with price changes as proportions (`0.003` for 0.3%).

- date_col:

  Character. Name of the date column. Default `"date"`. Use `Date`
  values, or text or numbers that sort in time order (`"2015-01"`).

- item_col:

  Character. Name of the item/component column. Default `"item"`.

- change_col:

  Character. Name of the price change column. Default `"price_change"`.

- weight_col:

  Character. Name of the weight column. Default `"weight"`.

## Value

An S3 object of class `"ik_decomposition"` with elements:

- contributions:

  data.frame with columns: date, item, weight, price_change,
  contribution.

- headline:

  data.frame with columns: date, headline_inflation.

## Details

Weights are rescaled to sum to 1 in each period, with a warning if they
do not already. A partial basket is therefore treated as the whole, and
the contributions are not `weight * price_change` with the weights you
gave.

The result is in date order whatever the order of the rows. A period
with a missing price change has a headline of `NA`, with a warning.
[`ik_core()`](https://charlescoverdale.github.io/inflationkit/reference/ik_core.md)
leaves the item out instead.

## Contributions over a year

Each result is for one period. The contributions of twelve months do not
add up to the change over the year, because prices compound: a rise late
in the year starts from a higher level. When inflation is low the gap is
small. In the UK in October 2022, when prices had risen by 11.1%, adding
up gave 10.5.

To allow for it, multiply each month's contribution by the price level
as the month began, relative to the start of the year. The contributions
then add up to the compounded change exactly. The last example does
this.

Official indices take one more step. They keep the quantities in a
basket fixed during the year, not its weights, so an item that has
become dearer weighs more. If you have index levels, multiply each
weight by the item's index in the month before, divided by its index
when the weights were set (December, for the UK), and rescale the
weights to sum to 1. With both steps the contributions of the 12 UK
divisions are within 0.04 points of those the Office for National
Statistics publishes, in every month from December 2015 to November
2026.

## Examples

``` r
data <- ik_sample_data("components")
decomp <- ik_decompose(data)
print(decomp)
#> 
#> ── Inflation Decomposition ─────────────────────────────────────────────────────
#> • Period: 2015-01-01 to 2024-12-01
#> • Number of items: 10
#> • Mean headline inflation: 0.26%
plot(decomp)


# Contributions to the change over the last 12 months, in per cent
last <- tail(decomp$headline, 12)
last$level <- cumprod(1 + last$headline_inflation) /
  (1 + last$headline_inflation)          # prices as each month began
year <- merge(decomp$contributions, last)
points <- 100 * tapply(year$contribution * year$level, year$item, sum)
round(sort(points, decreasing = TRUE), 2)
#>       Housing    Recreation          Food     Transport         Other 
#>          1.18          0.47          0.45          0.35          0.27 
#>        Health   Restaurants     Education Communication      Clothing 
#>          0.26          0.24          0.15         -0.05         -0.16 
sum(points)                              # the compounded change
#> [1] 3.155899
```
