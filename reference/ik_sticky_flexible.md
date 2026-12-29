# Decompose inflation into sticky and flexible components

Splits CPI components into sticky-price and flexible-price categories
based on a user-provided classification, then computes separate weighted
inflation measures for each group. Bryan and Meyer (2010) split the US
CPI this way, using the frequencies of price change in Bils and Klenow
(2004), and the Atlanta Fed publishes the result as its sticky-price
CPI. Here the split is yours to choose.

## Usage

``` r
ik_sticky_flexible(
  data,
  classification,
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

- classification:

  A named logical vector or a data.frame. If a named logical vector,
  names correspond to item names and `TRUE` indicates sticky. If a
  data.frame, it must have columns `item` (character) and `sticky`
  (logical).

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

An S3 object of class `"ik_sticky_flex"` with elements:

- result:

  data.frame with columns: date, sticky, flexible, headline. `headline`
  covers the classified items only. A group with no items in a period is
  `NA`, and so is one with a missing price change, with a warning.

- classification:

  Named logical vector mapping the items in `data` to sticky/flexible.

## References

Bils, M. and Klenow, P. J. (2004). "Some Evidence on the Importance of
Sticky Prices." Journal of Political Economy, 112(5), 947-985.
[doi:10.1086/422559](https://doi.org/10.1086/422559)

Bryan, M. F. and Meyer, B. (2010). "Are Some Prices in the CPI More
Forward Looking Than Others? We Think So." Federal Reserve Bank of
Cleveland, Economic Commentary 2010-02.
[doi:10.26509/frbc-ec-201002](https://doi.org/10.26509/frbc-ec-201002)

## Examples

``` r
data <- ik_sample_data("components")
# Classify items
class_vec <- c(
  Food = FALSE, Housing = TRUE, Transport = FALSE,
  Clothing = FALSE, Health = TRUE, Education = TRUE,
  Communication = TRUE, Recreation = FALSE,
  Restaurants = TRUE, Other = FALSE
)
sf <- ik_sticky_flexible(data, classification = class_vec)
print(sf)
#> 
#> ── Sticky vs Flexible Price Inflation ──────────────────────────────────────────
#> • Sticky items: 5
#> • Flexible items: 5
#> • Mean sticky inflation: 0.3%
#> • Mean flexible inflation: 0.23%
#> • Correlation: -0.042
#> • Observations: 120
plot(sf)
```
