#' Decompose inflation into weighted component contributions
#'
#' Computes the weighted contribution of each CPI component to headline
#' inflation. The contribution of item i is `weight_i * price_change_i`, and
#' headline inflation is the sum of all contributions for each period.
#'
#' Weights are rescaled to sum to 1 in each period, with a warning if they do
#' not already. A partial basket is therefore treated as the whole, and the
#' contributions are not `weight * price_change` with the weights you gave.
#'
#' The result is in date order whatever the order of the rows. A period with a
#' missing price change has a headline of `NA`, with a warning. [ik_core()]
#' leaves the item out instead.
#'
#' @section Contributions over a year:
#' Each result is for one period. The contributions of twelve months do not add
#' up to the change over the year, because prices compound: a rise late in the
#' year starts from a higher level. When inflation is low the gap is small. In
#' the UK in October 2022, when prices had risen by 11.1%, adding up gave 10.5.
#'
#' To allow for it, multiply each month's contribution by the price level as the
#' month began, relative to the start of the year. The contributions then add up
#' to the compounded change exactly. The last example does this.
#'
#' Official indices take one more step. They keep the quantities in a basket
#' fixed during the year, not its weights, so an item that has become dearer
#' weighs more. If you have index levels, multiply each weight by the item's
#' index in the month before, divided by its index when the weights were set
#' (December, for the UK), and rescale the weights to sum to 1. With both steps
#' the contributions of the 12 UK divisions are within 0.04 points of those the
#' Office for National Statistics publishes, in every month from December 2015
#' to November 2026.
#'
#' @param data A data.frame containing component-level inflation data: one row
#'   per item and period, with price changes as proportions (`0.003` for 0.3%).
#' @param date_col Character. Name of the date column. Default `"date"`. Use
#'   `Date` values, or text or numbers that sort in time order (`"2015-01"`).
#' @param item_col Character. Name of the item/component column. Default
#'   `"item"`.
#' @param change_col Character. Name of the price change column. Default
#'   `"price_change"`.
#' @param weight_col Character. Name of the weight column. Default `"weight"`.
#'
#' @return An S3 object of class `"ik_decomposition"` with elements:
#' \describe{
#'   \item{contributions}{data.frame with columns: date, item, weight,
#'     price_change, contribution.}
#'   \item{headline}{data.frame with columns: date, headline_inflation.}
#' }
#'
#' @export
#' @examples
#' data <- ik_sample_data("components")
#' decomp <- ik_decompose(data)
#' print(decomp)
#' plot(decomp)
#'
#' # Contributions to the change over the last 12 months, in per cent
#' last <- tail(decomp$headline, 12)
#' last$level <- cumprod(1 + last$headline_inflation) /
#'   (1 + last$headline_inflation)          # prices as each month began
#' year <- merge(decomp$contributions, last)
#' points <- 100 * tapply(year$contribution * year$level, year$item, sum)
#' round(sort(points, decreasing = TRUE), 2)
#' sum(points)                              # the compounded change
ik_decompose <- function(data,
                         date_col = "date",
                         item_col = "item",
                         change_col = "price_change",
                         weight_col = "weight") {
  df <- read_components(data, date_col, item_col, change_col, weight_col)

  check_weights(df$weight, df$date)

  # Normalise weights within each date group so they sum to 1
  df <- df[order(df$date), ]
  rownames(df) <- NULL
  dates <- unique(df$date)
  for (d in dates) {
    idx <- df$date == d
    df$weight[idx] <- df$weight[idx] / sum(df$weight[idx])
  }

  # Compute contributions
  df$contribution <- df$weight * df$price_change

  # Compute headline
  headline_vals <- vapply(dates, function(d) {
    sum(df$contribution[df$date == d])
  }, numeric(1))

  headline <- data.frame(
    date = dates,
    headline_inflation = headline_vals,
    stringsAsFactors = FALSE
  )

  structure(
    list(
      contributions = df,
      headline = headline
    ),
    class = "ik_decomposition"
  )
}

#' @export
print.ik_decomposition <- function(x, ...) {
  cli_h1("Inflation Decomposition")
  dates <- x$headline$date
  items <- unique(x$contributions$item)
  mean_hl <- mean(x$headline$headline_inflation, na.rm = TRUE)

  cli_bullets(c(
    "*" = "Period: {min(dates)} to {max(dates)}",
    "*" = "Number of items: {length(items)}",
    "*" = "Mean headline inflation: {fmt_pct(mean_hl)}"
  ))
  invisible(x)
}

#' @export
plot.ik_decomposition <- function(x, ...) {
  contrib <- x$contributions
  dates <- sort(unique(contrib$date))
  items <- unique(contrib$item)

  # If many dates, show the most recent 24 periods
  if (length(dates) > 24L) {
    dates <- tail(dates, 24L)
    contrib <- contrib[contrib$date %in% dates, ]
  }

  # Build contribution matrix: items x dates
  mat <- matrix(0, nrow = length(items), ncol = length(dates))
  rownames(mat) <- items
  for (i in seq_along(items)) {
    for (j in seq_along(dates)) {
      vals <- contrib$contribution[
        contrib$item == items[i] & contrib$date == dates[j]
      ]
      if (length(vals) > 0L) mat[i, j] <- vals[1]
    }
  }

  # Colour palette
  n_items <- length(items)
  cols <- if (n_items <= 8L) {
    grDevices::hcl.colors(n_items, palette = "Set 2")
  } else if (n_items <= 12L) {
    # More hues than this look alike, so light and dark alternate
    grDevices::palette.colors(n_items, palette = "Paired")
  } else {
    rep_len(grDevices::palette.colors(36L, palette = "Polychrome 36"), n_items)
  }

  # Stack positive and negative parts separately, each away from zero: one
  # stack would draw a negative bar on top of the positive ones
  pos <- pmax(mat, 0)
  neg <- pmin(mat, 0)
  args <- utils::modifyList(
    list(
      ylim = range(pretty(range(0, colSums(pos), colSums(neg), na.rm = TRUE))),
      main = "Inflation Decomposition: Component Contributions",
      ylab = "Contribution to Inflation"
    ),
    list(...)
  )
  draw <- function(height, ...) {
    do.call(barplot, utils::modifyList(
      list(height, beside = FALSE, col = cols, border = NA, ...),
      args
    ))
  }

  # Room for the numbers beside the axis title, and for the legend
  old_par <- par(mar = c(5, 5, 3, 8), mgp = c(3.6, 0.8, 0), xpd = TRUE)
  on.exit(par(old_par))
  draw(
    pos,
    names.arg = if (inherits(dates, c("Date", "POSIXt"))) {
      format(dates, "%Y-%m")
    } else {
      as.character(dates)
    },
    las = 2,
    cex.names = 0.7
  )
  barplot(neg, beside = FALSE, col = cols, border = NA, add = TRUE,
          axes = FALSE, axisnames = FALSE)
  abline(h = 0, xpd = FALSE)

  # Placed in the margin itself: an inset grows with the width of the chart
  # and pushed the labels off wide ones
  usr <- par("usr")
  legend(
    usr[2], usr[4],
    legend = items,
    fill = cols,
    border = NA,
    cex = 0.7,
    bty = "n"
  )

  invisible(x)
}
