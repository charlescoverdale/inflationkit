#' Compute an inflation diffusion index
#'
#' Measures the breadth of price increases across CPI components. For each
#' period, computes the share of items with price changes above a threshold, by
#' weight or by number. With weights (the default), an index above 0.5 means that
#' items making up more than half of the basket are above the threshold. With
#' `weighted = FALSE` it means more than half of the items.
#'
#' A period with a missing price change is `NA`, with a warning.
#'
#' @param data A data.frame containing component-level inflation data: one row
#'   per item and period, with price changes as proportions (`0.003` for 0.3%).
#' @param threshold Character. The threshold rule: `"zero"` (price_change > 0),
#'   `"mean"` (above the unweighted mean across items), or `"target"` (above an
#'   annualised target rate, converted to the period set by `frequency`).
#' @param target Numeric. Annualised inflation target as a proportion (for the
#'   `"target"` threshold only). Default `0.02` (2%).
#' @param weighted Logical. If `TRUE` (default), compute the weighted fraction.
#'   If `FALSE`, compute the simple (unweighted) fraction.
#' @param date_col Character. Name of the date column. Default `"date"`. Use
#'   `Date` values, or text or numbers that sort in time order (`"2015-01"`).
#' @param item_col Character. Name of the item/component column. Default
#'   `"item"`.
#' @param change_col Character. Name of the price change column. Default
#'   `"price_change"`.
#' @param weight_col Character. Name of the weight column. Default `"weight"`.
#' @param frequency Character. The period each price change covers:
#'   `"monthly"` (default), `"quarterly"`, or `"annual"`. Only used with
#'   `threshold = "target"`. Use `"annual"` for 12-month changes, even if they
#'   are published every month.
#'
#' @return An S3 object of class `"ik_diffusion"` with elements:
#' \describe{
#'   \item{diffusion}{data.frame with columns: date, diffusion_index.}
#'   \item{threshold}{Character. The threshold type used.}
#'   \item{weighted}{Logical. Whether weights were used.}
#' }
#'
#' @export
#' @examples
#' data <- ik_sample_data("components")
#'
#' # Share of the basket with rising prices
#' d <- ik_diffusion(data, threshold = "zero")
#' print(d)
#' plot(d)
ik_diffusion <- function(data,
                         threshold = c("zero", "mean", "target"),
                         target = 0.02,
                         weighted = TRUE,
                         date_col = "date",
                         item_col = "item",
                         change_col = "price_change",
                         weight_col = "weight",
                         frequency = c("monthly", "quarterly", "annual")) {
  threshold <- match.arg(threshold)
  frequency <- match.arg(frequency)
  if (threshold == "target") {
    validate_scalar(target, "target")
    if (abs(target) >= 1) {
      cli_abort("{.arg target} is a proportion: use {.code 0.02} for 2%, not {target}.")
    }
  } else if (!missing(target)) {
    cli_warn(
      "{.arg target} is only used with {.code threshold = \"target\"}, so it is ignored."
    )
  }
  if (!is.logical(weighted) || length(weighted) != 1L || is.na(weighted)) {
    cli_abort("{.arg weighted} must be {.code TRUE} or {.code FALSE}.")
  }
  df <- read_components(data, date_col, item_col, change_col, weight_col)

  # Convert annualised target to a rate per period for "target" threshold
  periods <- switch(frequency, monthly = 12, quarterly = 4, annual = 1)
  target_rate <- (1 + target)^(1 / periods) - 1

  dates <- sort(unique(df$date))

  diffusion_vals <- vapply(dates, function(d) {
    sub <- df[df$date == d, ]

    above <- switch(threshold,
      zero = sub$price_change > 0,
      mean = sub$price_change > mean(sub$price_change),
      target = sub$price_change > target_rate
    )

    if (weighted) {
      sum(sub$weight[above]) / sum(sub$weight)
    } else {
      mean(above)
    }
  }, numeric(1))

  structure(
    list(
      diffusion = data.frame(
        date = dates,
        diffusion_index = diffusion_vals,
        stringsAsFactors = FALSE
      ),
      threshold = threshold,
      weighted = weighted
    ),
    class = "ik_diffusion"
  )
}

#' @export
print.ik_diffusion <- function(x, ...) {
  cli_h1("Inflation Diffusion Index")

  threshold_label <- switch(x$threshold,
    zero = "Price change > 0",
    mean = "Price change > cross-sectional mean",
    target = "Price change > annualised target"
  )

  mean_diff <- mean(x$diffusion$diffusion_index, na.rm = TRUE)
  latest_diff <- tail(x$diffusion$diffusion_index, 1)

  cli_bullets(c(
    "*" = "Threshold: {threshold_label}",
    "*" = "Weighted: {x$weighted}",
    "*" = "Mean diffusion: {round(mean_diff, 3)}",
    "*" = "Latest diffusion: {round(latest_diff, 3)}",
    "*" = "Observations: {nrow(x$diffusion)}"
  ))
  invisible(x)
}

#' @export
plot.ik_diffusion <- function(x, ...) {
  dates <- date_position(x$diffusion$date)

  old_par <- par(mar = c(4, 4, 3, 1))
  on.exit(par(old_par))
  chart_frame(
    dates, c(0, 1), utils::modifyList(list(ylim = c(0, 1)), list(...)),
    time = x$diffusion$date,
    xlab = "Date", ylab = "Diffusion Index", main = "Inflation Diffusion Index"
  )
  abline(h = 0.5, lty = 2, col = "grey50")
  lines(dates, x$diffusion$diffusion_index, col = "#2166AC", lwd = 2)

  invisible(x)
}
