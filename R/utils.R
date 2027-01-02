# Validation helpers -----------------------------------------------------------

#' Validate that input is a numeric vector with no NAs
#'
#' @param x Object to validate.
#' @param name Name of the argument (used in error messages).
#'
#' @return Invisible `x` if valid.
#'
#' @noRd
validate_numeric_vector <- function(x, name) {
  if (!is.numeric(x)) {
    cli_abort("{.arg {name}} must be a numeric vector, not {.cls {class(x)}}.")
  }
  if (anyNA(x)) {
    cli_abort("{.arg {name}} must not contain NA values.")
  }
  invisible(x)
}

#' Validate that input is a single positive integer
#'
#' @param x Object to validate.
#' @param name Name of the argument (used in error messages).
#'
#' @return Invisible `x` if valid.
#'
#' @noRd
validate_positive_integer <- function(x, name) {
  if (length(x) != 1L || !is.numeric(x) || is.na(x) ||
      x != as.integer(x) || x < 1L) {
    cli_abort("{.arg {name}} must be a single positive integer.")
  }
  invisible(x)
}

#' Validate that input is a single finite numeric value
#'
#' @param x Object to validate.
#' @param name Name of the argument (used in error messages).
#'
#' @return Invisible `x` if valid.
#'
#' @noRd
validate_scalar <- function(x, name) {

  if (length(x) != 1L || !is.numeric(x) || is.na(x) || !is.finite(x)) {
    cli_abort("{.arg {name}} must be a single finite numeric value.")
  }
  invisible(x)
}

#' Validate a data.frame has required columns with appropriate types
#'
#' @param data Object to validate.
#' @param required_cols Character vector of required column names.
#' @param numeric_cols Those that must be numeric. Callers with a date or item
#'   column of another name must say which are numeric.
#'
#' @return Invisible `data` if valid.
#'
#' @noRd
validate_data <- function(data, required_cols,
                          numeric_cols = setdiff(required_cols,
                                                 c("date", "item"))) {
  if (!is.data.frame(data)) {
    cli_abort("{.arg data} must be a data.frame, not {.cls {class(data)}}.")
  }
  missing_cols <- setdiff(required_cols, names(data))
  if (length(missing_cols) > 0L) {
    cli_abort(
      "{.arg data} is missing required column{?s}: {.field {missing_cols}}."
    )
  }
  if (nrow(data) == 0L) {
    cli_abort("{.arg data} has no rows.")
  }
  for (col in numeric_cols) {
    if (!is.numeric(data[[col]])) {
      cli_abort(
        "Column {.field {col}} must be numeric, not {.cls {class(data[[col]])}}."
      )
    }
  }
  invisible(data)
}

#' Read component data into a standard data frame
#'
#' Used by every function that takes one row per item and period. Stops on
#' anything that would give a wrong answer without a message.
#'
#' @param data The data the user supplied.
#' @param date_col,item_col,change_col,weight_col Column names.
#' @param drop_missing What happens to an item with no price change: left out
#'   by [ik_core()], or kept so that the period is `NA`.
#'
#' @return A data.frame with columns date, item, weight and price_change.
#'
#' @noRd
read_components <- function(data, date_col, item_col, change_col, weight_col,
                            drop_missing = FALSE) {
  validate_data(data, c(date_col, item_col, change_col, weight_col),
                numeric_cols = c(change_col, weight_col))
  df <- data.frame(
    date = data[[date_col]],
    item = data[[item_col]],
    weight = data[[weight_col]],
    price_change = data[[change_col]],
    stringsAsFactors = FALSE
  )
  if (is.factor(df$date)) df$date <- as.character(df$date)
  if (is.factor(df$item)) df$item <- as.character(df$item)

  if (anyNA(df$date) || anyNA(df$item)) {
    cli_abort("Dates and items must not be missing.")
  }
  # "2025 JAN", as the ONS writes it, and "2025-1" start with the year and still
  # sort in the wrong order
  if (is.character(df$date) &&
      (!all(grepl("^[0-9]{4}([^0-9]|$)", df$date)) || any(grepl("[A-Za-z]{3}", df$date)) ||
       length(unique(nchar(df$date))) > 1L)) {
    cli_warn(c(
      "Dates are text that may not sort in order of time, and the result is in alphabetical order.",
      "i" = "Convert {.field {date_col}} with {.fn as.Date} first."
    ))
  }
  twice <- duplicated(df[c("date", "item")])
  if (any(twice)) {
    first <- df[twice, ][1L, ]
    cli_abort(
      "{.field {first$item}} appears more than once in {as.character(first$date)}. Each item needs one row per period."
    )
  }

  if (anyNA(df$weight)) {
    cli_abort("Weights must not contain NA values.")
  }
  if (any(df$weight < 0)) {
    cli_abort("Weights must not be negative.")
  }
  no_weight <- tapply(df$weight, as.character(df$date), sum) == 0
  if (any(no_weight)) {
    cli_abort("Weights are all zero in {names(no_weight)[no_weight][1L]}.")
  }

  no_price <- is.na(df$price_change)
  if (any(no_price)) {
    what <- if (drop_missing) {
      "They are left out and the other weights in those periods are rescaled."
    } else {
      "Those periods are {.val {NA}} in the result."
    }
    n_missing <- sum(no_price)
    cli_warn(c(
      "{n_missing} missing price change{?s} ({.field {unique(df$item[no_price])}}).",
      "i" = what
    ))
  }
  # Twelve UK divisions, 2015 to 2026: the average size of a change was 0.03 or
  # less over a month and 0.09 or less over a year as a proportion, and never
  # below 0.13 in per cent
  size <- abs(df$price_change[!no_price])
  if (any(size > 1) || (length(size) > 0L && mean(size) > 0.1)) {
    cli_warn(c(
      if (any(size > 1)) {
        "Some prices change by more than 100% in one period."
      } else {
        "Prices change by {round(100 * mean(size))}% on average in one period."
      },
      "i" = "Price changes are proportions: 0.003 for 0.3%. Divide by 100 if yours are in per cent."
    ))
  }
  df
}

#' Warn once if any period's weights do not sum to about 1
#'
#' A partial basket is treated as the whole.
#'
#' @param weight Numeric vector of weights.
#' @param date Period of each weight.
#'
#' @return Invisible `NULL`.
#'
#' @noRd
check_weights <- function(weight, date) {
  dates <- unique(date)
  w_sum <- vapply(seq_along(dates), function(i) {
    sum(weight[date == dates[i]])
  }, numeric(1))
  off <- which(abs(w_sum - 1) > 0.01)
  if (length(off) > 0L) {
    first <- off[order(dates[off])[1L]]
    cli_warn(
      "Weights do not sum to 1 for date {as.character(dates[first])} (sum = {round(w_sum[first], 4)}). Normalising internally."
    )
  }
  invisible(NULL)
}

#' Horizontal positions for dates of any kind
#'
#' Dates and numbers are plotted as they are. Text, such as "2015-01", is
#' plotted at 1, 2, ... in sorted order, with labels from `time_axis()`.
#'
#' @param d Dates to place.
#' @param all All dates on the chart.
#' @noRd
date_position <- function(d, all = d) {
  if (inherits(d, c("Date", "POSIXt")) || is.numeric(d)) return(d)
  match(as.character(d), sort(unique(as.character(all))))
}

#' Axis for a time series, with vertical grid lines at its labels
#' @param all The dates given to `date_position()`, or `NULL` for a numeric axis.
#' @noRd
time_axis <- function(all = NULL) {
  if (inherits(all, "Date")) {
    at <- graphics::axis.Date(1, x = all)
  } else if (inherits(all, "POSIXt")) {
    at <- graphics::axis.POSIXct(1, x = all)
  } else if (is.null(all) || is.numeric(all)) {
    at <- graphics::axis(1)
  } else {
    labels <- sort(unique(as.character(all)))
    at <- unique(round(pretty(c(1, length(labels)))))
    at <- at[at >= 1 & at <= length(labels)]
    graphics::axis(1, at = at, labels = labels[at])
  }
  abline(v = as.numeric(at), col = "grey92")
  abline(h = graphics::axTicks(2), col = "grey92")
}

#' An empty chart with axes, grid and titles
#'
#' Data are added afterwards, so the grid is behind them. Anything the user
#' passes to `plot()` replaces the default given here.
#'
#' @param x,y Values that set the limits.
#' @param user List of the user's arguments.
#' @param time Dates for `time_axis()`.
#' @param n_legend Lines in the legend, which gets its own space at the top.
#' @param ... Defaults for `plot()`.
#' @noRd
chart_frame <- function(x, y, user, time = NULL, n_legend = 0, ...) {
  limits <- range(y, na.rm = TRUE)
  height <- diff(limits)
  if (height == 0) height <- max(abs(limits[1]) * 0.1, 1e-4)
  limits <- limits + height * c(-0.05, 0.05 + 0.08 * n_legend)
  args <- utils::modifyList(
    list(xlim = range(x), ylim = limits, ...),
    user
  )
  # Drawn by hand, or not meant for an empty frame
  own_axis <- identical(args$xaxt, "n")
  args$xaxt <- "n"
  args$type <- "n"
  do.call(plot, c(list(range(x), limits), args))
  if (!own_axis) time_axis(time)
  invisible(NULL)
}

#' Format a proportion as a percentage string
#'
#' @param x Numeric value (proportion).
#'
#' @return Character string (e.g., 0.05 becomes "5%").
#'
#' @noRd
fmt_pct <- function(x) {
  paste0(round(x * 100, 2), "%")
}

#' Format a proportion as percentage points
#'
#' @param x Numeric value (proportion).
#'
#' @return Character string (e.g., 0.02 becomes "2 pp").
#'
#' @noRd
fmt_pp <- function(x) {
  paste0(round(x * 100, 2), " pp")
}

# Set the RNG seed for the duration of the calling function only, restoring the
# caller's .Random.seed on exit. ik_sample_data() needs a fixed seed so its
# demonstration data are reproducible, but it should not leave the caller's
# random stream reseeded: every later draw in the session would otherwise be
# silently reset to the same sequence.
#
# Touching globalenv() is unavoidable: .Random.seed lives there by
# definition. This restores the caller's state rather than adding to it.
.local_seed <- function(seed, frame = parent.frame()) {
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  restore <- if (had_seed) {
    old <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    substitute(
      assign(".Random.seed", value, envir = globalenv()),
      list(value = old)
    )
  } else {
    # No stream existed before the call, so leave none behind.
    quote(suppressWarnings(rm(".Random.seed", envir = globalenv())))
  }
  do.call(on.exit, list(restore, add = TRUE, after = FALSE), envir = frame)
  set.seed(seed)
  invisible(NULL)
}
