#' Estimate trend inflation
#'
#' Extracts the trend component from an inflation series using one of four
#' methods: Hodrick-Prescott filter, Beveridge-Nelson decomposition,
#' exponential smoothing, or centred moving average.
#'
#' @param x Numeric vector. An inflation time series.
#' @param method Character. One of `"hp"`, `"beveridge_nelson"`,
#'   `"exponential_smooth"`, or `"moving_average"`.
#' @param frequency Character. Data frequency: `"quarterly"` (default),
#'   `"monthly"`, or `"annual"`. Used to set the HP filter lambda (when
#'   `lambda = NULL`) and moving average window (when `window = NULL`), and to tell a
#'   seasonal swing from a longer one in the Beveridge-Nelson trend.
#' @param lambda Numeric or `NULL`. Smoothing parameter for the HP filter. If
#'   `NULL`, defaults based on `frequency`: 6.25 for annual, 1600 for
#'   quarterly (Hodrick and Prescott, 1997), or 14400 for monthly, a common
#'   convention (1600 times the square of 3). The annual value follows Ravn and
#'   Uhlig (2002), whose rule gives 129600 for monthly data: set
#'   `lambda = 129600` for a monthly trend as smooth as the quarterly and annual
#'   defaults.
#' @param window Integer or `NULL`. Window size for the moving average method.
#'   Defaults to 4 for quarterly, 12 for monthly, or 3 for annual. An even
#'   window covers `window + 1` periods, with half weight on the first and last,
#'   so that it is centred (a 2 x 4 average for quarterly data).
#'
#' @details
#' The Beveridge-Nelson trend is where the series is heading: its value now plus all
#' the changes still to come, as an autoregression of the changes predicts them. If
#' the predicted changes do not die out there is no such place, and the function stops
#' with an error. That can happen when a short series ends in a surge, as UK inflation
#' from 2017 to July 2022 does. If they only swing back and forth within the year, which
#' is common in data with a seasonal pattern, there is a trend and a warning. When they
#' die out very slowly the trend exists but can be absurd. There is a warning if it goes
#' further beyond the data than the data's own range.
#'
#' The parameter of the exponential smoothing is searched for between 0.01 and 0.99,
#' so a value of 0.99 is the limit and not an estimate.
#'
#' @return An S3 object of class `"ik_trend"` with elements:
#' \describe{
#'   \item{trend}{Numeric vector. The estimated trend component. `NA` at the
#'     start for `"beveridge_nelson"`, and at both ends for
#'     `"moving_average"`, where the window does not fit.}
#'   \item{cycle}{Numeric vector. The cyclical component (original minus
#'     trend).}
#'   \item{method}{Character. The method used.}
#'   \item{lambda}{Numeric. HP filter lambda (if applicable).}
#'   \item{window}{Integer. Moving average window (if applicable).}
#'   \item{alpha}{Numeric. Exponential smoothing parameter (if applicable).}
#'   \item{original}{Numeric vector. The original series.}
#' }
#'
#' @references
#' Beveridge, S. and Nelson, C. R. (1981). "A New Approach to Decomposition of
#' Economic Time Series into Permanent and Transitory Components with Particular
#' Attention to Measurement of the 'Business Cycle'." Journal of Monetary
#' Economics, 7(2), 151-174. \doi{10.1016/0304-3932(81)90040-4}
#'
#' Hodrick, R. J. and Prescott, E. C. (1997). "Postwar U.S. Business Cycles:
#' An Empirical Investigation." Journal of Money, Credit and Banking, 29(1),
#' 1-16. \doi{10.2307/2953682}
#'
#' Ravn, M. O. and Uhlig, H. (2002). "On Adjusting the Hodrick-Prescott
#' Filter for the Frequency of Observations." Review of Economics and
#' Statistics, 84(2), 371-376. \doi{10.1162/003465302317411604}
#'
#' @export
#' @examples
#' data <- ik_sample_data("headline")
#' tr <- ik_trend(data$inflation, method = "hp")
#' print(tr)
#' plot(tr)
#'
#' tr_ma <- ik_trend(data$inflation, method = "moving_average", window = 4)
#' print(tr_ma)
ik_trend <- function(x,
                     method = c("hp", "beveridge_nelson",
                                "exponential_smooth", "moving_average"),
                     frequency = c("quarterly", "monthly", "annual"),
                     lambda = NULL,
                     window = NULL) {
  method <- match.arg(method)
  frequency <- match.arg(frequency)
  validate_numeric_vector(x, "x")
  n <- length(x)

  if (n < 6L) {
    cli_abort("{.arg x} must have at least 6 observations.")
  }

  result <- switch(method,
    hp = .trend_hp(x, lambda, frequency),
    beveridge_nelson = .trend_bn(x, frequency),
    exponential_smooth = .trend_es(x),
    moving_average = .trend_ma(x, window, frequency)
  )

  structure(
    list(
      trend = result$trend,
      cycle = x - result$trend,
      method = method,
      lambda = result$lambda,
      window = result$window,
      alpha = result$alpha,
      original = x
    ),
    class = "ik_trend"
  )
}

#' HP filter: solve (I + lambda * K'K)^{-1} x
#' @noRd
.trend_hp <- function(x, lambda, frequency) {
  n <- length(x)

  if (is.null(lambda)) {
    lambda <- switch(frequency,
      annual = 6.25,
      quarterly = 1600,
      monthly = 14400
    )
  }

  validate_scalar(lambda, "lambda")
  if (lambda < 0) {
    cli_abort("{.arg lambda} must not be negative.")
  }

  # Build second-difference matrix K (n-2 x n)
  K <- matrix(0, nrow = n - 2L, ncol = n)
  for (i in seq_len(n - 2L)) {
    K[i, i] <- 1
    K[i, i + 1L] <- -2
    K[i, i + 2L] <- 1
  }

  # Solve: trend = (I + lambda * K'K)^{-1} x
  I_n <- diag(n)
  A <- I_n + lambda * crossprod(K)
  trend <- solve(A, x)

  list(trend = as.numeric(trend), lambda = lambda, window = NULL, alpha = NULL)
}

#' Beveridge-Nelson decomposition (Morley 2002)
#'
#' Computes the BN trend by fitting an AR(p) to first differences and
#' calculating expected future cumulative changes via the companion form.
#' @noRd
.trend_bn <- function(x, frequency) {
  n <- length(x)

  # Step 1: Compute first differences
  dx <- diff(x)
  n_dx <- length(dx)

  # Step 2: Fit AR(p) to first differences (select p by BIC)
  p <- .select_ar_order(dx, max_order = .cap_ar_order(n_dx), ic = "bic")

  if (p == 0L) {
    # No dynamics in differences: trend is a random walk, cycle is zero
    trend <- x
    return(list(trend = trend, lambda = NULL, window = NULL, alpha = NULL))
  }

  ar_coefs <- .fit_ar(dx, p)

  # Step 3: The expected changes only add up to something if they die out. With a root
  # of 1 or more they do not. The formula below still gives a number, and it means nothing.
  # The exception is a swing that is over within a year: it adds up to about nothing over
  # each cycle, so the formula gives a sensible trend
  roots <- .ar_roots(ar_coefs)
  roots <- roots[Mod(roots) >= 1 - 1e-8]
  periods <- 2 * pi / abs(Arg(roots)) # Inf for a positive root: no swing at all
  seasonal <- round(periods) <= c(annual = 1, quarterly = 4, monthly = 12)[[frequency]]
  if (any(!seasonal)) {
    root <- max(Mod(roots[!seasonal]))
    cli_abort(c(
      "The Beveridge-Nelson trend is not defined for this series.",
      "x" = "The equation for its changes does not settle down (largest root {format(round(root, 3), nsmall = 3)}).",
      "i" = "This happens when a short series has a surge in it. Use more years, or another {.arg method}."
    ))
  }
  if (length(roots) > 0L) {
    cli_warn(c(
      "The changes in this series swing back and forth, and the swings do not die out.",
      "i" = "That is common in data with a seasonal pattern. Adjust the series for the season first."
    ))
  }

  # Step 4: Build companion form matrix A (p x p)
  A <- matrix(0, nrow = p, ncol = p)
  A[1, ] <- ar_coefs
  if (p > 1L) {
    for (i in 2:p) {
      A[i, i - 1L] <- 1
    }
  }

  # Step 5: Compute (I - A)^{-1} A for expected future cumulative change
  I_p <- diag(p)
  ImA_inv <- solve(I_p - A)
  G <- ImA_inv %*% A  # G maps state vector to expected future cumulative change

  # e1 selects the first element: expected_change = e1' G s_t
  # which equals G[1, ] %*% s_t

  # Step 6: Deviations of the differences from the mean implied by the AR
  # fit, c / (1 - sum(phi))
  lags <- stats::embed(dx, p + 1L)
  intercept <- mean(lags[, 1L] - lags[, -1L, drop = FALSE] %*% ar_coefs)
  dev <- dx - intercept / (1 - sum(ar_coefs))

  # Step 7: BN trend at each time point. t indexes x[t] and dx[t - 1] is its
  # last difference, so the state needs t - 1 >= p.
  trend <- rep(NA_real_, n)
  for (t in (p + 1L):n) {
    # State vector: the last p deviations, most recent first
    s_t <- dev[(t - 1L):(t - p)]
    trend[t] <- x[t] + sum(G[1, ] * s_t)
  }

  # Changes that die out very slowly add up to a very large number
  beyond <- pmax(min(x) - trend, trend - max(x))
  if (max(beyond, na.rm = TRUE) > diff(range(x))) {
    far <- trend[which.max(beyond)]
    cli_warn(c(
      "The Beveridge-Nelson trend goes far beyond the data: it reaches {format(far, digits = 3)}, and the data run from {format(min(x), digits = 3)} to {format(max(x), digits = 3)}.",
      "i" = "The changes in this series take very long to settle down. Use more years, or another {.arg method}."
    ))
  }

  list(trend = as.numeric(trend), lambda = NULL, window = NULL, alpha = NULL)
}

#' Exponential smoothing with optimised alpha
#' @noRd
.trend_es <- function(x) {
  n <- length(x)

  # Optimise alpha to minimise MSE (one-step-ahead forecast errors)
  obj_fn <- function(alpha) {
    s <- numeric(n)
    s[1] <- x[1]
    for (t in 2:n) {
      s[t] <- alpha * x[t] + (1 - alpha) * s[t - 1]
    }
    # MSE of one-step-ahead forecasts
    errors <- x[2:n] - s[1:(n - 1)]
    mean(errors^2)
  }

  opt <- optim(
    par = 0.3,
    fn = obj_fn,
    method = "Brent",
    lower = 0.01,
    upper = 0.99
  )
  alpha <- opt$par

  # Compute smoothed series with optimal alpha
  trend <- numeric(n)
  trend[1] <- x[1]
  for (t in 2:n) {
    trend[t] <- alpha * x[t] + (1 - alpha) * trend[t - 1]
  }

  list(trend = trend, lambda = NULL, window = NULL, alpha = alpha)
}

#' Centred moving average
#' @noRd
.trend_ma <- function(x, window, frequency) {
  n <- length(x)

  if (is.null(window)) {
    window <- switch(frequency,
      annual = 3L,
      quarterly = 4L,
      monthly = 12L
    )
  }

  validate_positive_integer(window, "window")

  # An even window has no middle period, so use one more with half weights
  # at the ends (the average of the two windows either side)
  weights <- if (window %% 2 == 0) {
    c(0.5, rep(1, window - 1), 0.5) / window
  } else {
    rep(1 / window, window)
  }
  if (length(weights) > n) {
    cli_abort(
      "{.arg window} = {window} needs at least {length(weights)} observations, not {n}."
    )
  }

  trend <- as.numeric(stats::filter(x, weights, sides = 2))

  list(trend = trend, lambda = NULL, window = window, alpha = NULL)
}

#' @export
print.ik_trend <- function(x, ...) {
  cli_h1("Trend Inflation")

  method_label <- switch(x$method,
    hp = paste0("Hodrick-Prescott (lambda = ", x$lambda, ")"),
    beveridge_nelson = "Beveridge-Nelson Decomposition",
    exponential_smooth = paste0("Exponential Smoothing (alpha = ",
                                round(x$alpha, 4), ")"),
    moving_average = paste0("Moving Average (window = ", x$window, ")")
  )

  mean_trend <- mean(x$trend, na.rm = TRUE)
  cycle_vol <- sd(x$cycle, na.rm = TRUE)

  cli_bullets(c(
    "*" = "Method: {method_label}",
    "*" = "Mean trend: {round(mean_trend, 4)}",
    "*" = "Cycle volatility (SD): {round(cycle_vol, 4)}",
    "*" = "Observations: {length(x$original)}"
  ))
  invisible(x)
}

#' @export
plot.ik_trend <- function(x, ...) {
  idx <- seq_along(x$original)

  method_label <- switch(x$method,
    hp = "Hodrick-Prescott",
    beveridge_nelson = "Beveridge-Nelson",
    exponential_smooth = "Exponential Smoothing",
    moving_average = "Moving Average"
  )

  old_par <- par(mar = c(4, 4, 3, 1))
  on.exit(par(old_par))
  chart_frame(
    idx, c(x$original, x$trend), list(...), n_legend = 2,
    xlab = "Period", ylab = "Inflation",
    main = paste("Trend Inflation:", method_label)
  )
  lines(idx, x$original, col = "grey60", lwd = 1.5)
  lines(idx, x$trend, col = "#B2182B", lwd = 2.5)
  legend(
    "topright",
    legend = c("Original", "Trend"),
    col = c("grey60", "#B2182B"),
    lwd = c(1.5, 2.5),
    bty = "n"
  )

  invisible(x)
}
