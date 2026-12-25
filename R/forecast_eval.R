#' Evaluate inflation forecasts
#'
#' Runs standard forecast evaluation tests. The bias test (Mincer-Zarnowitz)
#' checks whether forecasts are unbiased. The efficiency test (Nordhaus) checks
#' whether forecast errors can be predicted from errors already known when the
#' forecast was made. The Diebold-Mariano test compares predictive accuracy of
#' two competing forecasts.
#'
#' @details
#' Errors from optimal `horizon`-step forecasts follow an MA(`horizon` - 1)
#' process, so with `horizon > 1` the bias and efficiency regressions have
#' autocorrelated scores and OLS standard errors over-reject. For
#' `horizon > 1` both tests therefore use the equal-weight (Hansen-Hodrick)
#' HAC covariance truncated at lag `horizon - 1`, falling back to Bartlett
#' weights with a warning if it is not positive definite. The efficiency
#' test regresses \eqn{e_t} on \eqn{e_{t-h}} rather than \eqn{e_{t-1}}.
#' The Hansen-Hodrick estimator is consistent but over-rejects in samples
#' of around 100; pass `vcov = sandwich::NeweyWest` (automatic bandwidth
#' with prewhitening) for better small-sample size.
#'
#' The Diebold-Mariano test uses the same equal-weight long-run variance
#' with the Harvey, Leybourne and Newbold (1997) correction and *t*(n - 1)
#' p-values, and matches `forecast::dm.test()`. It assumes non-nested
#' models; for nested models see Clark and West (2007).
#'
#' @param actual Numeric vector. Realised inflation values.
#' @param forecast Numeric vector. Forecast values, same length as `actual`.
#' @param test Character. One of `"bias"`, `"efficiency"`, or `"dm"`.
#' @param forecast2 Numeric vector or `NULL`. Second forecast series (required
#'   for `"dm"` test), same length as `actual`.
#' @param horizon Integer. Forecast horizon `h`. Sets the HAC truncation lag
#'   (`h - 1`) for all three tests, the lag in the efficiency regression,
#'   and the Harvey-Leybourne-Newbold correction in the DM test. Default `1`.
#' @param alternative Character. Alternative hypothesis for the DM test:
#'   `"two.sided"`, `"less"`, or `"greater"`.
#' @param vcov Optional function taking the fitted `lm` object and returning
#'   a coefficient covariance matrix, used by the bias and efficiency tests
#'   in place of the default (for example `sandwich::NeweyWest`). Ignored by
#'   the DM test.
#'
#' @return An S3 object of class `"ik_forecast_eval"` with elements:
#' \describe{
#'   \item{test}{Character. The test performed.}
#'   \item{statistic}{Numeric. The test statistic.}
#'   \item{p_value}{Numeric. The p-value.}
#'   \item{coefficients}{Named numeric vector (for bias and efficiency tests).}
#'   \item{vcov_type}{Character. The covariance (or, for the DM test,
#'     long-run variance) estimator used.}
#'   \item{horizon}{Integer. The forecast horizon.}
#'   \item{conclusion}{Character. A plain-language summary of the result.}
#' }
#'
#' @references
#' Diebold, F. X. and Mariano, R. S. (1995). "Comparing Predictive Accuracy."
#' Journal of Business and Economic Statistics, 13(3), 253-263.
#' \doi{10.1080/07350015.1995.10524599}
#'
#' Hansen, L. P. and Hodrick, R. J. (1980). "Forward Exchange Rates as
#' Optimal Predictors of Future Spot Rates: An Econometric Analysis."
#' Journal of Political Economy, 88(5), 829-853. \doi{10.1086/260910}
#'
#' Harvey, D., Leybourne, S. and Newbold, P. (1997). "Testing the Equality
#' of Prediction Mean Squared Errors." International Journal of
#' Forecasting, 13(2), 281-291. \doi{10.1016/S0169-2070(96)00719-4}
#'
#' Clark, T. E. and West, K. D. (2007). "Approximately Normal Tests for
#' Equal Predictive Accuracy in Nested Models." Journal of Econometrics,
#' 138(1), 291-311. \doi{10.1016/j.jeconom.2006.05.023}
#'
#' @export
#' @examples
#' set.seed(42)
#' data <- ik_sample_data("headline")
#' actual <- data$inflation[5:80]
#' forecast1 <- data$inflation[4:79] + rnorm(76, 0, 0.2)
#' forecast2 <- data$inflation[4:79] + rnorm(76, 0, 0.4)
#'
#' # Mincer-Zarnowitz bias test
#' bias <- ik_forecast_eval(actual, forecast1, test = "bias")
#' print(bias)
#'
#' # Diebold-Mariano test
#' dm <- ik_forecast_eval(actual, forecast1, test = "dm", forecast2 = forecast2)
#' print(dm)
ik_forecast_eval <- function(actual,
                             forecast,
                             test = c("bias", "efficiency", "dm"),
                             forecast2 = NULL,
                             horizon = 1L,
                             alternative = c("two.sided", "less", "greater"),
                             vcov = NULL) {
  test <- match.arg(test)
  alternative <- match.arg(alternative)
  validate_numeric_vector(actual, "actual")
  validate_numeric_vector(forecast, "forecast")

  if (length(actual) != length(forecast)) {
    cli_abort("{.arg actual} and {.arg forecast} must have the same length.")
  }

  if (test == "dm") {
    if (is.null(forecast2)) {
      cli_abort("{.arg forecast2} is required for the Diebold-Mariano test.")
    }
    validate_numeric_vector(forecast2, "forecast2")
    if (length(forecast2) != length(actual)) {
      cli_abort("{.arg forecast2} must have the same length as {.arg actual}.")
    }
  }

  if (!is.numeric(horizon) || length(horizon) != 1L || is.na(horizon) ||
      horizon < 1 || horizon != round(horizon)) {
    cli_abort("{.arg horizon} must be a single positive integer.")
  }
  horizon <- as.integer(horizon)
  if (horizon >= length(actual)) {
    cli_abort("{.arg horizon} must be less than the number of observations ({length(actual)}).")
  }
  if (!is.null(vcov) && !is.function(vcov)) {
    cli_abort("{.arg vcov} must be a function or {.code NULL}.")
  }

  result <- switch(test,
    bias = .test_bias(actual, forecast, horizon, vcov),
    efficiency = .test_efficiency(actual, forecast, horizon, vcov),
    dm = .test_dm(actual, forecast, forecast2, horizon, alternative)
  )

  structure(result, class = "ik_forecast_eval")
}

#' Coefficient covariance for forecast-evaluation regressions
#'
#' Under the null of an optimal h-step forecast, the errors follow an
#' MA(h - 1), so the scores are autocorrelated up to lag h - 1. With
#' h = 1 the classical OLS covariance is used. With h > 1 the default is
#' the equal-weight (Hansen-Hodrick) estimator truncated at lag h - 1,
#' which is consistent under that null; if it is not positive definite
#' the function warns and falls back to Bartlett (Newey-West) weights
#' at the same lag. A user-supplied function takes precedence.
#' @noRd
.fe_vcov <- function(fit, horizon, vcov_fun = NULL) {
  if (!is.null(vcov_fun)) {
    V <- as.matrix(vcov_fun(fit))
    return(list(V = V, label = "user-supplied"))
  }
  if (horizon <= 1L) {
    return(list(V = stats::vcov(fit), label = "OLS"))
  }
  X <- model.matrix(fit)
  e <- residuals(fit)
  n <- nrow(X)
  L <- horizon - 1L
  scores <- X * e
  gammas <- lapply(seq_len(L), function(j) {
    crossprod(scores[(j + 1):n, , drop = FALSE],
              scores[1:(n - j), , drop = FALSE])
  })
  meat <- function(w) {
    S <- crossprod(scores)
    for (j in seq_len(L)) S <- S + w[j] * (gammas[[j]] + t(gammas[[j]]))
    S
  }
  bread <- solve(crossprod(X))
  V <- bread %*% meat(rep(1, L)) %*% bread
  label <- sprintf("Hansen-Hodrick HAC (lag %d)", L)
  if (any(eigen(V, symmetric = TRUE, only.values = TRUE)$values <= 0)) {
    cli_warn(c(
      "Equal-weight HAC covariance is not positive definite.",
      "i" = "Falling back to Bartlett (Newey-West) weights at lag {L}."
    ))
    V <- bread %*% meat(1 - seq_len(L) / (L + 1)) %*% bread
    label <- sprintf("Newey-West HAC (lag %d)", L)
  }
  dimnames(V) <- list(colnames(X), colnames(X))
  list(V = V, label = label)
}

#' Mincer-Zarnowitz bias test: actual ~ alpha + beta * forecast
#' H0: alpha = 0 and beta = 1
#' @noRd
.test_bias <- function(actual, forecast, horizon = 1L, vcov_fun = NULL) {
  fit <- lm(actual ~ forecast)
  coefs <- coef(fit)
  if (anyNA(coefs)) {
    cli_abort("{.arg forecast} is constant, so the bias test is undefined.")
  }
  vc <- .fe_vcov(fit, horizon, vcov_fun)

  alpha <- unname(coefs[1])
  beta <- unname(coefs[2])

  # Wald test of H0: alpha = 0, beta = 1, reported as F = W / 2
  diff_vec <- coefs - c(0, 1)
  wald_stat <- as.numeric(t(diff_vec) %*% solve(vc$V) %*% diff_vec) / 2
  p_val <- pf(wald_stat, df1 = 2, df2 = fit$df.residual, lower.tail = FALSE)

  conclusion <- if (p_val < 0.05) {
    "Reject H0: forecasts appear biased (alpha != 0 or beta != 1)."
  } else {
    "Cannot reject H0: no evidence of forecast bias."
  }

  list(
    test = "Mincer-Zarnowitz Bias Test",
    statistic = wald_stat,
    p_value = p_val,
    coefficients = c(alpha = alpha, beta = beta),
    vcov_type = vc$label,
    horizon = horizon,
    conclusion = conclusion
  )
}

#' Nordhaus efficiency test: e_t ~ gamma * e_{t-h}
#' H0: gamma = 0 (errors are unpredictable from those known when the
#' forecast was made). For h = 1 this is the lag-1 autocorrelation
#' test; for h > 1 errors h - 1 apart are legitimately correlated, so
#' the regressor is e_{t-h}.
#' @noRd
.test_efficiency <- function(actual, forecast, horizon = 1L,
                             vcov_fun = NULL) {
  errors <- actual - forecast
  n <- length(errors)

  if (n < horizon + 3L) {
    cli_abort("Need at least {horizon + 3} observations for the efficiency test at horizon {horizon}.")
  }

  e_t <- errors[(horizon + 1):n]
  e_lag <- errors[1:(n - horizon)]

  fit <- lm(e_t ~ e_lag)
  if (anyNA(coef(fit))) {
    cli_abort("Forecast errors are constant, so the efficiency test is undefined.")
  }
  vc <- .fe_vcov(fit, horizon, vcov_fun)
  gamma <- unname(coef(fit)[2])
  t_stat <- gamma / sqrt(vc$V[2, 2])
  p_val <- 2 * pt(-abs(t_stat), df = fit$df.residual)

  conclusion <- if (p_val < 0.05) {
    "Reject H0: forecast errors are predictable from past errors (inefficient forecasts)."
  } else {
    "Cannot reject H0: no evidence of forecast inefficiency."
  }

  list(
    test = "Nordhaus Efficiency Test",
    statistic = t_stat,
    p_value = p_val,
    coefficients = c(gamma = gamma),
    vcov_type = vc$label,
    horizon = horizon,
    conclusion = conclusion
  )
}

#' Diebold-Mariano test with the Harvey-Leybourne-Newbold correction
#'
#' Equal-weight long-run variance over the first h - 1 autocovariances,
#' as in Diebold and Mariano (1995), so the statistic matches
#' forecast::dm.test(). Falls back to Bartlett weights, with a warning,
#' if that variance is non-positive.
#' @noRd
.test_dm <- function(actual, forecast1, forecast2, horizon, alternative) {
  e1 <- actual - forecast1
  e2 <- actual - forecast2
  n <- length(e1)
  h <- as.integer(horizon)

  # Loss differential (squared error loss)
  d <- e1^2 - e2^2
  d_bar <- mean(d)

  gamma <- vapply(0:(h - 1L), function(k) {
    sum((d[(k + 1):n] - d_bar) * (d[1:(n - k)] - d_bar)) / n
  }, numeric(1))
  lrv <- function(w) (gamma[1] + 2 * sum(w * gamma[-1])) / n

  varestimator <- "acf"
  V_d <- if (h > 1L) lrv(rep(1, h - 1L)) else gamma[1] / n
  if (h > 1L && V_d <= 0) {
    cli_warn(c(
      "Equal-weight long-run variance is non-positive.",
      "i" = "Falling back to Bartlett weights."
    ))
    varestimator <- "bartlett"
    V_d <- lrv(1 - seq_len(h - 1L) / h)
  }

  if (!is.finite(V_d) || V_d < 1e-30) {
    cli_abort("Loss differentials are constant; DM test is undefined.")
  }

  # Harvey-Leybourne-Newbold (1997) small-sample correction, t(n - 1)
  hln <- sqrt((n + 1 - 2 * h + h * (h - 1) / n) / n)
  dm_stat <- d_bar / sqrt(V_d) * hln

  p_val <- switch(alternative,
    two.sided = 2 * pt(-abs(dm_stat), df = n - 1),
    less = pt(dm_stat, df = n - 1),
    greater = pt(dm_stat, df = n - 1, lower.tail = FALSE)
  )

  conclusion <- if (p_val < 0.05) {
    if (d_bar < 0) {
      "Forecast 1 is significantly more accurate than Forecast 2."
    } else {
      "Forecast 2 is significantly more accurate than Forecast 1."
    }
  } else {
    "No significant difference in predictive accuracy between the two forecasts."
  }

  list(
    test = "Diebold-Mariano Test",
    statistic = dm_stat,
    p_value = p_val,
    coefficients = c(mean_loss_diff = d_bar),
    vcov_type = if (varestimator == "acf") {
      sprintf("equal-weight long-run variance (lag %d)", h - 1L)
    } else {
      sprintf("Bartlett long-run variance (lag %d)", h - 1L)
    },
    horizon = h,
    conclusion = conclusion
  )
}

#' @export
print.ik_forecast_eval <- function(x, ...) {
  cli_h1("Forecast Evaluation")

  cli_bullets(c(
    "*" = "Test: {x$test}",
    "*" = "Test statistic: {round(x$statistic, 4)}",
    "*" = "p-value: {round(x$p_value, 4)}",
    "*" = "{x$conclusion}"
  ))
  if (isTRUE(x$horizon > 1L) || identical(x$vcov_type, "user-supplied")) {
    cli_bullets(c("*" = "Horizon {x$horizon}; variance: {x$vcov_type}"))
  }

  if (!is.null(x$coefficients)) {
    coef_str <- paste(
      names(x$coefficients), "=", round(x$coefficients, 4),
      collapse = ", "
    )
    cli_bullets(c("*" = "Coefficients: {coef_str}"))
  }

  invisible(x)
}
