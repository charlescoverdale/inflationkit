#' Evaluate inflation forecasts
#'
#' Runs one of three forecast evaluation tests. The bias test (Mincer and
#' Zarnowitz, 1969) regresses the outcome on the forecast and checks whether the
#' intercept is 0 and the slope is 1. The efficiency test checks whether
#' forecast errors can be predicted from errors already known when the forecast
#' was made. The Diebold-Mariano test compares the accuracy of two forecasts.
#'
#' @details
#' The bias test is a joint one. It can reject because forecasts are too high or
#' too low on average, or because they move too much or too little.
#'
#' The efficiency test regresses \eqn{e_t} on \eqn{e_{t-h}}. It is not the test
#' of Nordhaus (1987), which asks whether successive revisions to the forecast
#' of one event are related, and needs several forecasts of each event.
#'
#' Errors from optimal `horizon`-step forecasts are correlated up to
#' `horizon - 1` periods apart, so ordinary standard errors are too small when
#' `horizon > 1`. The bias and efficiency tests then use the equal-weighted
#' cosine test of Lazarus, Lewis, Stock and Watson (2018), with
#' `floor(0.4 * n^(2/3))` cosine terms (at least 2) and *F* critical values that
#' allow for the noise in the estimated variance.
#'
#' It still rejects good forecasts too often when they are long-range, the
#' series is persistent and the sample is short. In simulations with an optimal
#' forecast of an AR(1) and 100 observations, the bias test at a nominal 5%
#' rejected 7% of the time (coefficient 0.5) to 13% (0.9) with `horizon = 4`,
#' and 7% to 17% with `horizon = 12`. Treat a rejection with a long horizon and
#' a short sample as weak evidence.
#'
#' The Diebold-Mariano test uses the equal-weight long-run variance of the
#' original paper with the Harvey, Leybourne and Newbold (1997) correction and
#' *t*(n - 1) p-values. It matches `forecast::dm.test()` when that variance is
#' positive. When it is not, this function uses Bartlett weights, with a
#' warning. With `horizon = 12` and 100 observations it rejected equally
#' accurate forecasts 10% of the time at a nominal 5%. It assumes non-nested
#' models; for nested models see Clark and West (2007).
#'
#' @param actual Numeric vector. Realised inflation values.
#' @param forecast Numeric vector. Forecast values, same length as `actual`.
#' @param test Character. One of `"bias"`, `"efficiency"`, or `"dm"`.
#' @param forecast2 Numeric vector or `NULL`. Second forecast series (required
#'   for `"dm"` test), same length as `actual`.
#' @param horizon Integer. Forecast horizon `h`, in periods of the data: 12 for
#'   year-ahead forecasts made every month. Default `1`.
#' @param alternative Character. Alternative hypothesis for the DM test:
#'   `"two.sided"`, `"less"` (the first forecast is more accurate) or
#'   `"greater"` (the second is).
#' @param vcov Optional function taking the fitted `lm` object and returning
#'   a coefficient covariance matrix, used by the bias and efficiency tests
#'   in place of the default (for example `sandwich::NeweyWest`), with
#'   ordinary *F* and *t* critical values. Not used by the DM test.
#'
#' @return An S3 object of class `"ik_forecast_eval"` with elements:
#' \describe{
#'   \item{test}{Character. The test performed.}
#'   \item{statistic}{Numeric. The test statistic: *F* for the bias test, *t*
#'     for the other two.}
#'   \item{df}{Numeric. Its degrees of freedom.}
#'   \item{p_value}{Numeric. The p-value.}
#'   \item{coefficients}{Named numeric vector (for bias and efficiency tests).}
#'   \item{vcov_type}{Character. The covariance (or, for the DM test,
#'     long-run variance) estimator used.}
#'   \item{horizon}{Integer. The forecast horizon.}
#'   \item{conclusion}{Character. A plain-language summary of the result.}
#' }
#'
#' @references
#' Clark, T. E. and West, K. D. (2007). "Approximately Normal Tests for
#' Equal Predictive Accuracy in Nested Models." Journal of Econometrics,
#' 138(1), 291-311. \doi{10.1016/j.jeconom.2006.05.023}
#'
#' Diebold, F. X. and Mariano, R. S. (1995). "Comparing Predictive Accuracy."
#' Journal of Business and Economic Statistics, 13(3), 253-263.
#' \doi{10.1080/07350015.1995.10524599}
#'
#' Harvey, D., Leybourne, S. and Newbold, P. (1997). "Testing the Equality
#' of Prediction Mean Squared Errors." International Journal of
#' Forecasting, 13(2), 281-291. \doi{10.1016/S0169-2070(96)00719-4}
#'
#' Lazarus, E., Lewis, D. J., Stock, J. H. and Watson, M. W. (2018). "HAR
#' Inference: Recommendations for Practice." Journal of Business and Economic
#' Statistics, 36(4), 541-559. \doi{10.1080/07350015.2018.1506926}
#'
#' Mincer, J. A. and Zarnowitz, V. (1969). "The Evaluation of Economic
#' Forecasts." In J. A. Mincer (ed.), Economic Forecasts and Expectations:
#' Analysis of Forecasting Behavior and Performance, NBER, 3-46.
#' <https://www.nber.org/books-and-chapters/economic-forecasts-and-expectations-analysis-forecasting-behavior-and-performance/evaluation-economic-forecasts>
#'
#' Nordhaus, W. D. (1987). "Forecasting Efficiency: Concepts and
#' Applications." The Review of Economics and Statistics, 69(4), 667-674.
#' \doi{10.2307/1935962}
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

  if (!is.null(vcov) && test == "dm") {
    cli_warn("{.arg vcov} is not used by the Diebold-Mariano test, so it is ignored.")
  }
  if (alternative != "two.sided" && test != "dm") {
    cli_warn("{.arg alternative} is only used by the Diebold-Mariano test, so it is ignored.")
  }
  if (test != "dm") {
    if (length(actual) < horizon + 4L) {
      cli_abort(
        "Need at least {horizon + 4} observations for this test at horizon {horizon}, not {length(actual)}."
      )
    }
    if (max(abs(actual - forecast)) <= 1e-12 * max(abs(actual))) {
      cli_abort("Every forecast is exact, so the test is undefined.")
    }
  }

  result <- switch(test,
    bias = .test_bias(actual, forecast, horizon, vcov),
    efficiency = .test_efficiency(actual, forecast, horizon, vcov),
    dm = .test_dm(actual, forecast, forecast2, horizon, alternative)
  )

  structure(result, class = "ik_forecast_eval")
}

#' Wald test of linear restrictions on a forecast-evaluation regression
#'
#' With h = 1, or a covariance function from the user, the usual F test. With
#' h > 1 the errors of an optimal forecast follow an MA(h - 1), and the
#' long-run variance comes from nu projections of the scores onto cosines. For q
#' restrictions F * (nu - q + 1) / nu is then compared with F(q, nu - q + 1)
#' (Lazarus, Lewis, Stock and Watson, 2018, equations 4, 10 and 14).
#'
#' @param fit An `lm` fit.
#' @param which Coefficients to test.
#' @param value Their values under the null.
#' @return List: statistic (F), df (two numbers), p_value, label.
#' @noRd
.fe_wald <- function(fit, which, value, horizon, vcov_fun = NULL) {
  q <- length(which)
  if (!is.null(vcov_fun)) {
    V <- as.matrix(vcov_fun(fit))
    scale <- 1
    df2 <- fit$df.residual
    label <- "user-supplied"
  } else if (horizon <= 1L) {
    V <- stats::vcov(fit)
    scale <- 1
    df2 <- fit$df.residual
    label <- "OLS"
  } else {
    X <- model.matrix(fit)
    n <- nrow(X)
    nu <- max(2, floor(0.4 * n^(2 / 3)))
    cosines <- sqrt(2 / n) *
      cos(pi * outer((seq_len(n) - 0.5) / n, seq_len(nu)))
    omega <- crossprod(crossprod(cosines, X * residuals(fit))) / nu
    bread <- solve(crossprod(X))
    V <- n * bread %*% omega %*% bread
    df2 <- nu - q + 1
    scale <- df2 / nu
    label <- sprintf("equal-weighted cosine (%d terms)", nu)
  }
  gap <- coef(fit)[which] - value
  stat <- as.numeric(t(gap) %*% solve(V[which, which, drop = FALSE], gap)) / q
  stat <- stat * scale
  list(
    statistic = stat,
    df = c(q, df2),
    p_value = pf(stat, q, df2, lower.tail = FALSE),
    label = label
  )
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
  # H0: alpha = 0 and beta = 1
  wald <- .fe_wald(fit, 1:2, c(0, 1), horizon, vcov_fun)

  conclusion <- if (wald$p_value < 0.05) {
    "Reject H0 (alpha = 0 and beta = 1): the forecasts are off on average, or move too much or too little."
  } else {
    "Cannot reject H0 (alpha = 0 and beta = 1)."
  }

  list(
    test = "Mincer-Zarnowitz Bias Test",
    statistic = wald$statistic,
    df = wald$df,
    p_value = wald$p_value,
    coefficients = c(alpha = unname(coefs[1]), beta = unname(coefs[2])),
    vcov_type = wald$label,
    horizon = horizon,
    conclusion = conclusion
  )
}

#' Efficiency test: e_t ~ gamma * e_{t-h}
#' H0: gamma = 0 (errors are unpredictable from those known when the
#' forecast was made). For h = 1 this is the lag-1 autocorrelation
#' test; for h > 1 errors h - 1 apart are legitimately correlated, so
#' the regressor is e_{t-h}.
#' @noRd
.test_efficiency <- function(actual, forecast, horizon = 1L,
                             vcov_fun = NULL) {
  errors <- actual - forecast
  n <- length(errors)

  e_t <- errors[(horizon + 1):n]
  e_lag <- errors[1:(n - horizon)]

  fit <- lm(e_t ~ e_lag)
  if (anyNA(coef(fit))) {
    cli_abort("Forecast errors are constant, so the efficiency test is undefined.")
  }
  wald <- .fe_wald(fit, 2L, 0, horizon, vcov_fun)
  gamma <- unname(coef(fit)[2])
  # One restriction, so the t statistic is the signed root of F
  t_stat <- sign(gamma) * sqrt(wald$statistic)
  p_val <- wald$p_value

  conclusion <- if (p_val < 0.05) {
    "Reject H0: forecast errors are predictable from past errors (inefficient forecasts)."
  } else {
    "Cannot reject H0: no evidence of forecast inefficiency."
  }

  list(
    test = "Efficiency Test (lagged errors)",
    statistic = t_stat,
    df = wald$df[2],
    p_value = p_val,
    coefficients = c(gamma = gamma),
    vcov_type = wald$label,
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
    df = n - 1,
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

  stat_label <- if (length(x$df) == 2L) {
    sprintf("F(%g, %g)", x$df[1], x$df[2])
  } else {
    sprintf("t(%g)", x$df)
  }
  cli_bullets(c(
    "*" = "Test: {x$test}",
    "*" = "Test statistic: {stat_label} = {round(x$statistic, 4)}",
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
