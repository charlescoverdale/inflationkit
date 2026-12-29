#' Estimate a Phillips curve
#'
#' Fits a Phillips curve relating inflation to an economic slack measure
#' (output gap or unemployment rate). Supports traditional, expectations-
#' augmented, and hybrid specifications.
#'
#' Every type regresses inflation on slack and `lags` lags of inflation;
#' `"expectations_augmented"` and `"hybrid"` add expectations. With the same
#' number of lags those two are therefore the same regression. For the
#' expectations-augmented curve of Friedman (1968) and Phelps (1967), which has
#' no lagged inflation, set `lags = 0`. A hybrid curve needs at least one lag.
#'
#' @section Which standard errors:
#' With lags of inflation in the equation, little correlation is left in the
#' residuals and ordinary standard errors usually do well. With `lags = 0` the residuals
#' are usually correlated, ordinary standard errors are far too small, and
#' `"HAC"` is the better choice. None is exact in a short sample. In simulations
#' where slack has no effect and both series are persistent (autoregressive
#' coefficients of 0.7 for inflation and 0.9 for slack), a test at a nominal 5%
#' found an effect this often:
#'
#' | Quarters | Lags | Ordinary | `"HC1"` | `"HAC"` |
#' |---:|---:|---:|---:|---:|
#' | 40 | 4 | 9% | 11% | 10% |
#' | 80 | 4 | 7% | 9% | 8% |
#' | 240 | 4 | 5% | 6% | 6% |
#' | 40 | 0 | 30% | 34% | 13% |
#' | 80 | 0 | 33% | 35% | 11% |
#' | 240 | 0 | 35% | 36% | 9% |
#'
#' The more persistent the two series, the higher the rates. With coefficients of
#' 0.95 and 0.97, and 80 quarters, they were about 13% with four lags. With
#' `lags = 0` they were 24% for `"HAC"` and over 60% for the other two. If the errors are
#' larger when slack is far from normal, ordinary standard errors go wrong with
#' lags too (over 20% in the same simulations), and `"HC1"` or `"HAC"` is
#' better. Treat a p-value just below 0.05 as weak evidence.
#'
#' The line drawn by `plot()` has the reported slope, with the other terms held
#' at their means.
#'
#' The first `lags` observations only supply lags, so the sample must have at
#' least `2 * lags + 3` observations, or `2 * lags + 4` with expectations.
#' Estimates near that limit mean very little.
#'
#' @param inflation Numeric vector. Inflation rate series.
#' @param slack Numeric vector. Slack measure (output gap or unemployment rate),
#'   same length as `inflation`.
#' @param expectations Numeric vector or `NULL`. Inflation expectations series,
#'   required for `"expectations_augmented"` and `"hybrid"` types. Must be the
#'   same length as `inflation`.
#' @param type Character. Phillips curve specification: `"traditional"`,
#'   `"expectations_augmented"`, or `"hybrid"`.
#' @param lags Integer. Number of lagged inflation terms to include. Default
#'   `4`. `0` leaves them out, and is not allowed for `"hybrid"`.
#' @param robust_se Logical or character. If `FALSE`, use OLS standard errors.
#'   If `TRUE` or `"HC1"`, compute HC1 heteroskedasticity-robust standard
#'   errors (MacKinnon and White, 1985). If `"HAC"`, compute standard errors
#'   that also allow for correlation over time, with the equal-weighted cosine
#'   estimator of Lazarus, Lewis, Stock and Watson (2018): `floor(0.4 *
#'   n^(2/3))` cosine terms (at least 2), and p-values from the *t*
#'   distribution with that many degrees of freedom. They are multiplied by
#'   `sqrt(n / (n - k))`, as in HC1, for the `k` coefficients. Upper or lower
#'   case; any other value is an error. Default `FALSE`.
#'
#' @return An S3 object of class `"ik_phillips"` with elements:
#' \describe{
#'   \item{coefficients}{Named numeric vector of estimated coefficients.}
#'   \item{std_errors}{Named numeric vector of standard errors.}
#'   \item{p_values}{Named numeric vector of p-values.}
#'   \item{df}{Numeric. Degrees of freedom of the *t* distribution behind the
#'     p-values. A 95% interval is the estimate plus or minus
#'     `qt(0.975, df)` standard errors.}
#'   \item{r_squared}{Numeric. R-squared of the regression.}
#'   \item{type}{Character. The Phillips curve type.}
#'   \item{slope_estimate}{Numeric. The estimated slope on the slack variable.}
#'   \item{n_obs}{Integer. Number of observations used.}
#'   \item{residuals}{Numeric vector. Regression residuals.}
#' }
#'
#' @references
#' Friedman, M. (1968). "The Role of Monetary Policy." American Economic
#' Review, 58(1), 1-17.
#'
#' Lazarus, E., Lewis, D. J., Stock, J. H. and Watson, M. W. (2018). "HAR
#' Inference: Recommendations for Practice." Journal of Business and Economic
#' Statistics, 36(4), 541-559. \doi{10.1080/07350015.2018.1506926}
#'
#' MacKinnon, J. G. and White, H. (1985). "Some Heteroskedasticity-Consistent
#' Covariance Matrix Estimators with Improved Finite Sample Properties."
#' Journal of Econometrics, 29(3), 305-325.
#' \doi{10.1016/0304-4076(85)90158-7}
#'
#' Phelps, E. S. (1967). "Phillips Curves, Expectations of Inflation and
#' Optimal Unemployment over Time." Economica, 34(135), 254-281.
#' \doi{10.2307/2552025}
#'
#' @export
#' @examples
#' data <- ik_sample_data("headline")
#' pc <- ik_phillips(data$inflation, data$unemployment, type = "traditional")
#' print(pc)
#' plot(pc)
ik_phillips <- function(inflation,
                        slack,
                        expectations = NULL,
                        type = c("traditional", "expectations_augmented",
                                 "hybrid"),
                        lags = 4L,
                        robust_se = FALSE) {
  type <- match.arg(type)
  robust_se <- .match_robust_se(robust_se)
  validate_numeric_vector(inflation, "inflation")
  validate_numeric_vector(slack, "slack")

  if (length(inflation) != length(slack)) {
    cli_abort("{.arg inflation} and {.arg slack} must have the same length.")
  }

  if (type %in% c("expectations_augmented", "hybrid")) {
    if (is.null(expectations)) {
      cli_abort(
        "{.arg expectations} is required for type {.val {type}}."
      )
    }
    validate_numeric_vector(expectations, "expectations")
    if (length(expectations) != length(inflation)) {
      cli_abort(
        "{.arg expectations} must have the same length as {.arg inflation}."
      )
    }
  }

  if (identical(as.numeric(lags), 0)) {
    if (type == "hybrid") {
      cli_abort("{.arg lags} must be at least 1 for type {.val hybrid}.")
    }
  } else {
    validate_positive_integer(lags, "lags")
  }
  n <- length(inflation)

  # Intercept, slack, lags and any expectations, on n - lags rows
  k <- 2L + lags + (type != "traditional")
  if (n - lags <= k) {
    cli_abort(
      "Series too short for {lags} lag{?s}. Need at least {lags + k + 1} observations, not {n}."
    )
  }

  # Build design matrix
  # Effective sample starts at lags + 1
  start <- lags + 1L
  y <- inflation[start:n]

  # Lagged inflation
  lag_mat <- matrix(NA_real_, nrow = length(y), ncol = lags)
  for (j in seq_len(lags)) {
    lag_mat[, j] <- inflation[(start - j):(n - j)]
  }
  colnames(lag_mat) <- sprintf("inflation_lag%d", seq_len(lags))

  # Slack (contemporaneous)
  slack_vec <- slack[start:n]

  # Build formula data
  reg_data <- data.frame(y = y, slack = slack_vec, lag_mat)

  formula_str <- "y ~ slack"
  for (j in seq_len(lags)) {
    formula_str <- paste0(formula_str, " + inflation_lag", j)
  }

  if (type %in% c("expectations_augmented", "hybrid")) {
    reg_data$expectations <- expectations[start:n]
    formula_str <- paste0(formula_str, " + expectations")
  }

  fit <- lm(as.formula(formula_str), data = reg_data)
  if (anyNA(coef(fit))) {
    cli_abort(
      "{.field {names(coef(fit))[is.na(coef(fit))]}} does not vary, or is an exact combination of the other terms, so the curve cannot be estimated."
    )
  }
  summ <- summary(fit)

  # Standard errors
  coefs <- coef(fit)
  df <- fit$df.residual
  if (identical(robust_se, "HC1")) {
    se <- .hc1_se(fit)
  } else if (identical(robust_se, "HAC")) {
    ewc <- .ewc_vcov(fit)
    # Residuals are smaller than errors, so scale up as HC1 does. Lazarus and
    # others leave this out; with 36 observations and 6 coefficients it takes
    # false positives from 12% to 10%
    se <- sqrt(diag(ewc$vcov) * length(y) / df)
    df <- ewc$nu
  } else {
    se <- summ$coefficients[, 2]
  }
  p_vals <- 2 * pt(-abs(coefs / se), df = df)

  slope_est <- unname(coefs["slack"])

  structure(
    list(
      coefficients = coefs,
      std_errors = se,
      p_values = p_vals,
      df = df,
      r_squared = summ$r.squared,
      type = type,
      slope_estimate = slope_est,
      n_obs = length(y),
      residuals = unname(residuals(fit)),
      .slack = slack_vec,
      .inflation = y
    ),
    class = "ik_phillips"
  )
}

#' Turn the robust_se argument into FALSE, "HC1" or "HAC"
#' @noRd
.match_robust_se <- function(robust_se) {
  if (isFALSE(robust_se)) return(FALSE)
  # TRUE has always meant HC1
  if (isTRUE(robust_se)) return("HC1")
  if (is.character(robust_se) && length(robust_se) == 1L &&
      toupper(robust_se) %in% c("HC1", "HAC")) {
    return(toupper(robust_se))
  }
  # An unknown name must not fall back to OLS standard errors
  cli_abort(
    "{.arg robust_se} must be {.code TRUE}, {.code FALSE}, {.val HC1} or {.val HAC}, not {.val {robust_se}}."
  )
}

#' HC1 robust standard errors (no external dependency)
#' @noRd
.hc1_se <- function(fit) {
  X <- model.matrix(fit)
  e <- residuals(fit)
  n <- length(e)
  k <- ncol(X)

  # HC1 adjustment factor
  hc1_factor <- n / (n - k)

  # Meat: X' diag(e^2) X
  meat <- crossprod(X, X * (e^2))
  bread <- solve(crossprod(X))

  V <- hc1_factor * bread %*% meat %*% bread
  se <- sqrt(diag(V))
  names(se) <- names(coef(fit))
  se
}

#' Covariance of the coefficients when errors may be correlated over time
#'
#' The equal-weighted cosine estimator of Lazarus, Lewis, Stock and Watson
#' (2018, equation 10). With scores z_t = x_t e_t and nu projections
#'   L_j = sqrt(2 / n) * sum_t z_t cos(pi j (t - 1/2) / n),   j = 1, ..., nu,
#' the long-run variance of z is Omega = sum_j L_j L_j' / nu, and the
#' covariance of the coefficients is n (X'X)^-1 Omega (X'X)^-1. For small j the
#' L_j are nearly independent with variance Omega, so one coefficient over its
#' standard error is t with nu degrees of freedom. nu = 0.4 n^(2/3) is their
#' recommendation (their equation 4, rounded down).
#' @param fit An `lm` fit.
#' @return List: vcov, nu.
#' @noRd
.ewc_vcov <- function(fit) {
  X <- model.matrix(fit)
  n <- nrow(X)
  nu <- max(2, floor(0.4 * n^(2 / 3)))
  cosines <- sqrt(2 / n) *
    cos(pi * outer((seq_len(n) - 0.5) / n, seq_len(nu)))
  omega <- crossprod(crossprod(cosines, X * residuals(fit))) / nu
  bread <- solve(crossprod(X))
  list(vcov = n * bread %*% omega %*% bread, nu = nu)
}

#' @export
print.ik_phillips <- function(x, ...) {
  cli_h1("Phillips Curve Estimation")

  type_label <- switch(x$type,
    traditional = "Traditional",
    expectations_augmented = "Expectations-Augmented",
    hybrid = "Hybrid"
  )

  slope_pval <- x$p_values["slack"]
  sig <- if (slope_pval < 0.01) "***" else if (slope_pval < 0.05) "**" else
    if (slope_pval < 0.1) "*" else ""

 cli_bullets(c(
    "*" = "Type: {type_label}",
    "*" = "Slope estimate: {round(x$slope_estimate, 4)} (p = {round(slope_pval, 4)}) {sig}",
    "*" = "R-squared: {round(x$r_squared, 4)}",
    "*" = "Observations: {x$n_obs}"
  ))
  invisible(x)
}

#' @export
plot.ik_phillips <- function(x, ...) {
  slack <- x$.slack
  inflation <- x$.inflation

  type_label <- switch(x$type,
    traditional = "Traditional",
    expectations_augmented = "Expectations-Augmented",
    hybrid = "Hybrid"
  )

  old_par <- par(mar = c(4, 4, 3, 1))
  on.exit(par(old_par))
  chart_frame(
    slack, inflation, list(...),
    xlab = "Slack", ylab = "Inflation",
    main = paste("Phillips Curve:", type_label)
  )
  points(slack, inflation, pch = 19, col = adjustcolor("#2166AC", 0.6),
         cex = 0.8)

  # The reported slope, not a two-variable fit. OLS passes through the means
  abline(
    a = mean(inflation) - x$slope_estimate * mean(slack),
    b = x$slope_estimate,
    col = "#B2182B",
    lwd = 2
  )

  invisible(x)
}
