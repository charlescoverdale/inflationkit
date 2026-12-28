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
#' no lagged inflation, set `lags = 0`. Its residuals are usually
#' autocorrelated, which makes ordinary standard errors too small:
#' `robust_se = "HAC"` reduces that but does not remove it. A hybrid curve needs
#' at least one lag.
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
#'   errors (MacKinnon and White, 1985). If `"HAC"`, compute heteroskedasticity
#'   and autocorrelation consistent standard errors with Bartlett weights (Newey
#'   and West, 1987) and the fixed lag `floor(4 * (n / 100)^(2 / 9))`. The lag
#'   depends on the sample size only: use `sandwich::NeweyWest()` for one chosen
#'   from the data. Upper or lower case; any other value is an error. Default
#'   `FALSE`.
#'
#' @return An S3 object of class `"ik_phillips"` with elements:
#' \describe{
#'   \item{coefficients}{Named numeric vector of estimated coefficients.}
#'   \item{std_errors}{Named numeric vector of standard errors.}
#'   \item{p_values}{Named numeric vector of p-values.}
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
#' MacKinnon, J. G. and White, H. (1985). "Some Heteroskedasticity-Consistent
#' Covariance Matrix Estimators with Improved Finite Sample Properties."
#' Journal of Econometrics, 29(3), 305-325.
#' \doi{10.1016/0304-4076(85)90158-7}
#'
#' Newey, W. K. and West, K. D. (1987). "A Simple, Positive Semi-Definite,
#' Heteroskedasticity and Autocorrelation Consistent Covariance Matrix."
#' Econometrica, 55(3), 703-708. \doi{10.2307/1913610}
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
  if (identical(robust_se, "HC1")) {
    se <- .hc1_se(fit)
    coefs <- coef(fit)
    t_stats <- coefs / se
    p_vals <- 2 * pt(abs(t_stats), df = fit$df.residual, lower.tail = FALSE)
  } else if (identical(robust_se, "HAC")) {
    se <- .hac_se(fit)
    coefs <- coef(fit)
    t_stats <- coefs / se
    p_vals <- 2 * pt(abs(t_stats), df = fit$df.residual, lower.tail = FALSE)
  } else {
    se <- summ$coefficients[, 2]
    p_vals <- summ$coefficients[, 4]
  }

  coefs <- coef(fit)
  slope_est <- unname(coefs["slack"])

  structure(
    list(
      coefficients = coefs,
      std_errors = se,
      p_values = p_vals,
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

#' Newey-West HAC standard errors (no external dependency)
#'
#' Bartlett kernel (Newey and West, 1987) with a fixed lag,
#' floor(4 * (n / 100)^(2/9)). In Newey and West (1994) that is only the first
#' step towards a bandwidth chosen from the data, which is not done here.
#' @noRd
.hac_se <- function(fit) {
  X <- model.matrix(fit)
  e <- residuals(fit)
  n <- length(e)
  k <- ncol(X)

  L <- floor(4 * (n / 100)^(2 / 9))

  # Compute S = sum of weighted autocovariance matrices (Bartlett kernel)
  # Gamma_0
  S <- crossprod(X * e)

  for (j in seq_len(L)) {
    w_j <- 1 - j / (L + 1)  # Bartlett kernel weight
    # Gamma_j = sum_{t=j+1}^{n} (e_t * x_t) (e_{t-j} * x_{t-j})'
    Gamma_j <- crossprod(X[(j + 1):n, , drop = FALSE] * e[(j + 1):n],
                         X[1:(n - j), , drop = FALSE] * e[1:(n - j)])
    S <- S + w_j * (Gamma_j + t(Gamma_j))
  }

  bread <- solve(crossprod(X))
  V <- bread %*% S %*% bread
  se <- sqrt(diag(V))
  names(se) <- names(coef(fit))
  se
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
