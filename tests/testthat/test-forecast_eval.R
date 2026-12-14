# test-forecast_eval.R

test_that("ik_forecast_eval returns correct class", {
  actual <- rnorm(50, 2, 0.5)
  forecast <- actual + rnorm(50, 0, 0.2)
  result <- ik_forecast_eval(actual, forecast, test = "bias")
  expect_s3_class(result, "ik_forecast_eval")
})

test_that("bias test returns expected elements", {
  actual <- rnorm(50, 2, 0.5)
  forecast <- actual + rnorm(50, 0, 0.2)
  result <- ik_forecast_eval(actual, forecast, test = "bias")
  expect_true(all(c("test", "statistic", "p_value", "coefficients",
                     "conclusion") %in% names(result)))
})

test_that("bias test: near-perfect forecast has alpha near 0 and beta near 1", {
  set.seed(42)
  actual <- rnorm(200, 2, 0.5)
  forecast <- actual + rnorm(200, 0, 0.01)  # near-perfect forecast
  result <- ik_forecast_eval(actual, forecast, test = "bias")
  expect_equal(result$coefficients["alpha"], c(alpha = 0), tolerance = 0.1)
  expect_equal(result$coefficients["beta"], c(beta = 1), tolerance = 0.1)
})

test_that("bias test: biased forecast is detected", {
  set.seed(42)
  actual <- rnorm(100, 2, 0.5)
  forecast <- actual + 2 + rnorm(100, 0, 0.1)  # systematic bias
  result <- ik_forecast_eval(actual, forecast, test = "bias")
  # With large constant bias, should reject unbiasedness
  expect_true(result$p_value < 0.05)
})

test_that("efficiency test returns expected elements", {
  actual <- rnorm(50, 2, 0.5)
  forecast <- actual + rnorm(50, 0, 0.2)
  result <- ik_forecast_eval(actual, forecast, test = "efficiency")
  expect_true("gamma" %in% names(result$coefficients))
})

test_that("efficiency test: random errors should pass", {
  set.seed(42)
  actual <- rnorm(100, 2, 0.5)
  forecast <- actual + rnorm(100, 0, 0.2)  # iid errors
  result <- ik_forecast_eval(actual, forecast, test = "efficiency")
  # With iid errors, gamma should be near 0
  expect_equal(unname(result$coefficients["gamma"]), 0, tolerance = 0.3)
})

test_that("DM test requires forecast2", {
  actual <- rnorm(50, 2, 0.5)
  forecast <- actual + rnorm(50, 0, 0.2)
  expect_error(ik_forecast_eval(actual, forecast, test = "dm"))
})

test_that("DM test: identical forecasts give error (constant loss differentials)", {
  set.seed(42)
  actual <- rnorm(50, 2, 0.5)
  forecast1 <- actual + rnorm(50, 0, 0.2)
  forecast2 <- forecast1  # identical
  expect_error(
    ik_forecast_eval(actual, forecast1, test = "dm", forecast2 = forecast2),
    "constant"
  )
})

test_that("DM test: nearly identical forecasts give stat near 0", {
  set.seed(42)
  actual <- rnorm(100, 2, 0.5)
  forecast1 <- actual + rnorm(100, 0, 0.3)
  forecast2 <- forecast1 + rnorm(100, 0, 1e-6)  # nearly identical
  result <- ik_forecast_eval(actual, forecast1, test = "dm",
                             forecast2 = forecast2)
  expect_equal(result$statistic, 0, tolerance = 1)
})

test_that("DM test: better forecast is identified", {
  set.seed(42)
  actual <- rnorm(100, 2, 0.5)
  forecast1 <- actual + rnorm(100, 0, 0.1)  # more accurate
  forecast2 <- actual + rnorm(100, 0, 1.0)  # less accurate
  result <- ik_forecast_eval(actual, forecast1, test = "dm",
                             forecast2 = forecast2)
  # forecast1 has smaller errors, so mean loss diff should be negative
  expect_true(result$coefficients["mean_loss_diff"] < 0)
})

test_that("DM test: alternative hypothesis options work", {
  set.seed(42)
  actual <- rnorm(50, 2, 0.5)
  f1 <- actual + rnorm(50, 0, 0.2)
  f2 <- actual + rnorm(50, 0, 0.3)
  r1 <- ik_forecast_eval(actual, f1, test = "dm", forecast2 = f2,
                          alternative = "two.sided")
  r2 <- ik_forecast_eval(actual, f1, test = "dm", forecast2 = f2,
                          alternative = "less")
  r3 <- ik_forecast_eval(actual, f1, test = "dm", forecast2 = f2,
                          alternative = "greater")
  expect_true(is.numeric(r1$p_value))
  expect_true(is.numeric(r2$p_value))
  expect_true(is.numeric(r3$p_value))
})

test_that("ik_forecast_eval validates unequal lengths", {
  expect_error(ik_forecast_eval(1:10, 1:5, test = "bias"))
})

test_that("ik_forecast_eval validates non-numeric input", {
  expect_error(ik_forecast_eval("not numeric", 1:10, test = "bias"))
  expect_error(ik_forecast_eval(1:10, "not numeric", test = "bias"))
})

test_that("DM test validates forecast2 length", {
  expect_error(
    ik_forecast_eval(1:10, 1:10, test = "dm", forecast2 = 1:5)
  )
})

test_that("test name is stored in result", {
  actual <- rnorm(50, 2, 0.5)
  forecast <- actual + rnorm(50, 0, 0.2)
  r_bias <- ik_forecast_eval(actual, forecast, test = "bias")
  r_eff <- ik_forecast_eval(actual, forecast, test = "efficiency")
  expect_equal(r_bias$test, "Mincer-Zarnowitz Bias Test")
  expect_equal(r_eff$test, "Nordhaus Efficiency Test")
})

test_that("print.ik_forecast_eval runs without error", {
  actual <- rnorm(50, 2, 0.5)
  forecast <- actual + rnorm(50, 0, 0.2)
  result <- ik_forecast_eval(actual, forecast, test = "bias")
  expect_no_error(capture.output(print(result)))
})

test_that("print.ik_forecast_eval returns invisibly", {
  actual <- rnorm(50, 2, 0.5)
  forecast <- actual + rnorm(50, 0, 0.2)
  result <- ik_forecast_eval(actual, forecast, test = "bias")
  out <- capture.output(ret <- print(result))
  expect_identical(ret, result)
})

# ---- Horizon-aware inference (0.1.1.9000) ----
# Before 0.1.1.9000 the bias and efficiency tests ignored `horizon` and
# used OLS standard errors, and the DM test used Bartlett weights
# without the HLN correction, disagreeing with forecast::dm.test().

overlapping <- function(n = 120, h = 4, seed = 1) {
  set.seed(seed)
  f <- as.numeric(stats::arima.sim(list(ar = 0.8), n))
  a <- f + as.numeric(stats::arima.sim(list(ma = rep(1, h - 1)), n))
  list(actual = a, forecast = f)
}

hh_vcov <- function(fit, L) {
  X <- stats::model.matrix(fit)
  s <- X * stats::residuals(fit)
  n <- nrow(X)
  S <- crossprod(s)
  for (j in seq_len(L)) {
    G <- crossprod(s[(j + 1):n, , drop = FALSE], s[1:(n - j), , drop = FALSE])
    S <- S + G + t(G)
  }
  B <- solve(crossprod(X))
  B %*% S %*% B
}

test_that("DM test matches forecast::dm.test across horizons and alternatives", {
  skip_if_not_installed("forecast")
  set.seed(1)
  n <- 60
  a <- cumsum(rnorm(n))
  f1 <- a + as.numeric(stats::arima.sim(list(ma = c(0.8, 0.5)), n))
  f2 <- a + as.numeric(stats::arima.sim(list(ma = c(0.8, 0.5)), n, sd = 1.3))
  for (h in 1:4) {
    for (alt in c("two.sided", "less", "greater")) {
      ours <- ik_forecast_eval(a, f1, test = "dm", forecast2 = f2,
                               horizon = h, alternative = alt)
      ref <- forecast::dm.test(a - f1, a - f2, h = h, power = 2,
                               alternative = alt)
      expect_equal(ours$statistic, unname(ref$statistic), tolerance = 1e-10)
      expect_equal(ours$p_value, unname(ref$p.value), tolerance = 1e-10)
    }
  }
})

test_that("bias test at horizon 1 is the classical OLS F-test", {
  d <- overlapping(h = 2)
  res <- ik_forecast_eval(d$actual, d$forecast, test = "bias")
  unrestricted <- lm(d$actual ~ d$forecast)
  rss_u <- sum(residuals(unrestricted)^2)
  rss_r <- sum((d$actual - d$forecast)^2)
  f_ref <- ((rss_r - rss_u) / 2) / (rss_u / unrestricted$df.residual)
  expect_equal(res$statistic, f_ref, tolerance = 1e-10)
  expect_equal(res$vcov_type, "OLS")
})

test_that("bias test at horizon > 1 uses Hansen-Hodrick HAC at lag h - 1", {
  d <- overlapping(h = 4)
  res <- ik_forecast_eval(d$actual, d$forecast, test = "bias", horizon = 4)
  fit <- lm(d$actual ~ d$forecast)
  dv <- coef(fit) - c(0, 1)
  w <- drop(t(dv) %*% solve(hh_vcov(fit, 3)) %*% dv) / 2
  expect_equal(res$statistic, w, tolerance = 1e-10)
  expect_match(res$vcov_type, "Hansen-Hodrick")
  expect_equal(res$horizon, 4L)
})

test_that("efficiency test at horizon > 1 regresses e_t on e_{t-h}", {
  d <- overlapping(h = 4)
  res <- ik_forecast_eval(d$actual, d$forecast, test = "efficiency",
                          horizon = 4)
  e <- d$actual - d$forecast
  n <- length(e)
  fit <- lm(e[5:n] ~ e[1:(n - 4)])
  expect_equal(unname(res$coefficients["gamma"]), unname(coef(fit)[2]),
               tolerance = 1e-10)
  expect_equal(res$statistic, unname(coef(fit)[2] / sqrt(hh_vcov(fit, 3)[2, 2])),
               tolerance = 1e-10)
})

test_that("a user-supplied vcov function is used by the bias test", {
  d <- overlapping(h = 4)
  base <- ik_forecast_eval(d$actual, d$forecast, test = "bias")
  doubled <- ik_forecast_eval(d$actual, d$forecast, test = "bias",
                              vcov = function(fit) 2 * stats::vcov(fit))
  expect_equal(doubled$statistic, base$statistic / 2, tolerance = 1e-10)
  expect_equal(doubled$vcov_type, "user-supplied")
  expect_error(ik_forecast_eval(d$actual, d$forecast, vcov = "HAC"),
               "function")
})

test_that("horizon is validated", {
  d <- overlapping(h = 2)
  expect_error(ik_forecast_eval(d$actual, d$forecast, horizon = 0), "positive integer")
  expect_error(ik_forecast_eval(d$actual, d$forecast, horizon = 1.5), "positive integer")
  expect_error(ik_forecast_eval(d$actual, d$forecast, horizon = 500), "less than")
})

test_that("bias test holds size with overlapping h = 4 forecasts", {
  skip_on_cran()
  # OLS rejected about 43% of the time here at nominal 5%
  rej <- vapply(seq_len(400), function(r) {
    d <- overlapping(n = 400, h = 4, seed = r)
    ik_forecast_eval(d$actual, d$forecast, test = "bias",
                     horizon = 4)$p_value < 0.05
  }, logical(1))
  expect_lt(mean(rej), 0.10)
})
