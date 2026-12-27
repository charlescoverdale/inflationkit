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
  expect_equal(r_eff$test, "Efficiency Test (lagged errors)")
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

# Equal-weighted cosine covariance written out from equations 10 and 14 of
# Lazarus, Lewis, Stock and Watson (2018), one projection at a time
ewc <- function(fit) {
  z <- stats::model.matrix(fit) * stats::residuals(fit)
  n <- nrow(z)
  terms <- floor(0.4 * n^(2 / 3))
  omega <- matrix(0, 2, 2)
  for (j in seq_len(terms)) {
    lambda <- c(0, 0)
    for (t in seq_len(n)) {
      lambda <- lambda + sqrt(2 / n) * z[t, ] * cos(pi * j * (t - 0.5) / n)
    }
    omega <- omega + lambda %*% t(lambda) / terms
  }
  xx <- solve(crossprod(stats::model.matrix(fit)))
  list(V = n * xx %*% omega %*% xx, terms = terms)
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

test_that("the tests at horizon > 1 match a calculation in another language", {
  # Expected values from a plain Python script working from the paper
  f <- c(0.9, 1.4, 1.1, 0.4, -0.2, 0.3, 1.0, 1.9, 2.4, 2.0, 1.2, 0.6, 0.1, -0.5,
         -0.1, 0.8, 1.5, 2.2, 1.8, 1.3, 0.7, 0.2, 0.5, 1.1, 1.6, 2.1, 1.7, 0.9,
         0.4, 0.0)
  a <- c(1.2, 1.0, 1.9, 0.8, 0.3, -0.4, 0.9, 1.5, 3.1, 2.2, 1.9, 0.2, 0.4, -0.9,
         0.5, 0.6, 2.1, 2.0, 2.6, 1.0, 1.1, -0.3, 0.9, 0.7, 2.2, 1.9, 2.4, 0.8,
         0.9, -0.6)
  bias <- ik_forecast_eval(a, f, "bias", horizon = 3)
  expect_equal(bias$statistic, 137.44999618526305)
  expect_equal(bias$p_value, 0.007222824323244311)
  expect_equal(bias$df, c(2, 2))
  eff <- ik_forecast_eval(a, f, "efficiency", horizon = 3)
  expect_equal(eff$coefficients, c(gamma = -0.9288886147773531))
  expect_equal(eff$statistic, -40.71554264148325)
  expect_equal(eff$df, 3)
})

test_that("bias test at horizon > 1 is the equal-weighted cosine test", {
  d <- overlapping(h = 4)
  res <- ik_forecast_eval(d$actual, d$forecast, test = "bias", horizon = 4)
  fit <- lm(d$actual ~ d$forecast)
  ref <- ewc(fit)
  gap <- coef(fit) - c(0, 1)
  w <- drop(t(gap) %*% solve(ref$V) %*% gap) / 2
  expect_equal(res$statistic, w * (ref$terms - 1) / ref$terms)
  expect_equal(res$p_value,
               pf(w * (ref$terms - 1) / ref$terms, 2, ref$terms - 1, lower.tail = FALSE))
  expect_match(res$vcov_type, "cosine")
  expect_equal(res$horizon, 4L)
})

test_that("efficiency test at horizon > 1 regresses e_t on e_{t-h}", {
  d <- overlapping(h = 4)
  res <- ik_forecast_eval(d$actual, d$forecast, test = "efficiency",
                          horizon = 4)
  e <- d$actual - d$forecast
  n <- length(e)
  fit <- lm(e[5:n] ~ e[1:(n - 4)])
  ref <- ewc(fit)
  expect_equal(unname(res$coefficients["gamma"]), unname(coef(fit)[2]))
  expect_equal(res$statistic, unname(coef(fit)[2] / sqrt(ref$V[2, 2])))
  expect_equal(res$p_value, 2 * pt(-abs(res$statistic), ref$terms))
})

test_that("efficiency test at horizon 1 is the ordinary t test", {
  d <- overlapping(h = 2)
  res <- ik_forecast_eval(d$actual, d$forecast, test = "efficiency")
  e <- d$actual - d$forecast
  ref <- summary(lm(e[-1] ~ e[-length(e)]))$coefficients[2, ]
  expect_equal(res$statistic, unname(ref["t value"]))
  expect_equal(res$p_value, unname(ref["Pr(>|t|)"]))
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

test_that("the tests hold their size for year-ahead monthly forecasts", {
  skip_on_cran()
  # An optimal 12-step forecast of an AR(1), 100 observations. The previous
  # version rejected about 30% of the time at a nominal 5%
  set.seed(1)
  rej <- replicate(400, {
    x <- as.numeric(stats::filter(rnorm(212), 0.5, method = "recursive"))
    at <- 113:212
    f <- 0.5^12 * x[at - 12]
    c(ik_forecast_eval(x[at], f, "bias", horizon = 12)$p_value,
      ik_forecast_eval(x[at], f, "efficiency", horizon = 12)$p_value) < 0.05
  })
  expect_lt(mean(rej[1, ]), 0.12)
  expect_lt(mean(rej[2, ]), 0.12)
})

test_that("exact forecasts and ignored arguments do not pass silently", {
  x <- ik_sample_data("headline")$inflation
  expect_error(ik_forecast_eval(x, x), "exact")
  expect_error(ik_forecast_eval(x, x, "efficiency"), "exact")
  f <- x + rep(c(0.1, -0.2, 0.05), length.out = 80)
  expect_warning(ik_forecast_eval(x, f, alternative = "less"), "alternative")
  expect_warning(
    ik_forecast_eval(x, f, "dm", forecast2 = f + 0.1, vcov = stats::vcov), "vcov"
  )
  expect_error(ik_forecast_eval(x[1:4], f[1:4]), "at least 5")
})
