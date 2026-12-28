# test-persistence.R

test_that("ik_persistence returns correct class", {
  data <- ik_sample_data("headline")
  p <- ik_persistence(data$inflation, method = "sum_ar")
  expect_s3_class(p, "ik_persistence")
})

test_that("ik_persistence returns expected elements", {
  data <- ik_sample_data("headline")
  p <- ik_persistence(data$inflation, method = "sum_ar")
  expect_true(all(c("value", "method", "ar_order", "ar_coefficients",
                     "interpretation") %in% names(p)))
})

test_that("sum_ar on known AR(1) process recovers persistence near rho", {
  set.seed(42)
  n <- 500
  rho <- 0.8
  x <- numeric(n)
  x[1] <- 0
  for (t in 2:n) x[t] <- rho * x[t - 1] + rnorm(1, 0, 1)

  p <- ik_persistence(x, method = "sum_ar", ar_order = 1L)
  # With AR(1), sum_ar = first AR coefficient, should be near 0.8

  expect_equal(p$value, rho, tolerance = 0.1)
  expect_length(p$ar_coefficients, 1L)
})

test_that("half_life is computed correctly for AR(1)", {
  set.seed(42)
  n <- 500
  rho <- 0.7
  x <- numeric(n)
  x[1] <- 0
  for (t in 2:n) x[t] <- rho * x[t - 1] + rnorm(1, 0, 1)

  p <- ik_persistence(x, method = "half_life", ar_order = 1L)
  # half_life = -log(2)/log(rho), rho ~0.7 => hl ~1.94
  expected_hl <- -log(2) / log(rho)
  expect_equal(p$value, expected_hl, tolerance = 0.5)
})

test_that("half_life is read from the impulse response", {
  # Worked by hand: the response to a unit shock is 1, 1.3, 1.29, 1.157, 0.9881,
  # 0.8217, 0.6730, 0.5462, 0.4409 for (1.3, -0.4), so it crosses a half between
  # periods 7 and 8, and 1, 0.5, 0.55, 0.425 for (0.5, 0.3)
  hl <- inflationkit:::.half_life
  expect_equal(hl(c(1.3, -0.4)),
               7 + log(0.54621 / 0.5) / log(0.54621 / 0.44088), tolerance = 1e-4)
  expect_equal(hl(c(0.5, 0.3)), 2 + log(0.55 / 0.5) / log(0.55 / 0.425))
  expect_equal(hl(0.8), log(0.5) / log(0.8))
  expect_equal(hl(-0.8), log(0.5) / log(0.8))
  expect_equal(hl(c(0, 0)), 0)
  expect_equal(hl(1), Inf)
  expect_equal(hl(c(0.9, 0.1)), Inf)
  expect_equal(hl(0.9999), log(0.5) / log(0.9999))

  # and from the function itself, on a series with no noise in the estimate
  x <- as.numeric(stats::filter(c(1, 0, 0, 2, 0, 0, 0, -1, rep(0, 12)),
                                c(1.3, -0.4), method = "recursive"))
  p <- ik_persistence(x, method = "half_life", ar_order = 2L)
  expect_equal(p$value, hl(p$ar_coefficients))
  irf <- stats::ARMAtoMA(ar = p$ar_coefficients, lag.max = 200)
  last <- max(0, which(abs(irf) >= 0.5))
  expect_gte(p$value, last)
  expect_lt(p$value, last + 1)
})

test_that("persistence of a constant series is not reported", {
  expect_error(ik_persistence(rep(2, 40)), "constant")
  expect_error(ik_persistence(1:40 + 0, max_order = 0), "max_order")
})

test_that("largest_root works", {
  data <- ik_sample_data("headline")
  p <- ik_persistence(data$inflation, method = "largest_root", ar_order = 2L)
  expect_true(is.numeric(p$value))
  expect_true(p$value >= 0)
})

test_that("largest_root returns value in [0,1] for stationary AR(1)", {
  set.seed(42)
  n <- 500
  rho <- 0.8
  x <- numeric(n)
  x[1] <- 0
  for (t in 2:n) x[t] <- rho * x[t - 1] + rnorm(1, 0, 1)

  p <- ik_persistence(x, method = "largest_root", ar_order = 1L)
  # For a stationary AR(1), largest root should be close to rho and in [0,1]
  expect_true(p$value >= 0 && p$value <= 1)
  expect_equal(p$value, rho, tolerance = 0.1)
})

test_that("ar_order is selected automatically when NULL", {
  data <- ik_sample_data("headline")
  p <- ik_persistence(data$inflation, method = "sum_ar", ar_order = NULL)
  expect_true(p$ar_order >= 1L)
  expect_length(p$ar_coefficients, p$ar_order)
})

test_that("AIC and BIC can select different orders", {
  data <- ik_sample_data("headline")
  p_bic <- ik_persistence(data$inflation, method = "sum_ar", ic = "bic")
  p_aic <- ik_persistence(data$inflation, method = "sum_ar", ic = "aic")
  # Both should run without error; orders may differ
  expect_true(p_bic$ar_order >= 1L)
  expect_true(p_aic$ar_order >= 1L)
})

test_that("ik_persistence errors with too few observations", {
  expect_error(ik_persistence(1:5, method = "sum_ar"))
})

test_that("ik_persistence validates numeric input", {
  expect_error(ik_persistence("not numeric", method = "sum_ar"))
  expect_error(ik_persistence(c(1, 2, NA, 4, 5, 6, 7, 8, 9, 10), method = "sum_ar"))
})

test_that("interpretation labels are correct for sum_ar", {
  data <- ik_sample_data("headline")
  p <- ik_persistence(data$inflation, method = "sum_ar")
  expect_true(grepl("persistence", p$interpretation, ignore.case = TRUE))
})

test_that("interpretation labels are correct for half_life", {
  data <- ik_sample_data("headline")
  p <- ik_persistence(data$inflation, method = "half_life")
  expect_true(grepl("persistence", p$interpretation, ignore.case = TRUE))
})

test_that("method is stored correctly", {
  data <- ik_sample_data("headline")
  expect_equal(
    ik_persistence(data$inflation, method = "sum_ar")$method, "sum_ar"
  )
  expect_equal(
    ik_persistence(data$inflation, method = "half_life")$method, "half_life"
  )
  expect_equal(
    ik_persistence(data$inflation, method = "largest_root")$method, "largest_root"
  )
})

test_that("print.ik_persistence runs without error", {
  data <- ik_sample_data("headline")
  p <- ik_persistence(data$inflation, method = "sum_ar")
  expect_no_error(capture.output(print(p)))
})

test_that("print.ik_persistence returns invisibly", {
  data <- ik_sample_data("headline")
  p <- ik_persistence(data$inflation, method = "sum_ar")
  out <- capture.output(result <- print(p))
  expect_identical(result, p)
})

test_that("ar_order validation rejects non-positive integer", {
  data <- ik_sample_data("headline")
  expect_error(ik_persistence(data$inflation, method = "sum_ar", ar_order = 0L))
  expect_error(ik_persistence(data$inflation, method = "sum_ar", ar_order = -1L))
})

test_that("automatic AR order leaves residual degrees of freedom", {
  p <- ik_persistence(short)
  expect_equal(p$ar_order, bic_order(short, 4))
  expect_equal(p$ar_order, 2)
  expect_equal(p$value, ar_sum(short, 2))
  expect_equal(round(p$value, 3), 0.441)

  set.seed(1)
  est <- replicate(200, ik_persistence(as.numeric(arima.sim(list(ar = 0.5), 20)))$value)
  expect_lt(mean(abs(est) > 1), 0.05)
})

test_that("a max_order that is too large is reduced with a message", {
  expect_message(p <- ik_persistence(short, max_order = 10), "reduced from 10 to 4")
  expect_equal(p$ar_order, 2)
  expect_no_message(ik_persistence(short))
  expect_no_message(ik_persistence(short, max_order = 3))
})

test_that("an ar_order with no residual degrees of freedom is an error", {
  expect_error(ik_persistence(short, ar_order = 10), "at least 22 observations")
  expect_equal(ik_persistence(short, ar_order = 9)$value, ar_sum(short, 9))
})

test_that("AR order and persistence do not depend on the units of the data", {
  x <- ik_sample_data("headline")$inflation
  for (scale in c(0.01, 1, 100)) {
    p <- ik_persistence(x * scale)
    expect_equal(p$ar_order, 1)
    expect_equal(p$value, ar_sum(x, 1))
  }
  set.seed(1)
  for (i in 1:20) {
    z <- as.numeric(arima.sim(list(ar = c(0.5, 0.3)), 120, sd = 0.4)) + 2
    orders <- vapply(c(0.01, 1, 100), function(s) {
      as.numeric(ik_persistence(z * s)$ar_order)
    }, numeric(1))
    expect_equal(orders, rep(bic_order(z, 12), 3))
  }
})
