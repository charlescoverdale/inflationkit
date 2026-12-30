# test-trend.R

test_that("ik_trend returns correct class", {
  data <- ik_sample_data("headline")
  tr <- ik_trend(data$inflation, method = "hp")
  expect_s3_class(tr, "ik_trend")
})

test_that("ik_trend returns expected elements", {
  data <- ik_sample_data("headline")
  tr <- ik_trend(data$inflation, method = "hp")
  expected <- c("trend", "cycle", "method", "lambda", "window", "alpha", "original")
  expect_true(all(expected %in% names(tr)))
})

test_that("cycle equals original minus trend", {
  data <- ik_sample_data("headline")
  tr <- ik_trend(data$inflation, method = "hp")
  expect_equal(tr$cycle, tr$original - tr$trend, tolerance = 1e-10)
})

test_that("HP filter: trend of constant series is constant", {
  x <- rep(3.0, 50)
  tr <- ik_trend(x, method = "hp")
  expect_equal(tr$trend, x, tolerance = 1e-6)
})

test_that("HP filter: lambda is stored", {
  data <- ik_sample_data("headline")
  tr <- ik_trend(data$inflation, method = "hp", lambda = 1600)
  expect_equal(tr$lambda, 1600)
})

test_that("HP filter: lambda defaults for quarterly data", {
  x <- rnorm(80)
  tr <- ik_trend(x, method = "hp")
  expect_equal(tr$lambda, 1600)
})

test_that("HP filter: lambda defaults for monthly data", {
  x <- rnorm(300)
  tr <- ik_trend(x, method = "hp", frequency = "monthly")
  expect_equal(tr$lambda, 14400)
})

test_that("HP filter: lambda defaults for annual data", {
  x <- rnorm(50)
  tr <- ik_trend(x, method = "hp", frequency = "annual")
  expect_equal(tr$lambda, 6.25)
})

test_that("HP filter: trend has same length as original", {
  data <- ik_sample_data("headline")
  tr <- ik_trend(data$inflation, method = "hp")
  expect_length(tr$trend, length(data$inflation))
})

test_that("moving_average with known values", {
  # Simple sequence; MA(3) of [1,2,3,4,5] centred should average nearby values
  x <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10)
  tr <- ik_trend(x, method = "moving_average", window = 3)
  # Window 3, half = 1. For t=2: mean(x[1:3]) = 2
  expect_equal(tr$trend[2], mean(x[1:3]), tolerance = 1e-10)
  # For t=5: mean(x[4:6]) = 5
  expect_equal(tr$trend[5], mean(x[4:6]), tolerance = 1e-10)
})

test_that("moving_average stores window", {
  x <- rnorm(50)
  tr <- ik_trend(x, method = "moving_average", window = 6)
  expect_equal(tr$window, 6)
})

test_that("moving_average trend has same length as original", {
  x <- rnorm(50)
  tr <- ik_trend(x, method = "moving_average", window = 4)
  expect_length(tr$trend, length(x))
})

test_that("exponential_smooth works", {
  data <- ik_sample_data("headline")
  tr <- ik_trend(data$inflation, method = "exponential_smooth")
  expect_s3_class(tr, "ik_trend")
  expect_true(!is.null(tr$alpha))
  expect_true(tr$alpha > 0 && tr$alpha < 1)
})

test_that("exponential_smooth: trend of constant series is constant", {
  x <- rep(5.0, 30)
  tr <- ik_trend(x, method = "exponential_smooth")
  expect_equal(tr$trend, x, tolerance = 1e-4)
})

test_that("beveridge_nelson works", {
  data <- ik_sample_data("headline")
  tr <- ik_trend(data$inflation, method = "beveridge_nelson")
  expect_s3_class(tr, "ik_trend")
  expect_length(tr$trend, length(data$inflation))
})

test_that("BN decomposition: trend of random walk is close to series itself", {
  set.seed(42)
  n <- 200
  # Pure random walk: differences are i.i.d.
  x <- cumsum(rnorm(n, 0, 1))
  tr <- ik_trend(x, method = "beveridge_nelson")

  # For a random walk, BN trend should be very close to the series
  # (cycle should be small)
  non_na <- !is.na(tr$trend)
  expect_true(sum(non_na) > n / 2)  # most values should be non-NA
  cycle_sd <- sd(tr$cycle[non_na])
  series_sd <- sd(x[non_na])
  # Cycle volatility should be much smaller than the series itself

  expect_true(cycle_sd < series_sd)
})

test_that("BN trend of an AR(1) in differences matches the closed form", {
  set.seed(5)
  x <- 100 + cumsum(0.2 + as.numeric(arima.sim(list(ar = 0.6), n = 300)))
  dx <- diff(x)
  tr <- ik_trend(x, method = "beveridge_nelson")

  b <- unname(coef(lm(dx[-1] ~ dx[-length(dx)])))
  mu <- b[1] / (1 - b[2])
  expect_equal(tr$trend[-1], x[-1] + b[2] / (1 - b[2]) * (dx - mu))
})

test_that("BN trend is the long-run forecast less the drift", {
  set.seed(1)
  e <- as.numeric(arima.sim(list(ar = c(0.4, 0.3)), n = 400))
  x <- 2 + cumsum(0.1 + e)
  dx <- diff(x)
  tr <- ik_trend(x, method = "beveridge_nelson")

  fit <- lm(dx[3:399] ~ dx[2:398] + dx[1:397])
  b <- unname(coef(fit))
  mu <- b[1] / (1 - b[2] - b[3])

  # iterate the fitted AR(2) forward from the end of the sample
  path <- dx[398:399]
  total <- 0
  for (h in 1:500) {
    ahead <- b[1] + b[2] * path[2] + b[3] * path[1]
    total <- total + ahead - mu
    path <- c(path[2], ahead)
  }
  expect_equal(tr$trend[400], x[400] + total)
})

test_that("BN decomposition: trend + cycle = original for non-NA values", {
  data <- ik_sample_data("headline")
  tr <- ik_trend(data$inflation, method = "beveridge_nelson")

  non_na <- !is.na(tr$trend)
  expect_true(any(non_na))
  # trend + cycle should equal original
  expect_equal(
    tr$trend[non_na] + tr$cycle[non_na],
    tr$original[non_na],
    tolerance = 1e-10
  )
})

test_that("method is stored correctly", {
  x <- rnorm(50)
  expect_equal(ik_trend(x, method = "hp")$method, "hp")
  expect_equal(ik_trend(x, method = "moving_average")$method, "moving_average")
  expect_equal(ik_trend(x, method = "exponential_smooth")$method, "exponential_smooth")
  expect_equal(ik_trend(x, method = "beveridge_nelson")$method, "beveridge_nelson")
})

test_that("ik_trend errors with too few observations", {
  expect_error(ik_trend(1:3, method = "hp"))
})

test_that("ik_trend validates numeric input", {
  expect_error(ik_trend("not numeric", method = "hp"))
  expect_error(ik_trend(c(1, 2, NA, 4, 5, 6, 7), method = "hp"))
})

test_that("moving_average errors when window exceeds series length", {
  expect_error(ik_trend(1:6, method = "moving_average", window = 10))
})

test_that("original is stored", {
  x <- rnorm(30)
  tr <- ik_trend(x, method = "hp")
  expect_equal(tr$original, x)
})

test_that("print.ik_trend runs without error", {
  data <- ik_sample_data("headline")
  tr <- ik_trend(data$inflation, method = "hp")
  expect_no_error(capture.output(print(tr)))
})

test_that("print.ik_trend returns invisibly", {
  data <- ik_sample_data("headline")
  tr <- ik_trend(data$inflation, method = "hp")
  out <- capture.output(result <- print(tr))
  expect_identical(result, tr)
})

test_that("plot.ik_trend runs without error", {
  data <- ik_sample_data("headline")
  tr <- ik_trend(data$inflation, method = "hp")
  expect_no_error(plot(tr))
})

test_that("plot.ik_trend returns invisibly", {
  data <- ik_sample_data("headline")
  tr <- ik_trend(data$inflation, method = "hp")
  result <- plot(tr)
  expect_identical(result, tr)
})

test_that("the Beveridge-Nelson trend scales with the data", {
  set.seed(3)
  x <- cumsum(as.numeric(arima.sim(list(ar = 0.5), 60, sd = 0.3)))
  a <- ik_trend(x, method = "beveridge_nelson")$trend
  b <- ik_trend(x * 100, method = "beveridge_nelson")$trend
  expect_equal(a * 100, b)
  # 20 differences used to get an AR(10), losing half the trend
  s <- ik_trend(x[1:21], method = "beveridge_nelson")
  expect_lte(sum(is.na(s$trend)), 4)
})

test_that("an even moving-average window is centred", {
  tr <- ik_trend(1:20, method = "moving_average", window = 4)
  expect_equal(tr$trend, c(NA, NA, 3:18, NA, NA))
  x <- c(3, 1, 4, 1, 5, 9, 2, 6)
  expect_equal(
    ik_trend(x, method = "moving_average", window = 4)$trend[4],
    (0.5 * 1 + 4 + 1 + 5 + 0.5 * 9) / 4
  )
  expect_equal(ik_trend(x, method = "moving_average", window = 3)$trend,
               c(NA, 8, 6, 10, 15, 16, 17, NA) / 3)
  expect_equal(ik_trend(x, method = "moving_average", window = 1)$trend, x)
  expect_error(ik_trend(x, method = "moving_average", window = 8),
               "at least 9 observations")
  pdf(NULL)
  on.exit(dev.off())
  expect_no_error(plot(tr))
  expect_message(print(tr), "Mean trend: 10.5")
})

test_that("the Beveridge-Nelson trend stops when the predicted changes do not die out", {
  # The changes grow by a tenth each period, so there is no level to head for
  set.seed(1)
  growing <- 2 + cumsum(0.01 * 1.1^(1:60) + rnorm(60, 0, 1e-4))
  expect_error(ik_trend(growing, "beveridge_nelson"), "does not settle down")
  set.seed(1)
  settled <- 2 + cumsum(as.numeric(arima.sim(list(ar = 0.5), 80, sd = 0.1)))
  expect_no_error(ik_trend(settled, "beveridge_nelson"))
})

test_that("a seasonal swing that does not die out gives a trend and a warning", {
  # Up and down in turn by slightly more each time, around a steady rise of 0.2
  set.seed(1)
  x <- cumsum(0.2 + 0.5 * (-1.002)^(1:120) + rnorm(120, sd = 0.01))
  expect_warning(tr <- ik_trend(x, method = "beveridge_nelson"), "season")
  # The trend rises by 0.2 a period, without the swings
  expect_equal(mean(diff(tr$trend), na.rm = TRUE), 0.2, tolerance = 0.02)
  expect_lt(sd(diff(tr$trend), na.rm = TRUE), 0.05)
  # By the year there is no season, so the same swing leaves no trend
  expect_error(ik_trend(x, method = "beveridge_nelson", frequency = "annual"), "does not settle down")
})

test_that("a swing of more than a year that does not die out is not taken for a season", {
  # Ten periods from peak to peak: seasonal by the month, and not by the quarter
  set.seed(1)
  x <- cumsum(0.2 + 0.5 * 1.002^(1:120) * cos(2 * pi * (1:120) / 10) + rnorm(120, sd = 0.01))
  expect_error(ik_trend(x, method = "beveridge_nelson"), "does not settle down")
  expect_warning(ik_trend(x, method = "beveridge_nelson", frequency = "monthly"), "season")
})

test_that("a trend far beyond the data comes with a warning", {
  # UK inflation, June 2012 to May 2022 (ONS, series D7G7)
  uk <- c(
    2.4, 2.6, 2.5, 2.2, 2.7, 2.7, 2.7, 2.7, 2.8, 2.8, 2.4, 2.7, 2.9, 2.8, 2.7, 2.7, 2.2,
    2.1, 2, 1.9, 1.7, 1.6, 1.8, 1.5, 1.9, 1.6, 1.5, 1.2, 1.3, 1, 0.5, 0.3, 0, 0, -0.1, 0.1,
    0, 0.1, 0, -0.1, -0.1, 0.1, 0.2, 0.3, 0.3, 0.5, 0.3, 0.3, 0.5, 0.6, 0.6, 1, 0.9, 1.2,
    1.6, 1.8, 2.3, 2.3, 2.7, 2.9, 2.6, 2.6, 2.9, 3, 3, 3.1, 3, 3, 2.7, 2.5, 2.4, 2.4, 2.4,
    2.5, 2.7, 2.4, 2.4, 2.3, 2.1, 1.8, 1.9, 1.9, 2.1, 2, 2, 2.1, 1.7, 1.7, 1.5, 1.5, 1.3,
    1.8, 1.7, 1.5, 0.8, 0.5, 0.6, 1, 0.2, 0.5, 0.7, 0.3, 0.6, 0.7, 0.4, 0.7, 1.5, 2.1, 2.5,
    2, 3.2, 3.1, 4.2, 5.1, 5.4, 5.5, 6.2, 7, 9, 9.1
  )
  expect_warning(tr <- ik_trend(uk, method = "beveridge_nelson", frequency = "monthly"), "far beyond the data")
  expect_lt(tail(tr$trend, 1), min(uk) - 100)
  # Up to the end of 2019 the same series is well behaved
  expect_no_warning(ik_trend(uk[1:91], method = "beveridge_nelson", frequency = "monthly"))
})
