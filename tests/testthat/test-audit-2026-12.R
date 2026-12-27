# Each test pins a fault found in the December 2026 audit.

# BIC over orders 1 to m on one sample, then a refit: the textbook procedure
bic_order <- function(x, m) {
  lags <- embed(x, m + 1)
  bic <- vapply(1:m, function(p) {
    BIC(lm(lags[, 1] ~ lags[, 1 + 1:p]))
  }, numeric(1))
  which.min(bic)
}
ar_sum <- function(x, p) {
  lags <- embed(x, p + 1)
  sum(coef(lm(lags[, 1] ~ lags[, -1]))[-1])
}
short <- c(2.1, 2.4, 1.9, 2.8, 3.1, 2.2, 1.7, 1.5, 2.0, 2.6,
           2.9, 3.3, 2.7, 2.5, 1.8, 1.2, 0.9, 1.4, 2.3, 2.6)
one_month <- function(weight, price_change, item = letters[seq_along(weight)]) {
  data.frame(date = as.Date("2026-01-01"), item = item, weight = weight,
             price_change = price_change)
}
# What a plot method passes to a base graphics function
record_calls <- function(method, fun, x) {
  calls <- list()
  original <- get(fun, asNamespace("graphics"))
  recorder <- function(...) {
    calls[[length(calls) + 1L]] <<- list(...)
    original(...)
  }
  f <- getS3method("plot", method, envir = asNamespace("inflationkit"))
  environment(f) <- list2env(setNames(list(recorder), fun),
                             parent = environment(f))
  pdf(NULL)
  on.exit(dev.off())
  f(x)
  calls
}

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

test_that("negative contributions are drawn below zero", {
  d <- one_month(c(0.3, 0.2, 0.5), c(0.10, -0.10, 0.02),
                 item = c("Food", "Energy", "Services"))
  calls <- record_calls("ik_decomposition", "barplot", ik_decompose(d))
  # Base R stacks each call from zero, so sum the heights call by call
  tops <- lapply(calls, function(z) cumsum(z[[1]][, 1]))
  expect_equal(max(unlist(tops)), 0.04)
  expect_equal(min(unlist(tops)), -0.02)
  expect_equal(calls[[1]]$ylim, c(-0.02, 0.04))
})

test_that("the contributions chart accepts dates that are not Dates", {
  d <- one_month(c(0.6, 0.4), c(0.01, -0.02))
  pdf(NULL)
  on.exit(dev.off())
  d$date <- "2026-01"
  expect_no_error(plot(ik_decompose(d)))
  d$date <- 2026
  expect_no_error(plot(ik_decompose(d), ylim = c(-1, 1)))
})

test_that("an expectations-augmented curve can leave out lagged inflation", {
  set.seed(2)
  slack <- rnorm(60)
  expected <- 2 + rnorm(60, sd = 0.3)
  infl <- 0.7 * expected - 0.3 * slack + rnorm(60, sd = 0.2)
  pc <- ik_phillips(infl, slack, expected, type = "expectations_augmented",
                    lags = 0)
  fit <- lm(infl ~ slack + expected)
  expect_equal(unname(pc$coefficients), unname(coef(fit)))
  expect_equal(unname(pc$std_errors), unname(summary(fit)$coefficients[, 2]))
  expect_equal(pc$n_obs, 60)
  expect_equal(ik_phillips(infl, slack, lags = 0)$slope_estimate,
               unname(coef(lm(infl ~ slack))[2]))
  expect_error(ik_phillips(infl, slack, expected, type = "hybrid", lags = 0),
               "at least 1")
  expect_error(ik_phillips(infl, slack, lags = -1), "positive integer")
})

test_that("robust_se ignores case and refuses unknown names", {
  d <- ik_sample_data("headline")
  se <- function(r) {
    ik_phillips(d$inflation, d$unemployment, robust_se = r)$std_errors
  }
  y <- d$inflation
  z <- data.frame(y = y[5:80], slack = d$unemployment[5:80],
                  embed(y, 5)[, -1])
  X <- model.matrix(lm(y ~ ., z))
  e <- residuals(lm(y ~ ., z))
  S <- crossprod(X * e)
  L <- floor(4 * (76 / 100)^(2 / 9))
  for (j in seq_len(L)) {
    g <- crossprod(X[(j + 1):76, ] * e[(j + 1):76], X[1:(76 - j), ] * e[1:(76 - j)])
    S <- S + (1 - j / (L + 1)) * (g + t(g))
  }
  hac <- sqrt(diag(solve(crossprod(X)) %*% S %*% solve(crossprod(X))))
  expect_equal(unname(se("hac")), unname(hac))
  expect_equal(se("hc1"), se(TRUE))
  for (bad in list("HC3", "", NA, 1, c("HAC", "HC1"))) {
    expect_error(se(bad), "robust_se")
  }
})

test_that("the Phillips curve chart draws the reported slope", {
  d <- ik_sample_data("headline")
  pc <- ik_phillips(d$inflation, d$unemployment)
  line <- record_calls("ik_phillips", "abline", pc)[[1]]
  expect_equal(line$b, pc$slope_estimate)
  # Other regressors at their means
  fit <- lm(y ~ ., data.frame(y = d$inflation[5:80], s = d$unemployment[5:80],
                              embed(d$inflation, 5)[, -1]))
  at_means <- sum(coef(fit)[-2] * colMeans(model.matrix(fit))[-2])
  expect_equal(line$a, at_means)
})

test_that("columns can have any name", {
  std <- ik_sample_data("components")
  d <- setNames(std, c("month", "category", "share", "pct_change"))
  sticky <- setNames(rep(c(TRUE, FALSE), 5), unique(std$item))
  call_it <- function(f, ...) {
    f(d, date_col = "month", item_col = "category", weight_col = "share",
      change_col = "pct_change", ...)
  }
  expect_equal(call_it(ik_decompose), ik_decompose(std))
  expect_equal(call_it(ik_core), ik_core(std))
  expect_equal(call_it(ik_diffusion), ik_diffusion(std))
  expect_equal(call_it(ik_sticky_flexible, classification = sticky),
               ik_sticky_flexible(std, sticky))
  d$pct_change <- as.character(d$pct_change)
  expect_error(call_it(ik_decompose), "pct_change")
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

test_that("a group with no items is NA, not zero inflation", {
  d <- data.frame(
    date = as.Date(c("2026-01-01", "2026-01-01", "2026-02-01")),
    item = c("Rent", "Fuel", "Fuel"),
    weight = c(0.6, 0.4, 0.4), price_change = c(0.004, 0.010, 0.012)
  )
  sf <- ik_sticky_flexible(d, c(Rent = TRUE, Fuel = FALSE))
  expect_equal(sf$result$sticky, c(0.004, NA))
  expect_equal(sf$result$flexible, c(0.010, 0.012))
  # No period has both groups
  none <- ik_sticky_flexible(d[2:3, ], c(Rent = TRUE, Fuel = FALSE))
  expect_true(all(is.na(none$result$sticky)))
  pdf(NULL)
  on.exit(dev.off())
  expect_no_error(plot(none))
  # Rent is classified but not in these data
  expect_message(print(none), "Sticky items: 0")
})

test_that("the diffusion target is converted to the period of the data", {
  d <- one_month(rep(0.25, 4), c(0.005, 0.010, 0.015, 0.050))
  index <- function(data, ...) {
    ik_diffusion(data, threshold = "target", ...)$diffusion$diffusion_index
  }
  expect_equal(index(d, frequency = "annual"), mean(d$price_change > 0.02))
  d$price_change <- c(0.002, 0.003, 0.004, 0.006)
  expect_equal(index(d, frequency = "quarterly"),
               mean(d$price_change > 1.02^0.25 - 1))
  d$price_change <- c(0.0010, 0.0016, 0.0017, 0.0030)
  expect_equal(index(d), mean(d$price_change > 1.02^(1 / 12) - 1))
  expect_equal(index(d), 0.5)
})

test_that("items with no price are dropped in every core method", {
  d <- rbind(
    one_month(c(0.30, 0.10, 0.15, 0.25, 0.20), c(NA, -0.01, 0.01, 0.02, 0.05)),
    transform(one_month(c(0.30, 0.10, 0.15, 0.25, 0.20), rep(NA_real_, 5)),
              date = as.Date("2026-02-01"))
  )
  known <- d[!is.na(d$price_change), ]
  known$weight <- known$weight / sum(known$weight)
  for (m in c("trimmed_mean", "weighted_median", "exclusion", "asymmetric_trim")) {
    out <- if (m == "exclusion") "b"
    w <- capture_warnings(got <- ik_core(d, method = m, exclude = out))
    expect_length(w, 1)
    expect_match(w, "missing price change")
    want <- ik_core(known, method = m, exclude = out)
    expect_equal(got$core$core_inflation, c(want$core$core_inflation, NA))
    expect_equal(got$headline$headline, c(want$headline$headline, NA))
  }
  # Cumulative weights 1/7, 5/14, 5/7: the median item is d
  expect_equal(suppressWarnings(ik_core(d, "weighted_median"))$core$core_inflation[1], 0.02)
})

test_that("weighted median averages the two middle items at an exact tie", {
  for (n in c(4, 6, 10, 12, 14, 18, 20, 24)) {
    x <- sin(seq_len(n))
    got <- ik_core(one_month(rep(1 / n, n), x), "weighted_median")
    expect_equal(got$core$core_inflation, median(x))
  }
  odd <- cos(1:9)
  expect_equal(ik_core(one_month(rep(1 / 9, 9), odd), "weighted_median")$core$core_inflation,
               median(odd))
  # Whole-number weights are the median of the repeated values
  d <- ik_sample_data("components")
  want <- vapply(split(d, d$date), function(s) {
    median(rep(s$price_change, round(100 * s$weight)))
  }, numeric(1))
  expect_equal(ik_core(d, "weighted_median")$core$core_inflation, unname(want))
  # and the limit of the trimmed mean
  expect_equal(ik_core(d, "trimmed_mean", trim = 0.5 - 1e-7)$core$core_inflation,
               unname(want))
})

test_that("ik_decompose() warns that it rescales a partial basket", {
  d <- one_month(c(0.15, 0.12), c(0.01, -0.02), item = c("Food", "Transport"))
  expect_warning(x <- ik_decompose(d), "Weights do not sum to 1 for date 2026-01-01")
  expect_equal(x$contributions$contribution, c(0.15 * 0.01, -0.12 * 0.02) / 0.27)
  expect_warning(ik_core(d), "Weights do not sum to 1 for date 2026-01-01")
  expect_no_warning(ik_decompose(ik_sample_data("components")))
})

test_that("unusable input gives a clear error", {
  d <- one_month(c(0.6, NA), c(0.01, 0.02))
  expect_error(ik_decompose(d), "NA values")
  expect_error(ik_core(d), "NA values")
  expect_error(ik_decompose(d[0, ]), "no rows")
  expect_error(ik_trend(short, lambda = -5), "negative")
  expect_error(ik_forecast_eval(1:10, rep(2, 10)), "constant")
  expect_error(ik_forecast_eval(short + 1, short, test = "efficiency"), "constant")
})
