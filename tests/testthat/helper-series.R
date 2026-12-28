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
