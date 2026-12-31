# How often do two tests find something that is not there? The paper quotes the results
# in "Testing forecasts" and "Changes since version 0.1.1". Run from the package folder:
#   Rscript paper/simulations.R
# It simulates the version of inflationkit that is installed, in about a minute, and
# writes the rows for that version to paper/data/simulations.csv. The paper compares two
# versions, so run it once with each installed: this one, and 0.1.1 from CRAN.
#
# Bias test: the outcome is a first-order autoregression with coefficient `phi`, and the
# forecast is the best one there is, phi^h times the value h periods before. 100
# forecasts. The test should reject 5 per cent of the time.
#
# Phillips curve: 40 quarters of inflation and slack, two autoregressions (0.7 and 0.9)
# that have nothing to do with each other. Four lags, robust_se = "HAC". The test of the
# slope should reject 5 per cent of the time.

library(inflationkit)
samples <- 10000        # for each row of the bias test, and four times as many for the slope
version <- as.character(packageVersion("inflationkit"))
quiet <- function(x) suppressWarnings(suppressMessages(x))
ar1 <- function(phi, n) as.numeric(arima.sim(list(ar = phi), n, n.start = 200))
share <- function(p) round(100 * mean(p < 0.05), 1)

bias <- function(phi, h, n = 100) {
  x <- ar1(phi, n + h)
  quiet(ik_forecast_eval(x[(1 + h):(n + h)], phi^h * x[1:n], test = "bias", horizon = h))$p_value
}
slope <- function(n = 40) {
  quiet(ik_phillips(ar1(0.7, n), ar1(0.9, n), lags = 4, robust_se = "HAC"))$p_values[["slack"]]
}

set.seed(1)
runs <- expand.grid(phi = c(0.5, 0.9), horizon = c(4, 12))
rows <- rbind(
  data.frame(version = version, test = "bias", runs,
             rejected = mapply(function(phi, h) share(replicate(samples, bias(phi, h))), runs$phi, runs$horizon)),
  data.frame(version = version, test = "phillips", phi = NA, horizon = NA, rejected = share(replicate(4 * samples, slope())))
)

file <- "paper/data/simulations.csv"
if (file.exists(file)) {
  before <- read.csv(file, colClasses = c(version = "character"))
  rows <- rbind(before[before$version != version, ], rows)
}
write.csv(rows[order(rows$version), ], file, row.names = FALSE)
print(rows, row.names = FALSE)
