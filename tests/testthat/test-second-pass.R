# Checks added in the second audit pass, December 2026. Expected values come
# from another package or from arithmetic written out here, never from
# inflationkit itself.

shuffled <- function(d) {
  set.seed(9)
  d[sample(nrow(d)), ]
}

test_that("row order does not change any result", {
  d <- ik_sample_data("components")
  s <- shuffled(d)
  # Items at the same price can swap places, so compare by item
  by_item <- function(x) {
    x <- x[order(x$date, x$item), ]
    rownames(x) <- NULL
    x
  }
  a <- ik_decompose(d)
  b <- ik_decompose(s)
  expect_equal(a$headline, b$headline)
  expect_false(is.unsorted(b$headline$date))
  expect_equal(by_item(a$contributions), by_item(b$contributions))
  expect_equal(ik_core(d)$core, ik_core(s)$core)
  expect_equal(ik_diffusion(d)$diffusion, ik_diffusion(s)$diffusion)
  expect_equal(a$headline$headline_inflation, ik_core(d)$headline$headline)
})

test_that("HC1 standard errors match sandwich", {
  d <- ik_sample_data("headline")
  pc <- ik_phillips(d$inflation, d$unemployment, robust_se = "HC1")
  # sandwich 3.1: vcovHC(type = "HC1")
  expect_equal(pc$std_errors[["slack"]], 0.0753678060151, tolerance = 1e-9)
})

test_that("the HP trend matches mFilter and smoothing matches HoltWinters", {
  x <- ik_sample_data("headline")$inflation
  # mFilter::hpfilter(x, freq = 1600)$trend
  expect_equal(ik_trend(x)$trend[c(1, 40, 80)],
               c(2.12748424692, 1.52006348965, 1.35527327036), tolerance = 1e-9)
  es <- ik_trend(x, "exponential_smooth")
  ref <- stats::HoltWinters(x, beta = FALSE, gamma = FALSE)
  expect_equal(es$alpha, unname(ref$alpha), tolerance = 1e-3)
  expect_equal(es$trend[80], unname(ref$coefficients), tolerance = 1e-3)
})

test_that("ik_phillips() refuses samples it cannot estimate", {
  d <- ik_sample_data("headline")
  for (n in 5:10) {
    expect_error(ik_phillips(d$inflation[1:n], d$unemployment[1:n]), "at least 11")
  }
  small <- ik_phillips(d$inflation[1:11], d$unemployment[1:11])
  expect_false(anyNA(small$p_values))
  expect_error(
    ik_phillips(d$inflation[1:11], d$unemployment[1:11], d$output_gap[1:11],
                type = "hybrid"),
    "at least 12"
  )
  expect_error(ik_phillips(d$inflation, rep(5, 80)), "does not vary")
  expect_error(ik_phillips(d$inflation, d$unemployment, rep(2, 80), type = "hybrid"),
               "expectations")
})

test_that("ignored and mistyped arguments are reported", {
  d <- ik_sample_data("components")
  expect_warning(ik_core(d, exclude = "Food"), "exclude")
  expect_warning(ik_core(d, "weighted_median", trim = 0.2), "trim")
  expect_warning(ik_core(d, "trimmed_mean", trim_lower = 0.1, trim_upper = 0.1),
                 "are ignored")
  expect_null(ik_core(d, "weighted_median")$trim)
  expect_warning(ik_diffusion(d, target = 0.05), "target")
  expect_error(ik_diffusion(d, "target", target = 2), "proportion")
  expect_error(ik_diffusion(d, "target", target = c(0.02, 0.03)), "single")
  expect_error(ik_diffusion(d, "target", target = NA_real_), "single")
  expect_error(ik_diffusion(d, weighted = NA), "weighted")
  # Per cent where a proportion is meant
  expect_warning(ik_core(transform(d, price_change = price_change * 1000)),
                 "more than 100%")
})

test_that("component data that would mislead are refused or flagged", {
  d <- ik_sample_data("components")
  d <- d[d$date < as.Date("2015-07-01"), ]
  for (f in list(ik_core, ik_decompose, ik_diffusion)) {
    expect_error(f(transform(d, weight = -weight)), "negative")
    expect_error(f(transform(d, weight = 0)), "all zero")
    expect_error(f(transform(d, weight = replace(weight, 3, NA))), "NA")
    expect_error(f(rbind(d, d[1, ])), "more than once")
    expect_error(f(transform(d, date = replace(date, 1, NA))), "missing")
    expect_warning(f(transform(d, price_change = replace(price_change, 2, NA))),
                   "1 missing price change")
    expect_warning(f(transform(d, date = format(date, "%b %Y"))), "alphabetical")
    # As the ONS writes them
    expect_warning(f(transform(d, date = toupper(format(date, "%Y %b")))), "alphabetical")
    expect_no_warning(f(transform(d, date = format(date, "%Y-%m"))))
    # Months of one digit put 2015-10 before 2015-2
    d <- ik_sample_data("components")
    d <- d[d$date < as.Date("2016-01-01"), ]
    expect_warning(f(transform(d, date = sub("-0", "-", format(date, "%Y-%m")))), "alphabetical")
    expect_no_warning(f(transform(d, date = format(date, "%Y-%m"))))
  }
})

test_that("charts place dates, years and text months correctly", {
  pdf(NULL)
  on.exit(dev.off())
  d <- ik_sample_data("components")
  year <- d[format(d$date, "%m") == "01", ]
  year$date <- as.integer(format(year$date, "%Y"))
  month <- transform(d, date = format(date, "%Y-%m"))
  for (x in list(d, year, month)) {
    core <- ik_core(x)
    for (obj in list(core, ik_compare(core, ik_core(x, "weighted_median")),
                     ik_diffusion(x), ik_decompose(x))) {
      expect_no_error(plot(obj))
    }
  }
  # Years stay years, not days since 1970, and text is placed in sorted order
  expect_identical(inflationkit:::date_position(year$date), year$date)
  expect_equal(inflationkit:::date_position(c("2015-02", "2015-01")), 2:1)
})

test_that("charts take the user's titles and limits, and keep a layout", {
  d <- ik_sample_data("components")
  h <- ik_sample_data("headline")
  all_plots <- list(
    ik_core(d), ik_compare(ik_core(d)), ik_diffusion(d),
    ik_decompose(d),
    ik_phillips(h$inflation, h$unemployment), ik_trend(h$inflation)
  )
  pdf(NULL)
  on.exit(dev.off())
  par(mfrow = c(2, 4))
  before <- par(c("mar", "mgp", "xpd"))
  for (i in seq_along(all_plots)) {
    expect_no_error(
      plot(all_plots[[i]], main = "Mine", ylab = "Per cent", ylim = c(-1, 3))
    )
    # One panel each on the same page
    expect_equal(par("mfg")[1:2], c((i - 1) %/% 4 + 1, (i - 1) %% 4 + 1))
    expect_equal(par(c("mar", "mgp", "xpd")), before)
  }
})

test_that("ik_compare() says when periods differ", {
  d <- ik_sample_data("components")
  expect_warning(
    ik_compare(ik_core(d), ik_core(d[d$date >= as.Date("2020-01-01"), ])),
    "different periods"
  )
  expect_no_warning(ik_compare(ik_core(d), ik_core(d, "weighted_median")))
})

test_that("unusable input gives a clear error", {
  d <- one_month(c(0.6, NA), c(0.01, 0.02))
  expect_error(ik_decompose(d), "NA values")
  expect_error(ik_core(d), "NA values")
  expect_error(ik_decompose(d[0, ]), "no rows")
  expect_error(ik_trend(short, lambda = -5), "negative")
  expect_error(ik_forecast_eval(1:10, rep(2, 10)), "constant")
})
