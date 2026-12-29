# test-decompose.R

test_that("ik_decompose returns correct class", {
  data <- ik_sample_data("components")
  decomp <- ik_decompose(data)
  expect_s3_class(decomp, "ik_decomposition")
})

test_that("ik_decompose returns contributions and headline", {
  data <- ik_sample_data("components")
  decomp <- ik_decompose(data)
  expect_true("contributions" %in% names(decomp))
  expect_true("headline" %in% names(decomp))
})

test_that("contributions have correct columns", {
  data <- ik_sample_data("components")
  decomp <- ik_decompose(data)
  expect_equal(
    names(decomp$contributions),
    c("date", "item", "weight", "price_change", "contribution")
  )
})

test_that("headline has correct columns", {
  data <- ik_sample_data("components")
  decomp <- ik_decompose(data)
  expect_equal(names(decomp$headline), c("date", "headline_inflation"))
})

test_that("contribution equals weight * price_change", {
  data <- ik_sample_data("components")
  decomp <- ik_decompose(data)
  expected <- decomp$contributions$weight * decomp$contributions$price_change
  expect_equal(decomp$contributions$contribution, expected)
})

test_that("headline equals sum of contributions per date", {
  data <- ik_sample_data("components")
  decomp <- ik_decompose(data)

  for (i in seq_len(nrow(decomp$headline))) {
    d <- decomp$headline$date[i]
    sub <- decomp$contributions[decomp$contributions$date == d, ]
    expect_equal(
      decomp$headline$headline_inflation[i],
      sum(sub$contribution),
      tolerance = 1e-10
    )
  }
})

test_that("ik_decompose works with known simple data", {
  df <- data.frame(
    date = rep(as.Date("2020-01-01"), 3),
    item = c("A", "B", "C"),
    weight = c(0.5, 0.3, 0.2),
    price_change = c(0.02, 0.04, -0.01),
    stringsAsFactors = FALSE
  )
  decomp <- ik_decompose(df)

  expected_headline <- 0.5 * 0.02 + 0.3 * 0.04 + 0.2 * (-0.01)
  expect_equal(decomp$headline$headline_inflation, expected_headline)
})

test_that("ik_decompose preserves number of rows", {
  data <- ik_sample_data("components")
  decomp <- ik_decompose(data)
  expect_equal(nrow(decomp$contributions), nrow(data))
})

test_that("weight normalization: weights summing to 2 give same headline as weights summing to 1", {
  df1 <- data.frame(
    date = rep(as.Date("2020-01-01"), 3),
    item = c("A", "B", "C"),
    weight = c(0.5, 0.3, 0.2),
    price_change = c(0.02, 0.04, -0.01),
    stringsAsFactors = FALSE
  )
  df2 <- data.frame(
    date = rep(as.Date("2020-01-01"), 3),
    item = c("A", "B", "C"),
    weight = c(1.0, 0.6, 0.4),  # doubled weights (sum = 2)
    price_change = c(0.02, 0.04, -0.01),
    stringsAsFactors = FALSE
  )
  decomp1 <- ik_decompose(df1)
  expect_warning(decomp2 <- ik_decompose(df2), "Weights do not sum to 1")
  expect_equal(
    decomp1$headline$headline_inflation,
    decomp2$headline$headline_inflation,
    tolerance = 1e-10
  )
})

test_that("ik_decompose validates missing columns", {
  df <- data.frame(date = Sys.Date(), item = "A", weight = 0.5)
  expect_error(ik_decompose(df))
})

test_that("ik_decompose validates non-data.frame input", {
  expect_error(ik_decompose("not a data frame"))
})

test_that("ik_decompose accepts custom column names", {
  df <- data.frame(
    date = rep(as.Date("2020-01-01"), 2),
    item = c("A", "B"),
    w = c(0.6, 0.4),
    pc = c(0.01, 0.03),
    stringsAsFactors = FALSE
  )
  decomp <- ik_decompose(
    df, date_col = "date", item_col = "item",
    change_col = "pc", weight_col = "w"
  )
  expect_s3_class(decomp, "ik_decomposition")
  expect_equal(nrow(decomp$headline), 1L)
})

test_that("print.ik_decomposition runs without error", {
  data <- ik_sample_data("components")
  decomp <- ik_decompose(data)
  expect_no_error(capture.output(print(decomp)))
})

test_that("print.ik_decomposition returns invisibly", {
  data <- ik_sample_data("components")
  decomp <- ik_decompose(data)
  out <- capture.output(result <- print(decomp))
  expect_identical(result, decomp)
})

test_that("plot.ik_decomposition runs without error", {
  data <- ik_sample_data("components")
  decomp <- ik_decompose(data)
  expect_no_error(plot(decomp))
})

test_that("plot.ik_decomposition returns invisibly", {
  data <- ik_sample_data("components")
  decomp <- ik_decompose(data)
  result <- plot(decomp)
  expect_identical(result, decomp)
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

test_that("ik_decompose() warns that it rescales a partial basket", {
  d <- one_month(c(0.15, 0.12), c(0.01, -0.02), item = c("Food", "Transport"))
  expect_warning(x <- ik_decompose(d), "Weights do not sum to 1 for date 2026-01-01")
  expect_equal(x$contributions$contribution, c(0.15 * 0.01, -0.12 * 0.02) / 0.27)
  expect_warning(ik_core(d), "Weights do not sum to 1 for date 2026-01-01")
  expect_no_warning(ik_decompose(ik_sample_data("components")))
})

test_that("contributions over a year add up as the help says", {
  # Three prices over 12 months, and a basket of fixed quantities
  price <- cbind(a = 100 * 1.02^(0:12), b = 100 * 0.995^(0:12),
                 c = 100 + 3 * sin(0:12))
  quantity <- c(0.5, 0.3, 0.2)
  value <- t(t(price) * quantity)
  d <- data.frame(
    date = rep(1:12, 3), item = rep(colnames(price), each = 12),
    # Weights carried forward with prices, and rescaled
    weight = as.vector((value / rowSums(value))[-13, ]),
    price_change = as.vector(price[-1, ] / price[-13, ] - 1)
  )
  x <- ik_decompose(d)
  last <- x$headline
  last$level <- cumprod(1 + last$headline_inflation) /
    (1 + last$headline_inflation)
  year <- merge(x$contributions, last)
  points <- tapply(year$contribution * year$level, year$item, sum)
  expect_equal(sum(points), sum(value[13, ]) / sum(value[1, ]) - 1)
  expect_equal(as.numeric(points),
               unname((value[13, ] - value[1, ]) / sum(value[1, ])))
  # Adding up twelve months falls short
  added <- tapply(x$contributions$contribution, x$contributions$item, sum)
  expect_lt(sum(added), sum(points) - 0.004)
})

test_that("twelve items get colours that can be told apart", {
  d <- one_month(rep(1 / 12, 12), rep(0.01, 12))
  col <- record_calls("ik_decomposition", "barplot", ik_decompose(d))[[1]]$col
  lab <- grDevices::convertColor(t(grDevices::col2rgb(col)) / 255, "sRGB", "Lab")
  expect_length(col, 12)
  expect_gt(min(dist(lab)), 20)
})
