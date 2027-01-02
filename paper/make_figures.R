# Figures and numbers for the inflationkit paper and slides. Run from the
# package folder, after installing the package:
#   Rscript paper/make_figures.R
# The data come from paper/get_data.R, and the results of simulations from
# paper/simulations.R. Every number quoted in the paper is
# saved to paper/rj/numbers.rds and read from there, and the claims it makes in
# words are checked at the end of this script.

suppressPackageStartupMessages({
  library(inflationkit)
  library(ggplot2)
  library(showtext)
})

font_add("HelveticaNeue",
         regular = "/System/Library/Fonts/Helvetica.ttc",
         bold = "/System/Library/Fonts/Helvetica.ttc",
         italic = "/System/Library/Fonts/Helvetica.ttc")
showtext_auto()
showtext_opts(dpi = 300)

for (d in c("paper/figures", "paper/rj/figures", "paper/slides/figures")) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}
save_figure <- function(name, plot, height = 3.2) {
  file <- file.path("paper/figures", name)
  ggsave(file, plot, width = 5.5, height = height, device = cairo_pdf)
  file.copy(file, file.path("paper/rj/figures", name), overwrite = TRUE)
  file.copy(file, file.path("paper/slides/figures", name), overwrite = TRUE)
}

ok_blue   <- "#0072B2"
ok_orange <- "#E69F00"
ok_green  <- "#009E73"
ok_red    <- "#D55E00"
ok_purple <- "#CC79A7"
ok_sky    <- "#56B4E9"
ok_grey   <- "#999999"
fam <- "HelveticaNeue"

theme_wp <- function(base_size = 10) {
  theme_bw(base_size = base_size, base_family = fam) +
    theme(
      plot.title = element_blank(), plot.subtitle = element_blank(),
      plot.caption = element_blank(), panel.border = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(linewidth = 0.25, colour = "grey85"),
      axis.line = element_line(linewidth = 0.35, colour = "grey25"),
      axis.ticks = element_line(linewidth = 0.35, colour = "grey25"),
      axis.ticks.length = unit(2.5, "pt"),
      axis.text = element_text(size = base_size, colour = "grey20"),
      axis.title = element_text(size = base_size, colour = "grey20"),
      legend.position = "bottom", legend.title = element_blank(),
      legend.text = element_text(size = base_size - 1, family = fam),
      legend.key.height = unit(10, "pt"),
      legend.key.width = unit(22, "pt"),
      legend.spacing.x = unit(10, "pt"),
      legend.margin = margin(4, 0, 0, 0),
      plot.margin = margin(6, 10, 6, 6)
    )
}
percent <- function(x) paste0(x, "%")
years <- scale_x_date(expand = expansion(mult = c(0, 0.02)),
                      date_breaks = "2 years", date_labels = "%Y")

# ---- UK consumer prices ------------------------------------------------------
read_dated <- function(file) {
  x <- read.csv(file.path("paper/data", file))
  x$date <- as.Date(x$date)
  x[order(x$date), ]
}
official <- read_dated("uk_cpi.csv")
parts <- read_dated("uk_cpi_divisions.csv")
panel <- do.call(rbind, lapply(split(parts, parts$item), function(s) {
  s$price_change <- c(NA, s$index[-1] / head(s$index, -1) - 1)
  s$before <- c(NA, head(s$index, -1))
  year <- as.integer(format(s$date, "%Y"))
  december <- format(s$date, "%m") == "12"
  s$december <- s$index[december][match(year - 1, year[december])]
  s
}))
panel <- panel[panel$date >= as.Date("2015-01-01"), ]
stopifnot(all(table(panel$date) == 12), !anyNA(panel$price_change))

# Change over 12 months, in per cent, from monthly changes
over_year <- function(v) {
  c(rep(NA, 11), vapply(12:length(v), function(k) {
    100 * (prod(1 + v[(k - 11):k]) - 1)
  }, numeric(1)))
}

split_up <- ik_decompose(panel)
headline <- split_up$headline
rates <- data.frame(date = headline$date,
                    headline = over_year(headline$headline_inflation))
rates$published <- official$annual_rate[match(rates$date, official$date)]
rates$published_core <- official$core_rate[match(rates$date, official$date)]

# ---- Figure 1: contributions over 12 months ----------------------------------
# The two steps in ?ik_decompose. The basket is fixed during a year, so weights
# follow prices from December; and each month counts from the price level at its
# start, so that the contributions add up to the compounded change
over_12 <- function(x, compound = TRUE) {
  level <- c(1, cumprod(1 + x$headline$headline_inflation))
  do.call(rbind, lapply(split(x$contributions, x$contributions$item), function(s) {
    s <- s[order(s$date), ]
    value <- vapply(12:nrow(s), function(k) {
      m <- (k - 11):k
      100 * sum(s$contribution[m] * if (compound) level[m] / level[m[1]] else 1)
    }, numeric(1))
    data.frame(date = s$date[-(1:11)], item = s$item[1], value = value)
  }))
}
basket <- panel
basket$weight <- basket$weight * basket$before / basket$december
basket$weight <- basket$weight / ave(basket$weight, basket$date, FUN = sum)
yearly <- over_12(ik_decompose(basket))
added_up <- over_12(split_up, compound = FALSE)
ons_parts <- read_dated("uk_cpi_contributions.csv")
against_ons <- merge(yearly, ons_parts)
stopifnot(nrow(against_ons) == nrow(yearly), nrow(yearly) == 12 * 132)

groups <- c("Housing and fuels" = "Housing and fuels", "Food" = "Food",
            "Transport" = "Transport",
            "Restaurants and hotels" = "Restaurants and hotels",
            "Recreation" = "Recreation")
yearly$group <- ifelse(yearly$item %in% groups, yearly$item, "Seven others")
stacked <- aggregate(value ~ date + group, yearly, sum)
stacked$group <- factor(stacked$group, levels = c(groups, "Seven others"))

# Months as equal steps, so that the bars touch
month_no <- function(d) {
  as.integer(format(d, "%Y")) * 12 + as.integer(format(d, "%m")) - 1
}
fig1 <- ggplot(stacked, aes(month_no(date), value)) +
  geom_col(aes(fill = group), width = 1) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey25") +
  geom_line(data = rates[!is.na(rates$headline), ],
            aes(y = published, colour = "Published"), linewidth = 0.6) +
  scale_fill_manual(values = setNames(
    c(ok_blue, ok_orange, ok_red, ok_green, ok_purple, "grey75"),
    levels(stacked$group))) +
  scale_colour_manual(values = c("Published" = "black")) +
  scale_x_continuous(breaks = seq(2016, 2026, 2) * 12, labels = seq(2016, 2026, 2),
                     expand = expansion(mult = c(0, 0.02))) +
  scale_y_continuous(breaks = seq(0, 12, 2)) +
  labs(x = NULL, y = "Percentage points over 12 months") +
  guides(fill = guide_legend(nrow = 2, order = 1), colour = guide_legend(order = 2)) +
  theme_wp() +
  theme(legend.key.width = unit(13, "pt"), legend.text = element_text(size = 8))
save_figure("fig1_decompose.pdf", fig1, height = 3.6)

# ---- Figure 2 and table: core measures ---------------------------------------
cores <- list(
  "Trimmed mean (8%)" = ik_core(panel, "trimmed_mean", trim = 0.08),
  "Weighted median" = ik_core(panel, "weighted_median"),
  "Exclusion" = ik_core(panel, "exclusion",
                        exclude = c("Food", "Alcohol and tobacco", "Housing and fuels")),
  "Asymmetric trim (24%, 31%)" = ik_core(panel, "asymmetric_trim")
)
core_rates <- lapply(cores, function(x) over_year(x$core$core_inflation))
lines2 <- rbind(
  data.frame(date = rates$date, value = rates$headline, series = "Headline"),
  do.call(rbind, lapply(names(core_rates), function(n) {
    data.frame(date = rates$date, value = core_rates[[n]], series = n)
  }))
)
lines2 <- lines2[!is.na(lines2$value), ]
lines2$series <- factor(lines2$series, levels = unique(lines2$series))
fig2 <- ggplot(lines2, aes(date, value, colour = series, linewidth = series,
                           linetype = series)) +
  geom_line() +
  scale_colour_manual(values = setNames(
    c("grey40", ok_blue, ok_red, ok_green, ok_purple), levels(lines2$series))) +
  scale_linewidth_manual(values = setNames(c(1, .7, .7, .7, .7), levels(lines2$series))) +
  scale_linetype_manual(values = setNames(
    c("solid", "solid", "longdash", "dotdash", "dashed"), levels(lines2$series))) +
  years + scale_y_continuous(labels = percent, breaks = seq(0, 12, 2)) +
  labs(x = NULL, y = "Change over 12 months") +
  guides(colour = guide_legend(nrow = 2)) +
  theme_wp()
save_figure("fig2_core.pdf", fig2, height = 3.5)

describe <- function(name, v) {
  k <- which.max(v)
  data.frame(name = name, mean = mean(v, na.rm = TRUE), sd = sd(v, na.rm = TRUE),
             peak = max(v, na.rm = TRUE), when = format(rates$date[k], "%b %Y"),
             cor = cor(v, rates$headline, use = "complete.obs"))
}
core_table <- rbind(
  do.call(rbind, lapply(names(core_rates), function(n) describe(n, core_rates[[n]]))),
  describe("Headline", rates$headline)
)
tex <- function(x) gsub("([%&_])", "\\\\\\1", x)
rows <- sprintf("%s & %.2f & %.2f & %.2f & %s & %.3f \\\\", tex(core_table$name),
                core_table$mean, core_table$sd, core_table$peak, core_table$when,
                core_table$cor)
table_tex <- c("\\begin{tabular}{lrrrlr}", "\\toprule",
               "Measure & Mean & SD & Peak & Month of peak & Correlation \\\\",
               "\\midrule", rows[-length(rows)], "\\midrule", rows[length(rows)],
               "\\bottomrule", "\\end{tabular}")
dir.create("paper/rj/tables", showWarnings = FALSE)
writeLines(table_tex, "paper/rj/tables/compare.tex")

breadth <- ik_diffusion(panel)$diffusion
breadth_year <- tapply(breadth$diffusion_index, format(breadth$date, "%Y"), mean)

# ---- Figure 3: persistence and half-life -------------------------------------
since97 <- official[official$date >= as.Date("1997-01-01"), ]
y <- since97$annual_rate
sum_ar <- ik_persistence(y, "sum_ar")
half <- ik_persistence(y, "half_life")
root <- ik_persistence(y, "largest_root")$value
root_only <- log(0.5) / log(root)

# How sure is the half-life? Refit the model to series rebuilt from its own
# residuals, drawn at random, and take the middle 95 per cent
set.seed(1)
lagged <- embed(y, half$ar_order + 1)
refit <- lm(lagged[, 1] ~ lagged[, -1])
half_life_draws <- replicate(2000, {
  z <- head(y, half$ar_order)
  shocks <- sample(residuals(refit), length(y), replace = TRUE)
  for (k in (half$ar_order + 1):length(y)) {
    z[k] <- sum(coef(refit) * c(1, z[k - seq_len(half$ar_order)])) + shocks[k]
  }
  ik_persistence(z, "half_life", ar_order = half$ar_order)$value
})
half_life_range <- quantile(half_life_draws, c(0.025, 0.975), type = 1, names = FALSE)

response <- c(1, stats::ARMAtoMA(ar = half$ar_coefficients, lag.max = 48))
irf <- data.frame(month = 0:48,
                  value = c(response, root^(0:48)),
                  series = rep(c("Response of the fitted AR(4)",
                                 "Decay at the largest root alone"), each = 49))
irf$series <- factor(irf$series, levels = unique(irf$series))
fig3 <- ggplot(irf, aes(month, value, colour = series, linetype = series)) +
  geom_hline(yintercept = 0.5, linewidth = 0.3, colour = "grey50", linetype = "dashed") +
  geom_line(linewidth = 0.8) +
  annotate("point", x = c(half$value, root_only), y = 0.5, size = 2.4,
           colour = c(ok_blue, ok_red)) +
  annotate("text", x = c(half$value + 1, root_only - 1), y = c(0.56, 0.44),
           hjust = c(0, 1), size = 3.1, family = fam, colour = c(ok_blue, ok_red),
           label = sprintf("%.1f months", c(half$value, root_only))) +
  scale_colour_manual(values = c(ok_blue, ok_red)) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  scale_x_continuous(breaks = seq(0, 48, 12), expand = expansion(mult = c(0, 0.02))) +
  scale_y_continuous(limits = c(0, NA), breaks = seq(0, 1.25, 0.25)) +
  labs(x = "Months after the shock", y = "Effect of a shock of 1 point") +
  theme_wp()
save_figure("fig3_halflife.pdf", fig3)

# ---- Figure 4: Phillips curve ------------------------------------------------
quarter <- function(d) paste(format(d, "%Y"), quarters(d))
full <- names(which(table(quarter(official$date)) == 3))
level <- tapply(official$index, quarter(official$date), mean)[full]
stopifnot(!is.unsorted(full))
inflation_q <- 100 * (level / c(rep(NA, 4), head(level, -4)) - 1)
work <- read_dated("uk_unemployment.csv")
work$inflation <- as.numeric(inflation_q[quarter(work$date)])
work <- work[work$date >= as.Date("1997-01-01") & !is.na(work$inflation), ]
ols <- ik_phillips(work$inflation, work$value)
hac <- ik_phillips(work$inflation, work$value, robust_se = "HAC")
line <- data.frame(slope = ols$slope_estimate)
line$intercept <- mean(ols$.inflation) - line$slope * mean(ols$.slack)
fig4 <- ggplot(work, aes(value, inflation)) +
  geom_abline(data = line, aes(slope = slope, intercept = intercept),
              colour = ok_red, linewidth = 0.7) +
  geom_point(aes(fill = as.numeric(format(date, "%Y"))), shape = 21,
             colour = "white", size = 2.4, stroke = 0.3) +
  scale_fill_gradient(low = ok_sky, high = "#08306B", breaks = c(2000, 2010, 2020),
                      name = "Year") +
  scale_x_continuous(labels = percent) + scale_y_continuous(labels = percent) +
  labs(x = "Unemployment rate", y = "Inflation over the year") +
  guides(fill = guide_colourbar(barwidth = 9, barheight = 0.5,
                                title.position = "left", title.vjust = 0.9)) +
  theme_wp() +
  theme(legend.title = element_text(size = 9, family = fam, colour = "grey20"))
save_figure("fig4_phillips.pdf", fig4)

# ---- Figure 5: trend ---------------------------------------------------------
hp <- ik_trend(y, "hp", frequency = "monthly", lambda = 129600)
bn <- ik_trend(y, "beveridge_nelson", frequency = "monthly")
lines5 <- data.frame(
  date = rep(since97$date, 3),
  value = c(y, hp$trend, bn$trend),
  series = factor(rep(c("CPI inflation", "Hodrick-Prescott", "Beveridge-Nelson"),
                      each = length(y)),
                  levels = c("CPI inflation", "Hodrick-Prescott", "Beveridge-Nelson"))
)
fig5 <- ggplot(lines5[!is.na(lines5$value), ],
               aes(date, value, colour = series, linewidth = series)) +
  geom_line() +
  scale_colour_manual(values = c("grey60", ok_red, ok_blue)) +
  scale_linewidth_manual(values = c(0.9, 0.8, 0.5)) +
  scale_x_date(expand = expansion(mult = c(0, 0.02)), date_breaks = "5 years",
               date_labels = "%Y") +
  scale_y_continuous(labels = percent, breaks = seq(0, 12, 2)) +
  labs(x = NULL, y = "Change over 12 months") +
  theme_wp()
save_figure("fig5_trend.pdf", fig5)

# ---- Figure 6: is last year's inflation a good forecast? ---------------------
since05 <- official[official$date >= as.Date("2005-01-01"), ]
actual <- since05$annual_rate
last_year <- official$annual_rate[match(since05$date, official$date) - 12]
target <- rep(2, length(actual))
bias12 <- ik_forecast_eval(actual, last_year, "bias", horizon = 12)
bias1 <- ik_forecast_eval(actual, last_year, "bias")
dm12 <- ik_forecast_eval(actual, last_year, "dm", forecast2 = target, horizon = 12)
rmse <- function(f) sqrt(mean((actual - f)^2))
fig6 <- ggplot(data.frame(f = last_year, a = actual), aes(f, a)) +
  geom_abline(slope = 1, intercept = 0, linewidth = 0.4, colour = "grey50",
              linetype = "dashed") +
  geom_abline(slope = bias12$coefficients[["beta"]],
              intercept = bias12$coefficients[["alpha"]],
              colour = ok_red, linewidth = 0.8) +
  geom_point(colour = ok_blue, size = 1.6, alpha = 0.6) +
  scale_x_continuous(labels = percent) + scale_y_continuous(labels = percent) +
  labs(x = "Inflation a year earlier (the forecast)", y = "Inflation") +
  theme_wp()
save_figure("fig6_forecast.pdf", fig6)

# ---- Numbers for the paper ---------------------------------------------------
peak <- as.Date("2022-10-01")
at_peak <- function(x, value = "value") {
  x <- x[x$date == peak, ]
  setNames(x[[value]], x$item)
}
N <- list(
  version = as.character(packageVersion("inflationkit")),
  first = min(rates$date), last = max(rates$date),
  gap_month = max(abs(headline$headline_inflation -
    (official$index / c(NA, head(official$index, -1)) - 1)[
      match(headline$date, official$date)])) * 100,
  gap_year = max(abs(rates$headline - rates$published), na.rm = TRUE),
  peak_built = rates$headline[rates$date == peak],
  peak_published = rates$published[rates$date == peak],
  peak_parts = at_peak(yearly), peak_added = sum(at_peak(yearly)),
  peak_ons = at_peak(ons_parts, "points"),
  gap_ons = max(abs(against_ons$value - against_ons$points)),
  simple_parts = at_peak(added_up), simple_added = sum(at_peak(added_up)),
  core = core_table,
  published_core_peak = max(rates$published_core, na.rm = TRUE),
  published_core_when = format(rates$date[which.max(rates$published_core)], "%B %Y"),
  breadth = breadth_year,
  ar_order = half$ar_order, sum_ar = sum_ar$value, half_life = half$value,
  half_life_range = half_life_range,
  root = root, root_only = root_only,
  response_top = max(response), response_month = which.max(response) - 1,
  n_months = length(y),
  slope = ols$slope_estimate, p_ols = ols$p_values[["slack"]],
  p_hac = hac$p_values[["slack"]], n_quarters = ols$n_obs,
  first_q = quarter(min(work$date)), last_q = quarter(max(work$date)),
  fit_q = quarter(sort(work$date)[5]),   # the first four quarters are only used as lags
  hp_peak = hp$trend[since97$date == peak], bn_peak = bn$trend[since97$date == peak],
  alpha = bias12$coefficients[["alpha"]], beta = bias12$coefficients[["beta"]],
  p_bias12 = bias12$p_value, p_bias1 = bias1$p_value,
  p_dm = dm12$p_value, rmse_last = rmse(last_year), rmse_target = rmse(target),
  n_forecasts = length(actual),
  simulations = read.csv("paper/data/simulations.csv")   # from paper/simulations.R
)
saveRDS(N, "paper/rj/numbers.rds")

# ---- Claims made in words ----------------------------------------------------
only_core <- core_table[core_table$name != "Headline", ]
all_row <- core_table[core_table$name == "Headline", ]
ordered_parts <- names(sort(N$peak_parts, decreasing = TRUE))
stopifnot(
  # The month of the peak is right in the official series too
  official$date[which.max(ifelse(official$date > as.Date("2015-01-01"),
                                 official$annual_rate, NA))] == peak,
  N$gap_month < 0.11, N$gap_year < 0.13,
  # The contributions agree with the ONS's, and adding up months does not
  N$gap_ons < 0.04, abs(N$peak_added - N$peak_published) < 0.05,
  identical(names(sort(N$peak_ons, decreasing = TRUE))[1:3], ordered_parts[1:3]),
  N$peak_published - N$simple_added > 0.5,
  # All four core measures have a lower average, spread and peak
  all(only_core$mean < all_row$mean), all(only_core$sd < all_row$sd),
  all(only_core$peak < all_row$peak),
  only_core$name[which.min(only_core$peak)] == "Asymmetric trim (24%, 31%)",
  only_core$name[which.max(only_core$peak)] == "Trimmed mean (8%)",
  only_core$name[which.min(only_core$mean)] == "Asymmetric trim (24%, 31%)",
  all_row$mean - min(only_core$mean) > 0.9,
  # What drove the peak
  identical(ordered_parts[1:3], c("Housing and fuels", "Food", "Transport")),
  sum(sort(N$peak_parts, decreasing = TRUE)[1:3]) > 0.55 * sum(N$peak_parts),
  sum(sort(N$peak_parts, decreasing = TRUE)[1:3]) < 0.65 * sum(N$peak_parts),
  names(which.max(N$breadth)) == "2022",
  # Persistence
  N$ar_order == 4, N$half_life > 24, N$root_only < 12,
  # No sign of a Phillips curve
  N$p_ols > 0.5, N$p_hac > 0.5,
  # Forecasts
  N$p_bias1 < 1e-20, N$p_bias12 < 0.01, N$beta < 0.5, N$p_dm > 0.5,
  N$rmse_target < N$rmse_last
)
# ---- QR code on the last slide: opens the paper on GitHub ---------------------
png("paper/slides/figures/qrcode_paper.png", width = 800, height = 800, res = 300)
par(mar = rep(0, 4))
plot(qrcode::qr_code(paste0("https://github.com/charlescoverdale/inflationkit/",
                            "blob/main/paper/rj/RJwrapper.pdf"), ecl = "M"))
invisible(dev.off())

print(core_table)
str(N[!names(N) %in% c("core", "breadth")])
