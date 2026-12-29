# Data for the inflationkit paper. Writes the files in paper/data/.
#
# UK prices, basket weights and unemployment from the Office for National
# Statistics, under the Open Government Licence v3.0. Run from the package
# folder:
#   Rscript paper/get_data.R

library(ons)
last_month <- as.Date("2026-11-01")

divisions <- data.frame(
  item = c("Food", "Alcohol and tobacco", "Clothing", "Housing and fuels",
           "Household goods", "Health", "Transport", "Communication",
           "Recreation", "Education", "Restaurants and hotels", "Other"),
  index = c("D7BU", "D7BV", "D7BW", "D7BX", "D7BY", "D7BZ", "D7C2", "D7C3",
            "D7C4", "D7C5", "D7C6", "D7C7"),
  weight = c("CHZR", "CHZS", "CHZT", "CHZU", "CHZV", "CHZW", "CHZX", "CHZY",
             "CHZZ", "CJUU", "CJUV", "CJUW"),
  # What the ONS says each division added to the 12-month rate
  points = c("WUMA", "WUMB", "WUMC", "WUMD", "WUMP", "WUMQ", "WUMW", "WUMX",
             "WUNC", "WUND", "WUNE", "WUNG")
)

one <- function(id, title, ...) {
  x <- ons_get(id, ...)
  # The code must be the series it is meant to be
  stopifnot(grepl(title, attr(x, "series")$title, fixed = TRUE))
  Sys.sleep(1)
  x[x$date <= last_month, ]
}

parts <- lapply(seq_len(12), function(i) {
  no <- sprintf("%02d", i)
  price <- one(divisions$index[i], paste("CPI INDEX", no))
  basket <- one(divisions$weight[i], paste("CPI WEIGHTS", no))
  year <- match(format(price$date, "%Y"), format(basket$date, "%Y"))
  data.frame(date = price$date, item = divisions$item[i], index = price$value,
             weight = basket$value[year] / 1000)
})
write.csv(do.call(rbind, parts), "paper/data/uk_cpi_divisions.csv", row.names = FALSE)

added <- lapply(seq_len(12), function(i) {
  x <- one(divisions$points[i], "Contribution to all items annual rate")
  x <- x[x$date >= as.Date("2015-12-01"), ]
  data.frame(date = x$date, item = divisions$item[i], points = x$value)
})
write.csv(do.call(rbind, added), "paper/data/uk_cpi_contributions.csv", row.names = FALSE)

all_items <- one("D7BT", "CPI INDEX 00: ALL ITEMS")
annual <- one("D7G7", "CPI ANNUAL RATE 00: ALL ITEMS")
core <- one("DKO8", "CPI 12mth: Excluding Energy, food")
uk <- data.frame(date = all_items$date, index = all_items$value)
uk$annual_rate <- annual$value[match(uk$date, annual$date)]
uk$core_rate <- core$value[match(uk$date, core$date)]
write.csv(uk, "paper/data/uk_cpi.csv", row.names = FALSE)

unemployment <- one("MGSX", "Unemployment rate", frequency = "quarterly")
write.csv(unemployment[c("date", "value")], "paper/data/uk_unemployment.csv",
          row.names = FALSE)
