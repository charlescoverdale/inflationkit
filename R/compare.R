#' Compare multiple core inflation measures
#'
#' Takes multiple `ik_core` objects and facilitates side-by-side comparison.
#' Produces summary statistics and a multi-line chart of all measures.
#'
#' @param ... One or more objects of class `"ik_core"`, as returned by
#'   [ik_core()].
#' @param labels Character vector or `NULL`. Labels for each measure. If
#'   `NULL`, labels are derived from each object's method name.
#'
#' @return An S3 object of class `"ik_comparison"` with elements:
#' \describe{
#'   \item{measures}{List of `ik_core` objects.}
#'   \item{labels}{Character vector of labels.}
#' }
#'
#' @export
#' @examples
#' data <- ik_sample_data("components")
#' core_tm <- ik_core(data, method = "trimmed_mean")
#' core_wm <- ik_core(data, method = "weighted_median")
#' core_ex <- ik_core(data, method = "exclusion", exclude = c("Food", "Transport"))
#'
#' comp <- ik_compare(core_tm, core_wm, core_ex)
#' print(comp)
#' plot(comp)
ik_compare <- function(..., labels = NULL) {
  measures <- list(...)

  if (length(measures) == 0L) {
    cli_abort("At least one {.cls ik_core} object must be provided.")
  }

  for (i in seq_along(measures)) {
    if (!inherits(measures[[i]], "ik_core")) {
      cli_abort(
        "Argument {i} is not an {.cls ik_core} object."
      )
    }
  }

  if (is.null(labels)) {
    labels <- vapply(measures, function(m) {
      switch(m$method,
        trimmed_mean = paste0("Trimmed Mean (", m$trim * 100, "%)"),
        weighted_median = "Weighted Median",
        exclusion = paste0("Exclusion (", paste(m$exclude, collapse = ", "), ")"),
        asymmetric_trim = paste0("Asymmetric Trim (", m$trim_lower * 100, "%-", m$trim_upper * 100, "%)")
      )
    }, character(1))
  }

  if (length(labels) != length(measures)) {
    cli_abort(
      "{.arg labels} must have the same length as the number of measures ({length(measures)})."
    )
  }

  same <- vapply(measures, function(m) {
    identical(as.character(m$core$date), as.character(measures[[1L]]$core$date))
  }, logical(1))
  if (!all(same)) {
    cli_warn(
      "The measures cover different periods, so their averages are not like for like."
    )
  }

  structure(
    list(
      measures = measures,
      labels = labels
    ),
    class = "ik_comparison"
  )
}

#' @export
print.ik_comparison <- function(x, ...) {
  cli_h1("Core Inflation Comparison")

  cli_h2("Summary Statistics")

  for (i in seq_along(x$measures)) {
    m <- x$measures[[i]]
    mean_val <- mean(m$core$core_inflation, na.rm = TRUE)
    sd_val <- sd(m$core$core_inflation, na.rm = TRUE)
    cli_bullets(c(
      "*" = "{x$labels[i]}: mean = {fmt_pct(mean_val)}, SD = {round(sd_val, 5)}"
    ))
  }

  # Headline for reference
  hl_mean <- mean(x$measures[[1]]$headline$headline, na.rm = TRUE)
  cli_bullets(c(
    "*" = "Headline: mean = {fmt_pct(hl_mean)}"
  ))

  invisible(x)
}

#' @export
plot.ik_comparison <- function(x, ...) {
  n_measures <- length(x$measures)
  headline <- x$measures[[1]]$headline$headline
  values <- unlist(lapply(x$measures, function(m) m$core$core_inflation))

  cols <- rep_len(
    c("#2166AC", "#B2182B", "#4DAF4A", "#984EA3", "#FF7F00", "#A65628",
      "#F781BF", "#999999"),
    n_measures
  )

  all_dates <- do.call(c, lapply(x$measures, function(m) m$core$date))

  old_par <- par(mar = c(4, 4, 3, 1))
  on.exit(par(old_par))
  chart_frame(
    date_position(all_dates), c(values, headline), list(...),
    time = all_dates, n_legend = 0.8 * (n_measures + 1),
    xlab = "Date", ylab = "Inflation",
    main = "Core Inflation Measures Comparison"
  )
  lines(date_position(x$measures[[1]]$core$date, all_dates), headline,
        col = "grey60", lwd = 1.5)
  for (i in seq_along(x$measures)) {
    m <- x$measures[[i]]
    lines(date_position(m$core$date, all_dates), m$core$core_inflation,
          col = cols[i], lwd = 2)
  }
  legend(
    "topright",
    legend = c("Headline", x$labels),
    col = c("grey60", cols),
    lwd = c(1.5, rep(2, n_measures)),
    bty = "n",
    cex = 0.8
  )

  invisible(x)
}
