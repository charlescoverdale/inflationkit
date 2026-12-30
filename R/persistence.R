#' Measure inflation persistence
#'
#' Estimates the degree of persistence in an inflation series using one of
#' three methods: sum of AR coefficients, half-life, or largest autoregressive
#' root.
#'
#' The half-life is the time after which the effect of a unit shock stays below
#' one half (Marques, 2004). It is read from the impulse response of the fitted
#' autoregression, with the crossing placed between two periods by assuming
#' geometric decay. For an AR(1) that is `-log(2) / log(abs(rho))`. For higher
#' orders it can be far from the figure the largest root alone would give. It is
#' `Inf` if the largest root is 1 or more.
#'
#' The coefficients are ordinary least squares, which is biased downwards in
#' short samples: with 80 observations and a true AR(1) coefficient of 0.90 the
#' average estimate is about 0.85. Andrews and Chen (1994) give an approximately
#' median-unbiased estimator, which this function does not use.
#'
#' @param x Numeric vector. An inflation time series.
#' @param method Character. One of `"sum_ar"`, `"half_life"`, or
#'   `"largest_root"`.
#' @param ar_order Integer or `NULL`. The AR order to fit. If `NULL`, order is
#'   selected automatically using the information criterion specified by `ic`.
#'   The fit must leave residual degrees of freedom, so `ar_order` can be at
#'   most `(length(x) - 2) / 2`.
#' @param max_order Integer. Maximum AR order to consider when selecting
#'   automatically. Default `12`, and never more than a fifth of the series
#'   length: longer searches on short series pick orders that fit noise. Every
#'   order is compared on the same observations (those left after the first
#'   `max_order`), and the chosen order is then refitted on all it can use.
#' @param ic Character. Information criterion for order selection: `"bic"` or
#'   `"aic"`. Default `"bic"`.
#'
#' @return An S3 object of class `"ik_persistence"` with elements:
#' \describe{
#'   \item{value}{Numeric. The persistence measure.}
#'   \item{method}{Character. The method used.}
#'   \item{ar_order}{Integer. The AR order fitted.}
#'   \item{ar_coefficients}{Numeric vector. The estimated AR coefficients.}
#'   \item{interpretation}{Character. A plain-language interpretation
#'     ("High persistence", "Moderate persistence", or "Low persistence"). The
#'     cut-offs, given in the text, are rules of thumb without a source. They take
#'     no account of whether the data are monthly, quarterly or annual, and they
#'     differ between the methods: an AR(1) with a coefficient of 0.82 is "high" by
#'     the sum, "moderate" by the root and "low" by the half-life. Report `value`.}
#' }
#'
#' @references
#' Andrews, D. W. K. and Chen, H.-Y. (1994). "Approximately Median-Unbiased
#' Estimation of Autoregressive Models." Journal of Business and Economic
#' Statistics, 12(2), 187-204. \doi{10.1080/07350015.1994.10510007}
#'
#' Marques, C. R. (2004). "Inflation Persistence: Facts or Artefacts?" ECB
#' Working Paper No. 371.
#' <https://www.ecb.europa.eu/pub/pdf/scpwps/ecbwp371.pdf>
#'
#' @export
#' @examples
#' data <- ik_sample_data("headline")
#' p <- ik_persistence(data$inflation, method = "sum_ar")
#' print(p)
#'
#' p_hl <- ik_persistence(data$inflation, method = "half_life")
#' print(p_hl)
ik_persistence <- function(x,
                           method = c("sum_ar", "half_life", "largest_root"),
                           ar_order = NULL,
                           max_order = 12L,
                           ic = c("bic", "aic")) {
  method <- match.arg(method)
  ic <- match.arg(ic)
  validate_numeric_vector(x, "x")

  if (length(x) < 10L) {
    cli_abort("{.arg x} must have at least 10 observations.")
  }
  if (length(unique(x)) == 1L) {
    cli_abort("{.arg x} is constant, so its persistence is undefined.")
  }

  # Select AR order if not provided
  if (is.null(ar_order)) {
    validate_positive_integer(max_order, "max_order")
    cap <- .cap_ar_order(length(x), max_order)
    if (!missing(max_order) && max_order > cap) {
      cli_inform(
        "{.arg max_order} reduced from {max_order} to {cap}, a fifth of the {length(x)} observations."
      )
    }
    p <- .select_ar_order(x, max_order = cap, ic = ic)
  } else {
    validate_positive_integer(ar_order, "ar_order")
    # length(x) - p rows for p + 1 coefficients
    if (length(x) < 2 * ar_order + 2) {
      cli_abort(
        "{.arg ar_order} = {ar_order} needs at least {2 * ar_order + 2} observations, not {length(x)}."
      )
    }
    p <- ar_order
  }

  # Fit AR(p) model
  ar_coefs <- .fit_ar(x, p)

  # Compute persistence measure
  result <- switch(method,
    sum_ar = {
      val <- sum(ar_coefs)
      list(value = val, ar_coefficients = ar_coefs)
    },
    half_life = {
      val <- .half_life(ar_coefs)
      list(value = val, ar_coefficients = ar_coefs)
    },
    largest_root = {
      if (p == 0L) {
        val <- 0
      } else {
        val <- .largest_root(ar_coefs)
      }
      list(value = val, ar_coefficients = ar_coefs)
    }
  )

  # Interpretation
  interpretation <- if (method == "half_life") {
    if (result$value > 12) {
      "High persistence (half-life > 12 periods)"
    } else if (result$value > 4) {
      "Moderate persistence (half-life 4 to 12 periods)"
    } else {
      "Low persistence (half-life < 4 periods)"
    }
  } else if (method == "sum_ar") {
    if (result$value > 0.8) {
      "High persistence (sum of AR coefficients > 0.8)"
    } else if (result$value > 0.5) {
      "Moderate persistence (sum of AR coefficients 0.5 to 0.8)"
    } else {
      "Low persistence (sum of AR coefficients < 0.5)"
    }
  } else {
    if (result$value > 0.9) {
      "High persistence (largest root > 0.9)"
    } else if (result$value > 0.7) {
      "Moderate persistence (largest root 0.7 to 0.9)"
    } else {
      "Low persistence (largest root < 0.7)"
    }
  }

  structure(
    list(
      value = result$value,
      method = method,
      ar_order = p,
      ar_coefficients = result$ar_coefficients,
      interpretation = interpretation
    ),
    class = "ik_persistence"
  )
}

#' Largest eigenvalue of the companion matrix, in absolute value
#' @noRd
.largest_root <- function(phi) max(Mod(.ar_roots(phi)))

.ar_roots <- function(phi) {
  p <- length(phi)
  companion <- matrix(0, p, p)
  companion[1L, ] <- phi
  if (p > 1L) companion[cbind(2:p, 1:(p - 1L))] <- 1
  eigen(companion, only.values = TRUE)$values
}

#' Half-life of a unit shock, from the impulse response
#'
#' The last period in which the response is at least one half, plus the
#' fraction of a period to the crossing if the decay between that period and
#' the next is geometric. For an AR(1) this is -log(2) / log(abs(phi)).
#' @noRd
.half_life <- function(phi) {
  if (all(phi == 0)) return(0)
  root <- .largest_root(phi)
  if (root >= 1) return(Inf)
  # By then the slowest root has shrunk a shock to a millionth
  n <- ceiling(log(1e-6) / log(root)) + 10 * length(phi)
  if (n > 1e6) return(Inf)
  # Element k + 1 is the response k periods after the shock
  r <- abs(as.numeric(stats::filter(c(1, numeric(n)), phi, method = "recursive")))
  last <- max(which(r >= 0.5))
  if (r[last + 1L] == 0) return(last - 1)
  last - 1 + log(r[last] / 0.5) / log(r[last] / r[last + 1L])
}

#' Largest AR order to search over
#'
#' In simulations of AR(1), AR(2) and AR(4) series of 10 to 60 observations, a
#' fifth of the length gave the lowest error of the caps tried (a fifth, a
#' quarter, a third, a half), or within 1% of it. With a half, over a third of
#' the persistence estimates on 10 to 24 observations fell outside -1 to 1.
#' @noRd
.cap_ar_order <- function(n, max_order = 12L) {
  max(1L, min(as.integer(max_order), n %/% 5L))
}

#' @noRd
.select_ar_order <- function(x, max_order, ic) {
  # Same rows for every order: criteria from different samples are not
  # comparable, and their ranking changes with the units of x
  lags <- embed(x, max_order + 1L)
  y <- lags[, 1L]
  n_eff <- length(y)

  ic_vals <- vapply(seq_len(max_order), function(p) {
    rss <- sum(residuals(lm(y ~ lags[, 1L + seq_len(p)]))^2)
    k <- p + 1L  # p coefficients + intercept
    penalty <- if (ic == "bic") log(n_eff) else 2
    n_eff * log(rss / n_eff) + k * penalty
  }, numeric(1))

  which.min(ic_vals)
}

#' @noRd
.fit_ar <- function(x, p) {
  if (p == 0L) return(numeric(0))

  n <- length(x)
  if (n <= p) {
    cli_abort("Series too short for AR({p}) model.")
  }

  # Build design matrix
  y <- x[(p + 1):n]
  X <- matrix(NA_real_, nrow = length(y), ncol = p)
  for (j in seq_len(p)) {
    X[, j] <- x[(p + 1 - j):(n - j)]
  }

  fit <- lm(y ~ X)
  coefs <- unname(coef(fit)[-1])  # Exclude intercept
  coefs[is.na(coefs)] <- 0
  coefs
}

#' @export
print.ik_persistence <- function(x, ...) {
  cli_h1("Inflation Persistence")

  method_label <- switch(x$method,
    sum_ar = "Sum of AR Coefficients",
    half_life = "Half-Life",
    largest_root = "Largest Autoregressive Root"
  )

  cli_bullets(c(
    "*" = "Method: {method_label}",
    "*" = "AR order: {x$ar_order}",
    "*" = "Persistence value: {round(x$value, 4)}",
    "*" = "{x$interpretation}, by a rule of thumb"
  ))
  invisible(x)
}
