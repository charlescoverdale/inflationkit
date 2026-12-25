#' Measure inflation persistence
#'
#' Estimates the degree of persistence in an inflation series using one of
#' three methods: sum of AR coefficients, half-life, or largest autoregressive
#' root.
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
#'     ("High persistence", "Moderate persistence", or "Low persistence").}
#' }
#'
#' @references
#' Andrews, D. W. K. and Chen, H.-Y. (1994). "Approximately Median-Unbiased
#' Estimation of Autoregressive Models." Journal of Business and Economic
#' Statistics, 12(2), 187-204.
#'
#' Marques, C. R. (2004). "Inflation Persistence: Facts or Artefacts?" ECB
#' Working Paper No. 371.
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

  # Select AR order if not provided
  if (is.null(ar_order)) {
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
      if (p == 0L) {
        val <- 0
      } else if (p == 1L) {
        rho <- ar_coefs[1]
        val <- if (rho <= 0 || rho >= 1) {
          if (rho >= 1) Inf else 0
        } else {
          -log(2) / log(abs(rho))
        }
      } else {
        # Companion matrix: dominant eigenvalue gives asymptotic decay rate
        companion <- matrix(0, p, p)
        companion[1, ] <- ar_coefs
        companion[cbind(2:p, 1:(p - 1))] <- 1
        max_eig <- max(Mod(eigen(companion, only.values = TRUE)$values))
        val <- if (max_eig <= 0 || max_eig >= 1) {
          if (max_eig >= 1) Inf else 0
        } else {
          -log(2) / log(max_eig)
        }
      }
      list(value = val, ar_coefficients = ar_coefs)
    },
    largest_root = {
      if (p == 0L) {
        val <- 0
      } else {
        # Companion form polynomial roots
        # polyroot gives roots of the characteristic polynomial z^p - phi_1 z^{p-1} - ...
        # The "largest root" persistence measure is the inverse of the smallest
        # root modulus, i.e. the largest eigenvalue of the companion matrix.
        # This gives a value in [0,1] for stationary processes.
        poly_coefs <- c(1, -ar_coefs)
        roots <- polyroot(poly_coefs)
        val <- 1 / min(Mod(roots))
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

#' Largest AR order to search over
#'
#' In simulations of AR(1), AR(2) and AR(4) series of 10 to 60 observations, a
#' fifth of the length gave the lowest error of the caps tried (a fifth, a
#' quarter, a third, a half), or within 1% of it. With a half, over a third of
#' the persistence estimates on 10 to 24 observations fell outside [-1, 1].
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
    "*" = "{x$interpretation}"
  ))
  invisible(x)
}
