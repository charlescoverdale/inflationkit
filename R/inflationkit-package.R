#' @keywords internal
"_PACKAGE"

# cli's cli_abort(), cli_warn() and cli_inform() call rlang, which cli only suggests
#' @importFrom cli cli_abort cli_inform cli_warn cli_bullets cli_h1 cli_h2 cli_rule
#' @importFrom rlang abort
#' @importFrom grDevices rgb adjustcolor
#' @importFrom graphics plot lines points polygon axis grid legend mtext par
#'   abline barplot text rect box arrows
#' @importFrom stats lm residuals var ar cov rnorm quantile coef confint
#'   fitted predict acf na.omit embed weighted.mean median optim
#'   as.formula cor model.matrix pf pnorm pt sd setNames vcov
#' @importFrom utils tail
NULL
