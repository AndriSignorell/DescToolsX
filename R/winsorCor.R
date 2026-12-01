#' Winsorized and Percentage Bend Correlation
#'
#' Two robust alternatives to Pearson's correlation that limit the
#' influence of outlying values in either variable: the winsorized
#' correlation and the percentage bend correlation.
#'
#' @details
#' **Winsorized correlation** (`winsorCor()`). Both variables are
#' winsorized separately - in each, the \eqn{g = \lfloor\gamma n\rfloor}
#' smallest values are set to the \eqn{(g+1)}-th smallest and the \eqn{g}
#' largest to the \eqn{(g+1)}-th largest, \eqn{\gamma} = `trim` - and
#' Pearson's correlation of the winsorized pairs is returned. With
#' `trim = 0` this is Pearson's correlation. The winsorized covariance
#' matrix of several variables is `varX(x, trim = )`, so
#' `cov2cor(varX(m, trim = 0.2))` gives the whole correlation matrix.
#'
#' **Percentage bend correlation** (`percBendCor()`, Wilcox 1994). Each
#' variable is centered at its percentage bend location and scaled by
#' \eqn{\hat\omega}, the \eqn{\lfloor(1-\beta)n\rfloor}-th smallest
#' absolute deviation from the median; the standardized values are then
#' clipped to \eqn{[-1, 1]} and correlated:
#' \deqn{r_{pb} = \frac{\sum a_i b_i}{\sqrt{\sum a_i^2 \sum b_i^2}}.}
#' `beta` controls the bend: larger values give more resistance and less
#' efficiency under normality. `beta = 0.2` (the default) is Wilcox's
#' recommendation; values above 0.5 are not sensible.
#'
#' Neither coefficient estimates Pearson's \eqn{\rho} in general; each
#' estimates its own population analogue, which is zero under
#' independence and which coincides with \eqn{\rho} only in special
#' cases.
#'
#' **Confidence intervals** are obtained by resampling pairs (Wilcox
#' 2022, sec. 9.3), as no reliable analytic interval exists. The default
#' is the percentile interval; further arguments passed through `...`:
#' \describe{
#'   \item{`R`}{number of bootstrap replicates (default `999`)}
#'   \item{`type`}{interval type: `"perc"` (default), `"basic"`,
#'     `"norm"` or `"bca"`}
#'   \item{`parallel`, `ncpus`}{as in [boot::boot()]}
#' }
#' A test of independence can be based on
#' \eqn{T = r\sqrt{(n-2)/(1-r^2)}}, which is approximately \eqn{t_{n-2}}
#' for `percBendCor()` and \eqn{t_{h-2}}, \eqn{h = n - 2g}, for
#' `winsorCor()` (Wilcox 2022, sec. 9.3).
#'
#' @param x,y numeric vectors of the same length.
#' @param conf.level confidence level of the interval. If set to `NA`
#'   (the default), only the point estimate is returned.
#' @param sides character string specifying the sidedness of the confidence
#'   interval (one of `"two.sided"` (default), `"left"` or `"right"`). See
#'   [ConfidenceIntervals()]. The open side is \eqn{\pm 1}.
#' @param trim the fraction (0 to < 0.5) of observations winsorized at each
#'   end of `x` and of `y`. Default `0.2`.
#' @param beta the bend constant in \eqn{[0, 0.5]}, default `0.2`.
#' @param na.rm logical. Should incomplete pairs be removed? Defaults to
#'   `FALSE`, in which case a missing value gives `NA`.
#' @param ... arguments for the bootstrap, see Details.
#'
#' @return if `conf.level = NA`, a numeric scalar. Otherwise a named
#' numeric vector with elements `est`, `lci` and `uci`.
#' The result is `NA` if fewer than three complete pairs are available or
#' if one variable is constant after winsorizing (resp. bending).
#'
#' @section Random number generation:
#' Confidence intervals resample and therefore advance R's global random
#' number generator. Call [base::set.seed()] beforehand for reproducible
#' intervals.
#'
#' @references
#' Wilcox, R. R. (1994) The percentage bend correlation coefficient.
#' *Psychometrika*, 59, 601-616.
#'
#' Wilcox, R. R. (2022) *Introduction to Robust Estimation and Hypothesis
#' Testing*, 5th ed. Academic Press.
#'
#' @seealso [pearsonCor()], [spearmanCor()], [varX()] for the winsorized
#'   covariance matrix, [bedrock::winsorize()]
#'
#' @examples
#' set.seed(4)
#' x <- rnorm(30)
#' y <- x + rnorm(30)
#' y[30] <- -15                 # one wild value
#'
#' pearsonCor(x, y)             # dragged down by a single pair
#' winsorCor(x, y)
#' percBendCor(x, y)
#'
#' # bootstrap intervals
#' set.seed(1)
#' winsorCor(x, y, conf.level = 0.95, R = 499)
#' percBendCor(x, y, conf.level = 0.95, R = 499)
#'
#' # winsorized correlation matrix
#' cov2cor(varX(swiss, trim = 0.2))
#'
#' @family assoc.continuous
#' @concept correlation
#' @concept association-measure
#' @concept robust-statistics
#' @export
winsorCor <- function(x, y,
                      conf.level = NA,
                      sides = c("two.sided", "left", "right"),
                      trim = 0.2,
                      na.rm = FALSE, ...) {

  sides <- match.arg(sides)
  .checkTrim(trim)

  .robustCor(x, y, conf.level = conf.level, sides = sides, na.rm = na.rm,
             stat = function(x, y) .winCor(x, y, trim), dots = list(...))
}


#' @rdname winsorCor
#' @export
percBendCor <- function(x, y,
                        conf.level = NA,
                        sides = c("two.sided", "left", "right"),
                        beta = 0.2,
                        na.rm = FALSE, ...) {

  sides <- match.arg(sides)

  if (!is.numeric(beta) || length(beta) != 1L || is.na(beta) ||
      beta < 0 || beta > 0.5)
    stop("'beta' must be a single number in [0, 0.5]", call. = FALSE)

  .robustCor(x, y, conf.level = conf.level, sides = sides, na.rm = na.rm,
             stat = function(x, y) .pbCor(x, y, beta), dots = list(...))
}



# == internal helper functions ================================================

.winCor <- function(x, y, trim) {
  xw <- .winsorTrim(x, trim)
  yw <- .winsorTrim(y, trim)
  # cor() would warn on a constant vector; undefined is NA here
  if (stats::sd(xw) == 0 || stats::sd(yw) == 0)
    return(NA_real_)
  stats::cor(xw, yw)
}


# common frame of winsorCor() and percBendCor(): checks, NA handling,
# point estimate, bootstrap interval
.robustCor <- function(x, y, conf.level, sides, na.rm, stat, dots) {

  checkConfLevel(conf.level)
  if (!is.na(conf.level) && sides != "two.sided" && conf.level <= 0.5)
    stop("one-sided intervals require 'conf.level' > 0.5", call. = FALSE)

  if (!is.numeric(x) || !is.numeric(y))
    stop("'x' and 'y' must be numeric vectors", call. = FALSE)
  if (length(x) != length(y))
    stop("'x' and 'y' must have the same length", call. = FALSE)

  # bootstrap arguments are validated even when no interval is asked for,
  # so a misspelled argument does not slip through silently
  nms <- names(dots)
  if (length(dots) && (is.null(nms) || any(!nms %in% .bootArgNames)))
    stop("unused argument(s) in '...': only R, type, parallel and ncpus ",
         "are accepted", call. = FALSE)

  naOut <- function()
    if (is.na(conf.level)) NA_real_
    else c(est = NA_real_, lci = NA_real_, uci = NA_real_)

  miss <- is.na(x) | is.na(y)
  if (any(miss)) {
    if (!isTRUE(na.rm))
      return(naOut())
    x <- x[!miss]
    y <- y[!miss]
  }

  if (length(x) < 3L)
    return(naOut())

  x <- as.double(x)
  y <- as.double(y)

  est <- stat(x, y)

  if (is.na(conf.level))
    return(est)

  if (is.na(est))
    return(naOut())

  # two-sided at the adjusted level, applySides() opens the other side
  confAdj <- if (sides == "two.sided") conf.level else 2 * conf.level - 1

  ci <- .bootCorCI(x, y, stat, conf = confAdj, dots = dots)

  c(est = est, applySides(ci, sides, lo = -1, hi = 1))
}
