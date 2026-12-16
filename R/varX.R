#' (Weighted) Variance and Standard Deviation
#'
#' `varX()` computes the variance of `x`, allowing the definition of
#' weights (unlike base R's [var()] function). Using the estimator
#' `ml` returns the uncorrected sample variance (which is a biased
#' estimator for the sample variance). \cr`sdX` yields the standard
#' deviation following the same logic.
#'
#' Using estimator `"unbiased"` the denominator \eqn{n - 1} is used (known
#' as "Bessel's correction") which gives an unbiased estimator of the
#' (co)variance for i.i.d. observations.\cr `"ml"` yields the biased
#' version using the denominator \eqn{n}. With frequency weights \eqn{n} is the
#' sum of the weights.
#'
#' **Winsorized variance.** With `trim > 0` the variance is computed after
#' winsorizing `x`: the \eqn{g = \lfloor \gamma n \rfloor} smallest values
#' are set to the \eqn{(g+1)}-th smallest, the \eqn{g} largest to the
#' \eqn{(g+1)}-th largest (\eqn{\gamma} = `trim`). This cuts at the same
#' positions as `meanX(x, trim = )` and [mean()], so the winsorized
#' variance is the one belonging to the trimmed mean: it enters its
#' standard error (see [meanSE()]) and Yuen's test ([lumen::yuenTTest()]).
#' It estimates the variance of the winsorized distribution, *not*
#' \eqn{\sigma^2} - under normality and `trim = 0.2` it is about
#' \eqn{0.41\,\sigma^2}. For matrices and data frames every column is
#' winsorized separately, which yields the winsorized covariance matrix
#' (and with [cov2cor()] the matrix of [winsorCor()] values).
#' `trim` and `weights` cannot be combined.
#'
#' These functions return `NA` when there is only one observation and
#' when `x` has length zero. With weights, "one observation" means a total
#' weight of at most 1.
#'
#' **Weights** are frequency (replication) weights: an observation with
#' weight 3 counts as three identical observations, and \eqn{n} is the sum
#' of the weights. Consequently the result depends on the scale of the
#' weights, not only on their ratios: equal weights reproduce the
#' unweighted result only if each equals 1. Weights of `1/3` for three
#' values add up to a single observation (result `NA`), weights of `4/3`
#' to four observations.
#'
#' Missing values are handled pairwise: with `na.rm = TRUE`, every
#' observation where `x` *or* its weight is `NA` is dropped; with
#' `na.rm = FALSE`, a missing value in either yields `NA`. Observations with
#' weight 0 are dropped in any case.
#'
#' **Note:**\verb{ } Analytic (reliability) weights, whose scale does not
#' matter, are not supported. For these see [stats::cov.wt()]
#' (`method = "unbiased"`).
#'
#' @name varX
#' @aliases varX varX.default varX.Freq sdX
#'
#' @param x a numeric vector, matrix, or data frame.
#' @param estimator determines the estimator type; if `"unbiased"` (the
#' default) then the usual unbiased estimate (using \eqn{n - 1} as denominator)
#' is returned, if `"ml"` then it is the maximum likelihood estimate for a
#' Gaussian distribution (denominator \eqn{n}).
#' @param weights non-negative numeric vector of weights the same length as
#' `x`, interpreted as frequency (replication) weights (see Details).
#' Missing weights are treated like missing values in `x`.
#' Weights are supported for vector input only.
#' @param trim the fraction (0 to < 0.5) of observations to be winsorized at
#' each end of `x` before the variance is computed. Default is `0`
#' (ordinary variance). See Details.
#' @param na.rm logical. Should missing values be removed? With weights,
#' observations are dropped if `x` or the weight is missing.
#' @param breaks breaks for calculating the variance for classified data as
#' composed by [freq()].
#' @param \dots further arguments passed to or from other methods.
#'
#' @return
#' \describe{
#'   \item{`varX()`}{a numeric scalar for vector input or a covariance
#'     matrix for a matrix or data frame.}
#'   \item{`sdX()`}{a numeric scalar containing the standard deviation.}
#' }
#' @references Becker, R. A., Chambers, J. M. and Wilks, A. R. (1988) *The
#' New S Language*.  Wadsworth & Brooks/Cole.
#'
#' @seealso [lumen::varCI()] for confidence intervals,
#' [lumen::varTest()] for tests and base R's implementations
#' [var()], [sd()], [cov()]
#'
#' @examples
#'
#' varX(1:10)                 # 9.166667
#' sdX(1:10)
#'
#' # frequency weights replicate the observations, so the result is the
#' # variance of the expanded vector c(1, 2,2, 3,3,3, 4,4,4,4, 5,5,5,5,5)
#' varX(1:5, weights=1:5)     # 1.666667
#' varX(rep(1:5, times=1:5))  # 1.666667
#'
#' # weighted Variance
#' set.seed(45)
#' (z <- as.numeric(names(w <- table(x <- sample(-10:20, size=50, replace=TRUE)))))
#' varX(z, weights=w)
#' sdX(z, weights=w)
#'
#' # check!
#' all.equal(varX(x), varX(z, weights=w))
#'
#' # missing values in x or weights are dropped pairwise
#' varX(c(1, NA, 3), weights=c(1, 1, 1))                # NA
#' varX(c(1, NA, 3), weights=c(1, 1, 1), na.rm=TRUE)    # 2
#' varX(c(1, 2, 3),  weights=c(1, NA, 1), na.rm=TRUE)   # 2
#'
#' # frequency weights depend on scale ...
#' sdX(1:3, weights=rep(1/3, 3))     # NA, total weight 1 = one observation
#' sdX(1:3, weights=rep(4/3, 3))     # 0.942809, four observations
#' # ... reliability weights do not
#' sqrt(cov.wt(cbind(1:3), wt=rep(1/3, 3))$cov)   # 1
#'
#'
#' # winsorized variance: the outlier is pulled in to the next value
#' x <- c(2.1, 2.5, 2.7, 3.0, 3.1, 3.4, 3.6, 3.9, 4.2, 25)
#' varX(x)
#' varX(x, trim = 0.1)
#' sdX(x, trim = 0.2)
#'
#' # Variance for frequency tables
#' varX(freq(as.table(c(6,16,24,25,17))),
#'           breaks=c(0, 10, 20, 30, 40, 50))
#'
#'
#' @rdname varX
#'
#' @family dispersion
#' @concept dispersion
#' @concept robust-statistics
#'
#' @export
sdX <- function (x, estimator = c("unbiased", "ml"),
                 weights = NULL, trim = 0, na.rm = FALSE, ...) {

  # classified data: everything is handled by the Freq method, the
  # arguments of which are passed through the dots (breaks= in particular)
  if (inherits(x, "Freq"))
    return(sqrt(varX(x, estimator = match.arg(estimator), ...)))

  sqrt(varX(if (is.vector(x) || is.factor(x)) x else as.double(x),
            estimator = estimator, weights = weights, trim = trim,
            na.rm = na.rm, ...))
}


#' @rdname varX
#' @export
varX <- function (x, ...)
  UseMethod("varX")



#' @rdname varX
#' @export
varX.default <- function(x, estimator = c("unbiased", "ml"),
                         weights = NULL, trim = 0, na.rm = FALSE, ...) {

  estimator <- match.arg(estimator)
  .checkTrim(trim)

  if (trim > 0 && !is.null(weights))
    stop("'trim' and 'weights' cannot be used together.")

  ## matrix / data frame: return the covariance matrix, do not subset
  ## (x[ok] would silently drop dim and turn the result into a scalar)
  if (is.matrix(x) || is.data.frame(x)) {

    if (!is.null(weights))
      stop("Weights are not supported for matrix or data frame input.")

    if (trim > 0) {
      # winsorize on the rows var() will use: complete cases with na.rm,
      # all rows otherwise. A column with NA is left alone - var() then
      # returns NA for it, as without trim.
      x <- as.matrix(x)
      if (na.rm)
        x <- x[stats::complete.cases(x), , drop = FALSE]
      for (j in seq_len(ncol(x)))
        if (!anyNA(x[, j]))
          x[, j] <- .winsorTrim(x[, j], trim)
    }

    res <- var(x, na.rm = na.rm)

    if (estimator == "ml") {
      n <- if (na.rm) sum(stats::complete.cases(x)) else nrow(x)
      res <- res * (n - 1) / n
    }

    return(res)
  }

  if (!is.numeric(x) && !is.logical(x))
    stop("Argument 'x' must be numeric.")

  # length check before any subsetting - ok & !is.na(weights) would
  # otherwise recycle a mismatched vector silently
  if (!is.null(weights) && length(weights) != length(x))
    stop("Argument 'weights' must have the same length as 'x'.")

  ## NA-Handling: drop incomplete (x, weight) pairs
  if (na.rm) {
    ok <- !is.na(x)
    if (!is.null(weights))
      ok <- ok & !is.na(weights)
    x <- x[ok]
    weights <- weights[ok]      # NULL[ok] stays NULL
  }

  ## Weights?
  if (is.null(weights)) {

    # NA without na.rm gives NA - checked here, because winsorizing needs
    # complete data
    if (trim > 0) {
      if (anyNA(x))
        return(NA_real_)
      x <- .winsorTrim(as.double(x), trim)
    }

    res <- var(x = x, na.rm = na.rm)

    if (estimator == "ml") {
      # n must be derived from x - 'ok' does not exist unless na.rm was TRUE
      n <- sum(!is.na(x))
      if (n > 0L)
        res <- res * (n - 1) / n
    }

  } else {

    # only reachable with na.rm = FALSE: missing x or weight gives NA,
    # as in var() and weighted.mean()
    if (anyNA(x) || anyNA(weights))
      return(NA_real_)
    if (any(weights < 0))
      stop("Argument 'weights' must be non-negative.")

    z <- .normWeights(x, weights, na.rm = FALSE)

    # total weight <= 1 is at most one observation; isTRUE() also catches
    # the NaN that .normWeights() returns for empty input
    if (!isTRUE(z$wsum > 1))
      return(NA_real_)

    # use z$x throughout - x and z$x need not be the same vector
    xbar <- sum(z$weights * z$x) / z$wsum
    ss   <- sum(z$weights * (z$x - xbar)^2)

    res <- ss / if (estimator == "ml") z$wsum else z$wsum - 1

  }

  return( res )

}



#' @rdname varX
#' @export
varX.Freq <- function(x, breaks, estimator = c("unbiased", "ml"), ...)  {

  estimator <- match.arg(estimator)

  if (missing(breaks))
    stop("Argument 'breaks' is required for objects of class 'Freq'.")
  if (!is.numeric(breaks) || length(breaks) != nrow(x) + 1L)
    stop("Argument 'breaks' must be numeric of length nrow(x) + 1.")

  n   <- sum(x$freq)
  if (n < 2)
    return(NA_real_)

  # class midpoints
  mid <- head(moveAvg(breaks, order = 2, align = "left"), -1)

  mu  <- sum(mid * x$perc)
  ss  <- sum((mid - mu)^2 * x$freq)

  if (estimator == "ml") ss / n else ss / (n - 1)

}
