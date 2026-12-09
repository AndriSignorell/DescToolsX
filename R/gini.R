
#' Gini Coefficient
#'
#' Computes the Gini coefficient, a widely used measure of inequality,
#' optionally with bootstrap confidence intervals.
#'
#' The Gini coefficient ranges from 0 (perfect equality) to 1 (maximal
#' inequality). For finite samples, the uncorrected estimator is biased;
#' setting `unbiased = TRUE` applies a standard correction factor.
#'
#' Weights are interpreted as frequency weights by default: a weight of 3 stands
#' for three observations of the same value, and estimate and interval are
#' those of the expanded data. With `weightType = "sampling"` they are sampling
#' weights, as in an extrapolation: the observation represents three units of
#' the population. Then only the proportions of the weights matter. For the
#' interval the observations are resampled together with their weights, and
#' the sample size in the bias correction is Kish's effective one. Taking
#' sampling weights for frequencies yields far too narrow intervals.
#'
#' Confidence intervals are obtained via bootstrap resampling using the
#' \pkg{boot} package. The default interval type is bias-corrected and
#' accelerated ("bca"), or the percentile interval ("perc") if there are more
#' observations than replicates.
#'
#' @param x numeric vector of non-negative values.
#' 
#' @param conf.level confidence level of the interval. If set to `NA`
#'   (the default), only the point estimate is returned.
#' @param sides character string specifying the sidedness of the confidence
#'   interval (one of `"two.sided"` (default), `"left"` or
#'   `"right"`). See [ConfidenceIntervals()].
#'
#' @param unbiased logical; whether to apply the small-sample bias
#' correction factor \eqn{n/(n-1)}, with \eqn{n} the sum of the frequency
#' weights, or the effective sample size
#' \eqn{(\sum w)^2/\sum w^2} for sampling weights. For unweighted data this is the usual
#' \eqn{1/(1 - \sum w_i^2)}.
#' @param weights optional non-negative numeric vector with the same length as
#' `x`.
#' @param weightType the meaning of the weights, one of `"frequency"` (default)
#' or `"sampling"`. Without weights it is irrelevant. Frequencies must be
#' whole numbers, unless `unbiased = FALSE`; the interval is then of type
#' `"perc"` by default, and `"bca"` is not available.
#' @param na.rm logical; whether to remove missing values before computation.
#' Defaults to `FALSE`, in which case a missing value gives `NA`.
#' @param \dots additional arguments passed to the bootstrap procedure:
#'   \describe{
#'     \item{`type`}{confidence interval type, see Details}
#'     \item{`R`}{number of bootstrap replications (default 999)}
#'     \item{`parallel`}{parallelization mode (`"no"`,
#'       `"multicore"`, or `"snow"`)}
#'     \item{`ncpus`}{number of CPUs}
#'   }
#'
#' @return if `conf.level = NA`, a numeric scalar. Otherwise a named
#' numeric vector with elements:
#' \describe{
#'   \item{`est`}{point estimate of the Gini coefficient.}
#'   \item{`lci`}{lower confidence interval bound.}
#'   \item{`uci`}{upper confidence interval bound.}
#' }
#'
#' @details
#' The implementation uses a numerically stable formulation based on the Lorenz
#' curve:
#'
#' \deqn{
#' G = \frac{1}{\mu} \sum_i w_i x_i (2F_i - 1)
#' }
#'
#' where \eqn{F_i} are midpoints of cumulative weights and \eqn{\mu} is the
#' weighted mean.
#'
#' @examples
#' x <- c(10, 20, 30, 40)
#' gini(x)
#'
#' # weighted example
#' gini(c(10, 0), weights = c(2, 3))
#'
#' # with confidence interval
#' gini(x, conf.level = 0.95, R = 499)
#'
#' @details
#' `sides` names the side on which the finite bound lies: `"left"`
#' yields an interval bounded below, `"right"` one bounded above. The
#' coefficient is bounded, so the open side is reported at the range
#' boundary (0 or 1) rather than as \eqn{\pm\infty} (design_rules.md 4.1).
#'
#' @section Random number generation:
#' A confidence level triggers a bootstrap and therefore advances R's
#' global random number generator. Call [base::set.seed()]
#' beforehand for reproducible intervals.
#'
#' @family inequality
#' @concept inequality
#' @concept concentration-index
#' @export
gini <- function(x, 
                 conf.level = NA,
                 sides = c("two.sided", "left", "right"),
                 unbiased = TRUE,
                 weights = NULL,
                 na.rm = FALSE,
                 ...,
                 weightType = c("frequency", "sampling")) {
  
  # --- arguments ---
  # checked up front: conf.level used to be read by is.na() unchecked, and
  # sides was matched only when an interval was requested
  # a vector of NA only is logical, but not a wrong argument
  if (is.logical(x) && all(is.na(x))) x <- as.numeric(x)
  if (!is.numeric(x))
    stop("'x' must be numeric")
  checkConfLevel(conf.level)
  sides <- match.arg(sides)
  weightType <- match.arg(weightType)
  checkFlag(unbiased)
  checkFlag(na.rm)
  if (!is.na(conf.level) && sides != "two.sided" && conf.level <= 0.5)
    stop("'conf.level' must exceed 0.5 for a one-sided interval")

  naRes <- if (is.na(conf.level)) NA_real_
           else c(est = NA_real_, lci = NA_real_, uci = NA_real_)

  # --- weights ---
  isWeighted <- !is.null(weights)
  if (!isWeighted) {
    weights <- rep_len(1, length(x))
  } else if (!(is.numeric(weights) || all(is.na(weights))) || length(weights) != length(x)) {
    # a shorter vector was indexed past its end after order(x) and the
    # NAs travelled into the sums
    stop("'weights' must be a numeric vector of the same length as 'x'")
  }
  
  # --- checks, before any missing value is dealt with ---
  if (any(x < 0, na.rm = TRUE))
    stop("x must be non-negative")

  if (any(is.infinite(x)) || any(is.infinite(weights)))
    stop("'x' and 'weights' must be finite")

  if (any(weights < 0, na.rm = TRUE))
    stop("weights must be non-negative")

  # n/(n - 1) with n the sum of the weights is a sample size correction only
  # if the weights are counts: gini(c(0, 1), weights = c(0.6, 0.6)) gave 3
  isFreq  <- isWeighted && weightType == "frequency"
  isWhole <- .isWhole(weights)
  if (isFreq && unbiased && !isWhole)
    stop("frequency weights must be whole numbers for 'unbiased = TRUE'; ",
         "use weightType = \"sampling\" for sampling weights")

  # accepted as whole is computed as whole: c(1, 1e-9) is one observation,
  # with no n - 1 of a billionth to divide by
  if (isFreq && isWhole)
    weights <- round(weights)

  # --- NA handling ---
  if (na.rm) {
    keep <- !is.na(x) & !is.na(weights)
    x <- x[keep]
    weights <- weights[keep]
  }
  
  # suite rule: NA, as mean() gives. The sum is 0 also if nothing is left.
  if (anyNA(x) || anyNA(weights) || sum(weights) == 0)
    return(naRes)

  # without weight, not there: a resample of such rows only has no Gini
  keep    <- weights > 0
  x       <- x[keep]
  weights <- weights[keep]
  
  
  # --- core gini ---
  .giniCore <- function(x, w, unbiased = FALSE) {

    o <- order(x)
    x <- x[o]
    w <- w[o]

    wsum <- sum(w)

    # no spread, not even by rounding
    k <- range(x[w > 0])
    if (k[1L] == k[2L] && (!unbiased || weightType == "sampling" || wsum > 1))
      return(0)

    wn <- w / wsum

    cw <- cumsum(wn)
    # 'F' as a local name shadows the base alias for FALSE
    midF <- cw - wn / 2

    mu <- sum(wn * x)

    if (mu == 0)
      return(0)

    G <- sum(wn * x * (2 * midF - 1)) / mu

    # The correction used to be 1/(1 - sum(wn^2)) on the NORMALIZED
    # weights, which makes it depend on how the sample is expressed
    # rather than on its size: gini(c(10, 0), weights = c(2, 3)) gave
    # 1.25 - outside [0, 1] - while the equivalent replicated vector
    # c(0,0,0,10,10) gave 0.75. Weights are documented as frequency
    # weights, so the effective sample size is their sum, and n/(n-1)
    # reproduces the old (correct) value for unweighted data exactly.
    if (unbiased && weightType == "frequency") {
      if (wsum <= 1)
        stop("the bias correction needs an effective sample size above 1")
      G <- G * wsum / (wsum - 1)
    } else if (unbiased) {
      nEff <- 1 / sum(wn^2)
      # tiny samples with unequal weights can overshoot
      G <- if (nEff > 1) min(1, G * nEff / (nEff - 1)) else NA_real_
    }

    G
  }
  
  
  # --- no CI ---
  if (is.na(conf.level)) {
    return(.giniCore(x, weights, unbiased = unbiased))
  }
  
  
  # --- CI ---
  confAdj <- if (sides != "two.sided") 2 * conf.level - 1 else conf.level
  
  dots <- list(...)

  # Frequencies: the units are drawn, not the rows
  if (isFreq && sum(weights) < 1)
    stop("the sum of frequency weights must be at least 1 for an interval")

  if (isFreq && sum(weights) > .Machine$integer.max)
    stop("the sum of weights is too large for frequency weights; ",
         "use weightType = \"sampling\" for sampling weights")

  if (isFreq && !isWhole)
    warning("non-integer weights are used as frequencies; ",
            "use weightType = \"sampling\" for sampling weights",
            call. = FALSE)

  boot_args <- .extractBootArgs(
    dots,
    default = if (isFreq && !isWhole) "perc" else "bca",
    n       = if (isFreq) sum(weights) else length(x))

  if (isFreq && boot_args$type == "bca") {
    # needs the influence of every unit, hence the expanded data
    if (!isWhole)
      stop("type = \"bca\" needs integer frequency weights")
    x       <- rep.int(x, round(weights))
    weights <- rep_len(1, length(x))
    isFreq  <- FALSE
  }

  boot.fun <- if (isFreq)
    # the same for all other types, without expanding: the number of units
    # with a given value is multinomial
    boot::boot(
      data = weights,
      statistic = function(w) .giniCore(x, w, unbiased),
      R = boot_args$R,
      sim = "parametric",
      ran.gen = function(w, mle)
        as.vector(stats::rmultinom(1L, floor(sum(w)), w)),
      parallel = boot_args$parallel,
      ncpus = boot_args$ncpus)
  else
    boot::boot(
      data = x,
      statistic = function(z, i) .giniCore(z[i], weights[i], unbiased),
      R = boot_args$R,
      parallel = boot_args$parallel,
      ncpus = boot_args$ncpus)

  # no spread in the replicates: the interval is a point, boot.ci() has none
  if (all(boot.fun$t == boot.fun$t0))
    return(c(est = unname(boot.fun$t0),
             applySides(rep(unname(boot.fun$t0), 2L), sides, lo = 0, hi = 1)))

  ci <- boot::boot.ci(
    boot.fun,
    conf = confAdj,
    type = boot_args$type,
    L    = .bootInfluence(boot.fun, boot_args$type)
  )
  
  # ci[[4]] happens to be the first interval component, but naming it is
  # both clearer and safe if boot.ci ever gains a component
  ciMat <- ci[[switch(boot_args$type,
                      norm = "normal", basic = "basic", stud = "student",
                      perc = "percent", bca = "bca")]]

  bounds <- if (boot_args$type == "norm") ciMat[2:3] else ciMat[4:5]

  # Gini is bounded, so the interval is clamped to [0, 1] and the open
  # side of a one-sided interval goes to the range boundary.
  c(est = unname(boot.fun$t0),
    applySides(unname(bounds), sides, lo = 0, hi = 1))
}


# == internal helper functions ==============================================

# whole numbers up to rounding; missing values are none of its business
#' @noRd
.isWhole <- function(x)
  all(abs(x - round(x)) <= 1e-8 * pmax(1, abs(x)), na.rm = TRUE)
