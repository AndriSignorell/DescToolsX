#' Pooled Quantiles from Group-Specific Quantiles
#'
#' Estimates quantiles of a mixture distribution from group-specific
#' quantiles and sample sizes, assuming a piecewise uniform distribution
#' between consecutive quantiles and allowing for point masses at repeated
#' quantiles.
#'
#' For each group \eqn{i}, a distribution function \eqn{\hat F_i} is
#' reconstructed from the reported quantiles: the probability mass
#' \eqn{p_{j+1} - p_j} is spread uniformly over \eqn{[q_{ij}, q_{i,j+1}]},
#' or placed as a point mass if \eqn{q_{ij} = q_{i,j+1}}. The pooled
#' distribution is the mixture
#' \deqn{\hat F(x) = \sum_i \frac{n_i}{\sum_j n_j} \hat F_i(x),}
#' and the pooled quantile is its generalised inverse
#' \eqn{\hat Q(\alpha) = \inf\{x : \hat F(x) \ge \alpha\}}. Since
#' \eqn{\hat F} is piecewise linear between the union of all knots, the
#' inversion is analytical; no root finding or simulation is involved.
#'
#' The first and last element of \code{p} must be 0 and 1, i.e. minimum and
#' maximum of each group are required: the model needs a bounded support.
#' Reports giving only median and IQR cannot be used without an additional
#' (hidden) assumption about the tails, which is deliberately not offered.
#'
#' The result is an estimator. The actual pooled sample quantile is in
#' general not identifiable from the summary statistics alone. Accuracy is
#' best for similar groups and dense quantile grids (e.g. deciles); it may
#' be poor for well separated groups or heavy right tails (e.g. health care
#' costs), where a single extreme value stretches the interval between the
#' last inner quantile and the maximum.
#'
#' By convention, \code{probs = 0} returns the smallest and
#' \code{probs = 1} the largest knot. If \eqn{\hat F} is flat at level
#' \code{probs} (gap between non-overlapping groups), the lower end of the
#' gap is returned, according to the generalised inverse.
#'
#' @param n numeric vector of positive sample sizes, one per group.
#' @param q numeric matrix with one row per group and one column per
#'   element of \code{p}; each row non-decreasing. A vector is taken as a
#'   single group.
#' @param p strictly increasing probabilities of the columns of \code{q},
#'   starting at 0 and ending at 1. Default: minimum, quartiles, maximum.
#' @param probs probabilities in \eqn{[0, 1]} of the pooled quantiles.
#'
#' @return numeric vector of the same length as \code{probs}.
#'
#' @seealso \code{\link{pooledMedian}}
#'
#' @examples
#' q <- rbind(c(0, 10, 20, 35,  90),
#'            c(2, 15, 30, 50, 120))
#' pooledQuantile(n = c(1000, 2000), q = q, probs = c(.25, .5, .75))
#'
#' # point mass at 10 (ties in the reported quantiles)
#' pooledQuantile(n = c(50, 80), q = rbind(c(0, 10, 10, 20, 30),
#'                                         c(5, 12, 18, 25, 40)))
#'
#' @export
pooledQuantile <- function(n, q, p = c(0, .25, .5, .75, 1), probs = .5) {

  q <- if (is.matrix(q)) q else matrix(q, nrow = 1L)
  k <- nrow(q)

  if (!is.numeric(n) || !is.numeric(q) || k < 1L ||
      length(n) != k || ncol(q) != length(p) ||
      any(!is.finite(n)) || any(n <= 0) || any(!is.finite(q)) ||
      any(apply(q, 1L, is.unsorted)))
    stop("Invalid sample sizes or quantiles.")

  # avoid integer overflow in sum(n) and in differences of q
  storage.mode(n) <- "double"
  storage.mode(q) <- "double"

  if (!is.numeric(p) || length(p) < 2L || any(!is.finite(p)) ||
      p[1L] != 0 || p[length(p)] != 1 ||
      is.unsorted(p, strictly = TRUE))
    stop("'p' must be strictly increasing from 0 to 1.")

  if (!is.numeric(probs) || any(!is.finite(probs)) ||
      any(probs < 0 | probs > 1))
    stop("'probs' must be between 0 and 1.")

  w   <- n / sum(n)
  x   <- sort(unique(c(q)))
  dp  <- diff(p)
  # tolerance for rounding in the accumulated masses: grows with the
  # number of summands (k * length(dp)), but stays far below any real
  # difference in mass, which is of order 1 / sum(n)
  eps <- 4 * k * length(dp) * .Machine$double.eps

  # mixture CDF at all knots: Fr = F(x), Fl = F(x-)
  Fr <- Fl <- numeric(length(x))

  for (i in seq_len(k)) {
    for (j in seq_along(dp)) {

      a    <- q[i, j]
      b    <- q[i, j + 1L]
      mass <- w[i] * dp[j]

      if (a == b) {
        # point mass at a
        Fr <- Fr + mass * (x >= a)
        Fl <- Fl + mass * (x >  a)
      } else {
        # uniform on [a, b]
        f  <- mass * pmin(1, pmax(0, (x - a) / (b - a)))
        Fr <- Fr + f
        Fl <- Fl + f
      }
    }
  }

  Fr[length(x)] <- 1

  vapply(probs, function(prob) {

    if (prob == 0) return(as.double(x[1L]))
    if (prob == 1) return(as.double(x[length(x)]))

    # tolerance against rounding in the accumulated masses
    i <- which(Fr >= prob - eps)[1L]

    if (i > 1L && Fl[i] > prob + eps) {
      # crossing within (x[i-1], x[i]), F linear there
      # (min() guards against overshoot by rounding)
      min(x[i], x[i - 1L] + (prob - Fr[i - 1L]) /
            (Fl[i] - Fr[i - 1L]) * (x[i] - x[i - 1L]))
    } else {
      # crossing at a jump, or at the knot up to eps: return the knot itself,
      # interpolation would miss it by rounding
      as.double(x[i])
    }

  }, numeric(1L))
}


#' Pooled Median from Group-Specific Quantiles
#'
#' Convenience wrapper for \code{\link{pooledQuantile}} with
#' \code{probs = 0.5}.
#'
#' @inheritParams pooledQuantile
#' @return numeric scalar, the estimated pooled median.
#'
#' @examples
#' pooledMedian(n = c(1000, 2000),
#'              q = rbind(c(0, 10, 20, 35,  90),
#'                        c(2, 15, 30, 50, 120)))
#'
#' @export
pooledMedian <- function(n, q, p = c(0, .25, .5, .75, 1)) {
  pooledQuantile(n = n, q = q, p = p, probs = .5)
}
