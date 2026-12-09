# internal helpers for the trimmed / winsorized estimators
#
# varX(trim =), sdX(trim =), meanSE(trim =), winsorCor() and the AKP
# effect size in cohenD(trim =) all cut the sample at the same positions
# as mean(x, trim =): g = floor(trim * n) observations at each end. Keeping
# that convention in ONE place is what makes a trimmed mean and its
# winsorized variance belong together - the standard error of the trimmed
# mean is only correct if both are cut at the same g.


# 'trim' must lie in [0, 0.5). meanX() clamps out-of-range values the way
# mean() does, but for a variance trim = 0.5 is not a limiting case - it
# winsorizes everything to the median and the variance collapses to 0 -
# so it is an error here.
.checkTrim <- function(trim) {
  if (!is.numeric(trim) || length(trim) != 1L || is.na(trim) ||
      trim < 0 || trim >= 0.5)
    stop("'trim' must be a single number in [0, 0.5)", call. = FALSE)
  invisible(trim)
}


# Winsorizes x: the g smallest values are replaced by the (g+1)-th smallest,
# the g largest by the (g+1)-th largest, g = floor(trim * n). Identical to
# Wilcox's winval()/winvar() and to the cut used by mean.default(trim =).
# x must not contain NA - the callers decide what NA means first.
.winsorTrim <- function(x, trim) {

  n <- length(x)
  g <- floor(trim * n)

  if (n == 0L || g == 0L)
    return(x)

  lo <- sort.int(x, partial = g + 1L)[g + 1L]
  hi <- sort.int(x, partial = n - g)[n - g]

  pmin(pmax(x, lo), hi)
}


# Winsorized variance with denominator n - 1, as winvar() in Wilcox's code.
.winVar <- function(x, trim) {
  stats::var(.winsorTrim(x, trim))
}


# Standard deviation of a standard normal variable winsorized at the
# trim and 1 - trim quantiles,
#
#   c^2 = int_{z_g}^{z_{1-g}} z^2 phi(z) dz  +  2 g z_g^2 ,
#
# closed form of Wilcox's area(dnormvar, qnorm(tr), qnorm(1 - tr)) +
# 2 * qnorm(tr)^2 * tr. With int_a^b z^2 phi = Phi(b) - Phi(a) - b phi(b)
# + a phi(a) and a = -b this is 1 - 2g - 2 b phi(b) + 2 g b^2.
# A winsorized SD estimates c * sigma under normality, so dividing by
# s_w / c puts robust effect sizes back on Cohen's scale (c = 0.6419 for
# trim = 0.2).
.winsorNormSD <- function(trim) {
  if (trim == 0)
    return(1)
  b <- stats::qnorm(1 - trim)
  sqrt(1 - 2 * trim - 2 * b * stats::dnorm(b) + 2 * trim * b^2)
}


# Percentage bend midvariance building blocks (Wilcox 1994).
# omega: the floor((1 - beta) * n)-th smallest absolute deviation from the
# median.
.pbOmega <- function(x, beta) {
  n <- length(x)
  k <- floor((1 - beta) * n)
  if (k < 1L)
    return(NA_real_)
  sort.int(abs(x - stats::median(x)), partial = k)[k]
}


# percentage bend measure of location (Wilcox's pbos())
.pbLocation <- function(x, beta, omega = .pbOmega(x, beta)) {
  psi <- (x - stats::median(x)) / omega
  i1  <- sum(psi < -1)
  i2  <- sum(psi > 1)
  inside <- psi >= -1 & psi <= 1
  (sum(x[inside]) + omega * (i2 - i1)) / (length(x) - i1 - i2)
}


# percentage bend correlation of two NA-free vectors of equal length
.pbCor <- function(x, y, beta) {

  ox <- .pbOmega(x, beta)
  oy <- .pbOmega(y, beta)

  # a zero (or undefined) bend scale leaves nothing to correlate:
  # more than (1 - beta) of the values coincide with the median
  if (!isTRUE(ox > 0) || !isTRUE(oy > 0))
    return(NA_real_)

  a <- pmin(pmax((x - .pbLocation(x, beta, ox)) / ox, -1), 1)
  b <- pmin(pmax((y - .pbLocation(y, beta, oy)) / oy, -1), 1)

  den <- sqrt(sum(a^2) * sum(b^2))
  if (den == 0)
    return(NA_real_)

  sum(a * b) / den
}


# Bootstrap interval for a correlation-type statistic of the pairs (x, y),
# resampling pairs. Percentile by default, as recommended by Wilcox for
# robust correlations (the BCa jackknife is unreliable for bounded,
# heavily discrete statistics in small samples). Returns c(lci, uci) at
# the two-sided level 'conf'.
.bootCorCI <- function(x, y, stat, conf, dots) {

  args <- .extractBootArgs(dots, types = c("norm", "basic", "perc", "bca"),
                           default = "perc")

  b <- boot::boot(cbind(x, y),
                  statistic = function(d, i) stat(d[i, 1L], d[i, 2L]),
                  R = args$R, sim = "ordinary",
                  parallel = args$parallel, ncpus = args$ncpus)

  # replicates in which the statistic is undefined (constant resample)
  # would make boot.ci() fail; they carry no information about the spread
  if (anyNA(b$t)) {
    keep <- !is.na(b$t[, 1L])
    if (sum(keep) < 2L)
      return(c(NA_real_, NA_real_))
    b$t <- b$t[keep, , drop = FALSE]
    b$R <- sum(keep)
  }

  ci <- boot::boot.ci(b, conf = conf, type = args$type,
                      L = .bootInfluence(b, args$type))
  .bootCIBounds(ci, args$type)
}
