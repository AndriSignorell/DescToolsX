#' Cliff's Delta
#'
#' Cliff's \eqn{\delta}, the nonparametric dominance effect size for two
#' independent samples, with Cliff's asymmetric confidence interval.
#'
#' @details
#' \deqn{\delta = P(X > Y) - P(X < Y),}
#' estimated by the mean of \eqn{\mathrm{sign}(x_i - y_j)} over all
#' \eqn{n_x n_y} pairs. \eqn{\delta} lies in \eqn{[-1, 1]}; it is 0 when
#' neither group tends to give larger values, and \eqn{\pm 1} when every
#' value of one group exceeds every value of the other. Ties count as
#' neither. It depends on the data only through their order, so it is
#' invariant under monotone transformations and insensitive to outliers.
#'
#' \eqn{\delta} is a linear function of the probability of superiority
#' \eqn{p = P(X > Y) + \frac12 P(X = Y)} (Vargha & Delaney's \eqn{A}, the
#' common-language effect size, the AUC): \eqn{\delta = 2p - 1}. It is also
#' the Mann-Whitney \eqn{U} rescaled: \eqn{\delta = 2U/(n_x n_y) - 1}.
#' The three probabilities are returned in the attribute `probs`.
#'
#' The **confidence interval** is Cliff's (1996, eq. 5.12), which does not
#' assume equal distributions under the alternative and respects the
#' bounds \eqn{\pm 1}. Its variance estimate combines the variances of the
#' per-observation dominance values of both samples with the variance of
#' the pairwise signs. When \eqn{|\hat\delta| = 1} this variance is zero,
#' and the interval is derived, as in Wilcox's `cid()`, from Pratt's
#' binomial interval for the proportion 1 out of \eqn{\max(n_x, n_y)}.
#' Wilcox (2022) found this interval to perform well also with heavy
#' ties and unequal variances.
#'
#' The computation needs \eqn{O((n_x + n_y)\log(n_x + n_y))} operations,
#' not the \eqn{n_x n_y} of the pairwise definition.
#'
#' The attribute `magnitude` classifies \eqn{|\delta|} with the
#' thresholds of Romano et al. (2006): negligible \eqn{< 0.147}, small
#' \eqn{< 0.33}, medium \eqn{< 0.474}, large otherwise. These correspond
#' to Cohen's 0.2, 0.5 and 0.8 under normality and are a rough guide only.
#'
#' @param x,y non-empty numeric vectors of data values. Positive
#'   \eqn{\delta} means that values of `x` tend to be larger.
#' @param conf.level confidence level of the interval. If set to `NA`
#'   (the default), only the point estimate is returned.
#' @param sides character string specifying the sidedness of the confidence
#'   interval (one of `"two.sided"` (default), `"left"` or `"right"`). See
#'   [ConfidenceIntervals()]. The open side is \eqn{\pm 1}.
#' @param na.rm logical. Should missing values be removed (separately in
#'   both samples)? Defaults to `FALSE`, in which case a missing value
#'   gives `NA`.
#'
#' @return if `conf.level = NA`, a numeric scalar. Otherwise a named
#' numeric vector with elements `est`, `lci` and `uci`.
#' The attribute `probs` holds the estimated \eqn{P(X > Y)},
#' \eqn{P(X = Y)} and \eqn{P(X < Y)}, the attribute `magnitude` the
#' verbal category (see Details).
#'
#' @references
#' Cliff, N. (1993) Dominance statistics: ordinal analyses to answer
#' ordinal questions. *Psychological Bulletin*, 114, 494-509.
#'
#' Cliff, N. (1996) *Ordinal Methods for Behavioral Data Analysis*.
#' Erlbaum, Mahwah, NJ.
#'
#' Romano, J., Kromrey, J. D., Coraggio, J., Skowronek, J. (2006)
#' Appropriate statistics for ordinal level data. *Annual meeting of the
#' Florida Association of Institutional Research*.
#'
#' Wilcox, R. R. (2022) *Introduction to Robust Estimation and Hypothesis
#' Testing*, 5th ed. Academic Press, sec. 5.7.
#'
#' @seealso [cohenD()], [glassDelta()], [lumen::brunnerMunzelTest()] for
#'   the test of \eqn{p = 1/2}, [stats::wilcox.test()]
#'
#' @examples
#' x <- Pizza$delivery_min[Pizza$driver == "Carter"]
#' y <- Pizza$delivery_min[Pizza$driver == "Miller"]
#'
#' cliffDelta(x, y, na.rm = TRUE)
#' cliffDelta(x, y, conf.level = 0.95, na.rm = TRUE)
#'
#' # an ordinal variable works as well
#' cliffDelta(c(1, 2, 2, 3, 3, 3, 4), c(1, 1, 2, 2, 2, 3))
#'
#' # complete separation: interval from the binomial bound
#' cliffDelta(11:20, 1:10, conf.level = 0.95)
#'
#' @family effect.size
#' @concept effect-size
#' @concept ordinal
#' @concept robust-statistics
#' @export
cliffDelta <- function(x, y,
                       conf.level = NA,
                       sides = c("two.sided", "left", "right"),
                       na.rm = FALSE) {

  sides <- match.arg(sides)
  checkConfLevel(conf.level)
  if (!is.na(conf.level) && sides != "two.sided" && conf.level <= 0.5)
    stop("one-sided intervals require 'conf.level' > 0.5", call. = FALSE)

  if (!is.numeric(x) || !is.numeric(y))
    stop("'x' and 'y' must be numeric vectors", call. = FALSE)

  naOut <- if (is.na(conf.level)) NA_real_ else
    c(est = NA_real_, lci = NA_real_, uci = NA_real_)

  if (anyNA(x) || anyNA(y)) {
    if (!isTRUE(na.rm))
      return(naOut)
    x <- x[!is.na(x)]
    y <- y[!is.na(y)]
  }

  nx <- length(x)
  ny <- length(y)
  if (nx == 0L || ny == 0L)
    return(naOut)

  # dominance counts via sorted lookups instead of the nx x ny sign matrix
  ys <- sort(y)
  xs <- sort(x)
  yLE <- findInterval(x, ys)                      # #(y <= x_i)
  yLT <- findInterval(x, ys, left.open = TRUE)    # #(y <  x_i)
  xLE <- findInterval(y, xs)                      # #(x <= y_j)
  xLT <- findInterval(y, xs, left.open = TRUE)    # #(x <  y_j)

  # per-observation dominance values: d_i. = P(x_i > Y) - P(x_i < Y),
  # d_.j = P(X > y_j) - P(X < y_j); both have mean delta
  di <- (yLT - (ny - yLE)) / ny
  dj <- ((nx - xLE) - xLT) / nx

  N    <- nx * ny
  nGT  <- sum(as.double(yLT))
  nEQ  <- sum(as.double(yLE - yLT))
  d    <- (2 * nGT + nEQ - N) / N                  # (nGT - nLT) / N

  probs <- c("P(X>Y)" = nGT / N, "P(X=Y)" = nEQ / N,
             "P(X<Y)" = (N - nGT - nEQ) / N)

  magnitude <- c("negligible", "small", "medium", "large")[
    findInterval(abs(d), c(0.147, 0.33, 0.474)) + 1L]

  if (is.na(conf.level)) {
    res <- d

  } else {

    confAdj <- if (sides == "two.sided") conf.level else 2 * conf.level - 1

    if (isTRUE(all.equal(abs(d), 1))) {
      # Cliff's variance is zero at |delta| = 1; Wilcox's cid() falls back
      # to Pratt's interval for 'all successes' in max(nx, ny) trials
      nm <- max(nx, ny)
      b  <- lumen::binomCI(nm, nm, conf.level = confAdj, method = "pratt")
      ci <- if (d > 0) c(2 * b[["lci"]] - 1, 1) else c(-1, 1 - 2 * b[["lci"]])

    } else if (nx < 2L || ny < 2L) {
      ci <- c(NA_real_, NA_real_)

    } else {

      # variance of the pairwise signs around delta, without the nx x ny
      # matrix: sum(sign^2) = N - nEQ and sum(sign) = N * d
      s2dij <- (N - nEQ - N * d^2) / (N - 1)
      s2    <- ((ny - 1) * stats::var(di) + (nx - 1) * stats::var(dj) +
                  s2dij) / N

      z   <- stats::qnorm(1 - (1 - confAdj) / 2)
      num <- d - d^3
      rad <- z * sqrt(s2) * sqrt((1 - d^2)^2 + z^2 * s2)
      den <- 1 - d^2 + z^2 * s2
      ci  <- c(num - rad, num + rad) / den
    }

    res <- c(est = d, applySides(ci, sides, lo = -1, hi = 1))
  }

  attr(res, "probs")     <- probs
  attr(res, "magnitude") <- magnitude

  res
}
