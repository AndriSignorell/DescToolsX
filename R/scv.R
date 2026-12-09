
#' Systematic Component of Variation
#'
#' `scv()` measures how much the rates of an event, e.g. of an operation,
#' vary between regions beyond chance. `plotFunnel()` shows which regions
#' stand out.
#'
#' Let \eqn{O_i} be the observed and \eqn{E_i} the expected number of events in
#' region \eqn{i}. The expected number is usually obtained by indirect
#' standardization, i.e. by applying the age and sex specific rates of the
#' whole country to the population of the region. The systematic component of
#' variation (McPherson et al., 1982) is the variance of the ratios
#' \eqn{O_i/E_i}, reduced by the part that is due to the Poisson variation of
#' the counts, and multiplied by 100:
#' \deqn{SCV = \frac{100}{k}\left[\sum_i \frac{(O_i - E_i)^2}{E_i^2} -
#'   \sum_i \frac{1}{E_i}\right]}{SCV = 100/k * (sum((O - E)^2/E^2) -
#'   sum(1/E))}
#' A value around 0 or below says that the regions do not differ more than
#' expected by chance. Values above 5 are often considered as high, above 10
#' as very high (Appleby et al., 2011). Regions with a very small \eqn{E_i}
#' have a large influence and should be merged beforehand.
#'
#' The **funnel plot** (Spiegelhalter, 2005) displays \eqn{O_i/E_i} against
#' \eqn{E_i}, together with the limits within which a ratio of 1 would lie with
#' at least the probabilities `conf.level`. The limits are exact: a region is
#' outside, if the Poisson probability of its count or a more extreme one is
#' below `(1 - conf.level)/2`. With few expected events the actual probability
#' of being inside is hence larger than `conf.level`. The limits allow for
#' chance only. If many regions fall outside,
#' the general variation is larger than that, and a single region outside is
#' not remarkable.
#'
#' @param x observed number of events per region, non-negative integers. Can
#' be named, for the labels of the funnel plot.
#' @param expected expected number of events per region, positive numbers.
#' @param output one of `"default"`, for the SCV only, or `"extended"`.
#' @param na.rm logical. Should regions with missing values be removed?
#' Defaults to `FALSE`, in which case a missing value gives `NA`.
#' @param main,xlab,ylab main title and axis labels.
#' @param xlim,ylim axis limits.
#' @param conf.level numeric vector, one or two probabilities for the control
#' limits. The default shows 95% and 99.8%.
#' @param col,pch,cex color, symbol and size of the points within the limits.
#' @param colOut color of the points outside of the widest limits.
#' @param grid,box background grid and plot box, see [pharos::plotXY()].
#' @param labels labels for the points outside of the widest limits. By
#' default the names of `x`. `FALSE` suppresses them.
#' @param stamp corner stamp, see [pharos::stamp()].
#' @param ... further graphical parameters.
#'
#' @return `scv()` returns a numeric value. With `output = "extended"` it is a
#' named vector with the elements:
#' \describe{
#'   \item{`scv`}{systematic component of variation.}
#'   \item{`eq`}{extremal quotient, the largest ratio divided by the
#'     smallest.}
#'   \item{`eq90`}{the same for the 95% and the 5% quantile of the ratios.}
#'   \item{`cv`}{coefficient of variation of the ratios, weighted by
#'     `expected`.}
#'   \item{`statistic`, `parameter`, `p.value`}{chi-square test for equal
#'     rates, its degrees of freedom and p-value. The common ratio is
#'     estimated, hence the degrees of freedom are the number of regions minus
#'     one.}
#' }
#' `plotFunnel()` invisibly returns a data frame with the columns `x`,
#' `expected`, `ratio`, the limits `lci` and `uci` of the widest interval and
#' `out`, whether the region is outside of them.
#'
#' @references
#' Appleby, J., Raleigh, V., Frosini, F., Bevan, G., Gao, H., Lyscom, T. (2011)
#' *Variations in Health Care: The Good, the Bad and the Inexplicable*. The
#' King's Fund, London.
#'
#' McPherson, K., Wennberg, J. E., Hovind, O. B., Clifford, P. (1982)
#' Small-area variations in the use of common surgical procedures. *New England
#' Journal of Medicine*, 307(21), 1310-1314.
#'
#' Spiegelhalter, D. J. (2005) Funnel plots for comparing institutional
#' performance. *Statistics in Medicine*, 24(8), 1185-1202.
#'
#' @seealso [lumen::poissonCI()] for the interval of a single ratio,
#' [lumen::stdRateCI()], [coefVar()]
#'
#' @examples
#' set.seed(5)
#' expected <- c(A = 12, B = 25, C = 38, D = 60, E = 85, F = 120, G = 210)
#' x <- setNames(rpois(7, expected * c(1, 1.1, 0.5, 1.4, 1, 0.9, 1)),
#'               names(expected))
#'
#' scv(x, expected)
#' scv(x, expected, output = "extended")
#'
#' plotFunnel(x, expected)
#'
#' @family dispersion
#' @concept dispersion
#' @concept standardization
#' @export
scv <- function(x, expected, output = c("default", "extended"),
                na.rm = FALSE) {

  output <- match.arg(output)
  checkFlag(na.rm)
  .checkObsExp(x, expected)

  nms <- c("scv", "eq", "eq90", "cv", "statistic", "parameter", "p.value")
  naRes <- if (output == "default") NA_real_
           else stats::setNames(rep(NA_real_, length(nms)), nms)

  ok <- !is.na(x) & !is.na(expected)
  if (!all(ok)) {
    if (!na.rm) return(naRes)
    x <- x[ok]
    expected <- expected[ok]
  }

  k <- length(x)
  if (k < 2L) return(naRes)

  ratio <- unname(x / expected)
  est   <- 100 * mean((ratio - 1)^2 - 1 / expected)

  if (output == "default")
    return(est)

  # the common ratio is estimated, so that the test does not respond to a
  # general shift between observed and expected
  m    <- sum(x) / sum(expected)
  e    <- m * expected
  stat <- if (m > 0) sum((x - e)^2 / e) else NA_real_

  q <- stats::quantile(ratio, c(0.05, 0.95), names = FALSE)

  stats::setNames(
    c(est,
      max(ratio) / min(ratio),
      q[2L] / q[1L],
      sqrt(sum(expected * (ratio - m)^2) / sum(expected)) / m,
      stat, k - 1,
      stats::pchisq(stat, k - 1, lower.tail = FALSE)),
    nms)
}


#' @rdname scv
#' @export
plotFunnel <- function(
    # DATA
    x,
    expected,

    # LABELS
    main = NULL,
    xlab = "expected",
    ylab = "observed / expected",

    # AXES
    xlim = NULL,
    ylim = NULL,

    # STATISTICS
    conf.level = c(0.95, 0.998),

    # STYLE
    col = "grey40",
    colOut = "red3",
    pch = 16,
    cex = 1,
    grid = .useTheme,
    box = .useTheme,

    # FEATURES
    labels = NULL,

    # DATA HANDLING
    na.rm = FALSE,

    # FRAMEWORK
    stamp = .useTheme,

    ...
) {

  .checkObsExp(x, expected)
  checkFlag(na.rm)

  if (!is.numeric(conf.level) || length(conf.level) %notin% 1:2 ||
      anyNA(conf.level) || any(conf.level <= 0 | conf.level >= 1))
    stop("'conf.level' must contain one or two numbers in (0, 1)")
  conf.level <- sort(conf.level)

  if (is.null(labels))
    labels <- names(x)
  else if (!isFALSE(labels) && length(labels) != length(x))
    stop("'labels' must have the same length as 'x'")

  ok <- !is.na(x) & !is.na(expected)
  if (!all(ok) && !na.rm)
    warning(gettextf("%d region(s) with missing values not drawn", sum(!ok)),
            domain = NA)
  if (!any(ok))
    stop("no valid observations")

  wide <- conf.level[length(conf.level)]
  lim  <- .funnelLimits(expected, wide)

  res <- data.frame(x = unname(x), expected = unname(expected),
                    ratio = unname(x / expected),
                    lci = lim$lci, uci = lim$uci)
  res$out <- .funnelOut(unname(x), unname(expected), wide)
  if (!is.null(names(x)) && !anyDuplicated(names(x)))
    rownames(res) <- names(x)

  d   <- res[ok, ]
  lab <- if (is.null(labels) || isFALSE(labels)) NULL else labels[ok]

  if (is.null(xlim)) xlim <- c(0, 1.04 * max(d$expected))
  if (is.null(ylim)) ylim <- range(0, d$ratio, pmin(d$uci, 3), 2)

  main <- .resolveTitle(main)

  .withGraphicsState({

    .applyParFromDots(...,
                      defaults = list(mar = c(left = 5, top = .marTop(main)),
                                      las = 1))

    plot(NA, xlim = xlim, ylim = ylim, main = main, xlab = xlab, ylab = ylab,
         yaxs = "i", xaxs = "i")
    .drawGrid(grid)

    e <- seq(max(xlim[2L], 1) / 1000, xlim[2L], length.out = 1000L)
    for (j in seq_along(conf.level)) {
      l <- .funnelLimits(e, conf.level[j])
      lty <- if (conf.level[j] == wide) 1 else 2
      graphics::lines(e, l$lci, lty = lty, col = "grey50")
      graphics::lines(e, l$uci, lty = lty, col = "grey50")
    }
    graphics::abline(h = 1, col = "grey50")

    graphics::points(d$expected, d$ratio, pch = pch, cex = cex,
                     col = ifelse(d$out, colOut, col), xpd = NA)

    if (!is.null(lab) && any(d$out))
      graphics::text(d$expected[d$out], d$ratio[d$out], labels = lab[d$out],
                     pos = ifelse(d$ratio[d$out] > 1, 3, 1), cex = 0.8 * cex,
                     col = colOut, xpd = NA)

    .drawBox(box)

  }, stamp = stamp)

  invisible(res)
}


# == internal helper functions ==============================================

#' @noRd
.checkObsExp <- function(x, expected) {

  if (length(x) != length(expected))
    stop("'x' and 'expected' must have the same length", call. = FALSE)

  num <- function(v) is.numeric(v) || (is.logical(v) && all(is.na(v)))

  if (!num(x) || any(x < 0 | x != round(x) | is.infinite(x), na.rm = TRUE))
    stop("'x' must contain non-negative integers", call. = FALSE)
  if (!num(expected) ||
      any(expected <= 0 | is.infinite(expected), na.rm = TRUE))
    stop("'expected' must contain positive finite numbers", call. = FALSE)
}


# Control limits for observed/expected = 1. A count x is outside if its
# Poisson tail probability, x included, is below a = (1 - conf.level)/2, i.e.
#   above:  P(X >= x) = pgamma(e, x)                          < a
#   below:  P(X <= x) = pgamma(e, x + 1, lower.tail = FALSE)  < a
# The gamma form extends both to real x. Solving for equality gives smooth
# curves, which separate the counts exactly as the discrete test does. The
# usual interpolation of Poisson quantiles (Spiegelhalter 2005) does not: at
# e = 0.1 a single event, with probability 0.095, would be outside of the
# 95% limits.
#' @noRd
.funnelLimits <- function(e, conf.level) {

  a  <- (1 - conf.level) / 2
  ok <- !is.na(e)

  # vectorized bisection for the root of an increasing function of x
  solve <- function(f, lo, hi) {
    for (i in 1:60) {
      mid <- (lo + hi) / 2
      up  <- f(mid) > 0
      hi[up]  <- mid[up]
      lo[!up] <- mid[!up]
    }
    (lo + hi) / 2
  }

  lci <- uci <- rep(NA_real_, length(e))
  ee  <- unname(e[ok])

  # pgamma(e, x) falls from 1 to 0 in x
  uci[ok] <- solve(function(x) a - stats::pgamma(ee, x),
                   lo = rep(0, length(ee)),
                   hi = 2 * ee + 20 + 10 * sqrt(ee) - 5 * log(a)) / ee

  # no event at all is not remarkable as long as exp(-e) >= a: limit 0
  lci[ok] <- solve(function(x) stats::pgamma(ee, x + 1, lower.tail = FALSE) - a,
                   lo = rep(0, length(ee)), hi = ee + 1) / ee
  lci[ok][exp(-ee) >= a] <- 0

  list(lci = lci, uci = uci)
}


# the test itself, free of the rounding of the limits
#' @noRd
.funnelOut <- function(x, e, conf.level) {
  a <- (1 - conf.level) / 2
  stats::ppois(x, e) < a | stats::ppois(x - 1, e, lower.tail = FALSE) < a
}
