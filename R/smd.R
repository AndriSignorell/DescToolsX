
#' Standardized Mean Difference
#'
#' The standardized mean difference (SMD) between groups, for numeric and
#' categorical variables, optionally weighted. It is the common measure for
#' the balance of covariates, e.g. after propensity score matching or
#' weighting.
#'
#' For a **numeric** variable
#' \deqn{d = \frac{\bar{x}_2 - \bar{x}_1}{\sqrt{(s_1^2 + s_2^2)/2}}}{d =
#'   (m2 - m1) / sqrt((s1^2 + s2^2)/2)}
#' where 1 is the first level of `groups`, taken as the reference. Other than
#' in [cohenD()] the variances are averaged without regard to the group sizes,
#' so that the result does not depend on how many controls there are.
#'
#' For a **dichotomous** variable (numeric, logical or factor) the mean is the
#' proportion \eqn{p} of the higher value, or of the second level, and the
#' variance \eqn{p(1-p)}.
#'
#' For a **categorical** variable with more than two levels the SMD is the
#' Mahalanobis distance between the vectors of proportions (Yang and Dalton,
#' 2012). It has no sign. The order of ordered factors is not considered.
#'
#' With more than two groups the largest absolute value of all pairwise
#' comparisons is returned.
#'
#' An absolute value below 0.1 is usually considered as balanced (Austin,
#' 2009). In contrast to a p-value the SMD does not depend on the sample size,
#' which makes it suitable for comparing the balance before and after
#' matching.
#'
#' @param x a vector or factor, or a data frame of such.
#' @param groups vector or factor defining the groups, as long as `x`.
#' @param weights optional numeric vector of non-negative weights, e.g.
#' inverse probabilities of treatment. Only the proportions within a group
#' matter.
#' @param na.rm logical. Should missing values be removed, separately for each
#' variable? Defaults to `FALSE`, in which case a missing value gives `NA`.
#'
#' @return a numeric value; for a data frame a named vector with one value per
#' variable. If there is a difference but no variation within the groups, the
#' result is infinite.
#'
#' @references
#' Austin, P. C. (2009) Balance diagnostics for comparing the distribution of
#' baseline covariates between treatment groups in propensity-score matched
#' samples. *Statistics in Medicine*, 28(25), 3083-3107.
#'
#' Austin, P. C., Stuart, E. A. (2015) Moving towards best practice when using
#' inverse probability of treatment weighting (IPTW) using the propensity
#' score. *Statistics in Medicine*, 34(28), 3661-3679.
#'
#' Yang, D., Dalton, J. E. (2012) A unified approach to measuring the effect
#' size between two groups using SAS. *SAS Global Forum 2012*, Paper 335.
#'
#' @seealso [cohenD()], [tOne()] with the argument `smd`
#'
#' @examples
#' smd(mtcars$mpg, mtcars$am)
#'
#' # the variables of a data frame
#' smd(mtcars[, c("mpg", "hp", "vs")], mtcars$am)
#'
#' # a factor with several levels
#' smd(factor(mtcars$cyl), mtcars$am)
#'
#' # balance achieved by inverse probability weighting
#' p <- fitted(glm(am ~ hp, mtcars, family = binomial))
#' w <- ifelse(mtcars$am == 1, 1 / p, 1 / (1 - p))
#' smd(mtcars$hp, mtcars$am)
#' smd(mtcars$hp, mtcars$am, weights = w)
#'
#' @family effect.size
#' @concept effect-size
#' @concept standardization
#' @export
smd <- function(x, groups, weights = NULL, na.rm = FALSE) {

  checkFlag(na.rm)

  n <- if (is.data.frame(x)) nrow(x) else length(x)

  if (length(groups) != n)
    stop("'groups' must have the same length as 'x'")

  if (!is.null(weights)) {
    if (!is.numeric(weights) || length(weights) != n)
      stop("'weights' must be a numeric vector of the same length as 'x'")
    if (any(weights < 0, na.rm = TRUE) || any(is.infinite(weights)))
      stop("'weights' must be non-negative and finite")
  } else {
    weights <- rep_len(1, n)
  }

  groups <- factor(groups)       # drops unused levels

  if (is.data.frame(x))
    vapply(x, .smd, numeric(1), g = groups, w = weights, na.rm = na.rm)
  else
    .smd(x, groups, weights, na.rm)
}


# == internal helper functions ==============================================

# one variable, over all pairs of groups
#' @noRd
.smd <- function(x, g, w, na.rm) {

  if (is.matrix(x) ||
      !(is.numeric(x) || is.logical(x) || is.factor(x) || is.character(x)))
    stop("'x' must be numeric, logical, character or a factor", call. = FALSE)

  if (is.numeric(x) && any(is.infinite(x)))
    stop("'x' must be finite", call. = FALSE)

  ok <- !is.na(x) & !is.na(g) & !is.na(w)
  if (!all(ok) && !na.rm)
    return(NA_real_)

  ok <- ok & w > 0
  x  <- x[ok]
  g  <- factor(g[ok])
  w  <- w[ok]

  k <- nlevels(g)
  if (k < 2L)
    return(NA_real_)

  # two values make a variable dichotomous whatever its type, as in tOne()
  isCat <- !is.numeric(x) || length(unique(x)) == 2L
  if (isCat) x <- factor(x)

  fun <- if (isCat) .smdCat else .smdNum

  if (k == 2L)
    return(fun(x, g, w))

  pairs <- utils::combn(levels(g), 2L)
  max(abs(apply(pairs, 2L, function(p) {
    i <- g %in% p
    fun(x[i], factor(g[i]), w[i])
  })))
}


# difference over spread, defined also without spread
#' @noRd
.smdRatio <- function(d, v) {
  if (is.na(v)) return(NA_real_)               # a single observation
  if (d == 0) 0 else d / sqrt(v)
}


#' @noRd
.smdNum <- function(x, g, w) {

  mv <- vapply(split(seq_along(x), g), function(i) {
    xi <- x[i]
    # constants exactly, or rounding makes a difference out of equal ones.
    # A threshold would depend on the unit of x.
    if (length(i) > 1L && all(xi == xi[1L]))
      return(c(xi[1L], 0))
    sw <- sum(w[i])
    p  <- w[i] / sw
    m  <- sum(p * xi)
    # unbiased for equal weights: 1 - sum(p^2) is then (n - 1)/n
    den <- 1 - sum(p^2)
    c(m, if (length(i) > 1L) sum(p * (xi - m)^2) / den else NA_real_)
  }, numeric(2))

  mv <- unname(mv)
  d  <- mv[1L, 2L] - mv[1L, 1L]

  .smdRatio(d, mean(mv[2L, ]))
}


#' @noRd
.smdCat <- function(x, g, w) {

  p <- prop.table(xtabs(w ~ x + g), 2L)
  d <- p[, 2L] - p[, 1L]

  if (nrow(p) == 1L)
    return(0)

  if (nrow(p) == 2L)
    return(.smdRatio(d[[2L]], mean(p[2L, ] * (1 - p[2L, ]))))

  if (all(abs(d) < 1e-14))
    return(0)

  # All levels are kept: the covariance is singular, but d lies in its range,
  # and the generalized inverse gives the same as dropping any one level
  covP <- function(q) diag(q) - tcrossprod(q)
  S <- (covP(p[, 1L]) + covP(p[, 2L])) / 2

  e   <- eigen(S, symmetric = TRUE)
  pos <- e$values > 1e-10
  z   <- drop(crossprod(e$vectors, d))

  # besides the constant vector there is another direction without variance
  # in which the groups differ: complete separation
  if (any(abs(z[!pos]) > 1e-7))
    return(Inf)

  sqrt(sum(z[pos]^2 / e$values[pos]))
}
