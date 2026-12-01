## ============================================================
## Harrell-Davis quantile estimator
##
## WARNING: This file is included in TWO packages (lumen and DescToolsX) and
## must be BYTE-FOR-BYTE identical in both - like R/extractBootArgs.R.
## DescToolsX uses it for quantileX(type = "hd"), lumen for
## quantileCI(method = "hd") and medianCI(method = "hd"). Check after each
## change:
##   tools::md5sum(c("../lumen/R/hdQuantile.R",
##                   "../DescToolsX/R/hdQuantile.R"))
## ============================================================


# Weights of the order statistics for sample size n and probability p,
#
#   W_i = I_{i/n}(a, b) - I_{(i-1)/n}(a, b),  a = (n+1) p,  b = (n+1)(1-p),
#
# I the regularized incomplete beta function (Harrell & Davis 1982). They
# depend on n and p only, not on the data - a bootstrap can compute them
# once and reuse them for every resample. At p = 0 and p = 1, where a beta
# parameter vanishes, the limit puts all weight on the extreme.
.hdWeights <- function(n, p) {
  if (p <= 0) return(c(1, numeric(n - 1L)))
  if (p >= 1) return(c(numeric(n - 1L), 1))
  diff(stats::pbeta(seq.int(0L, n) / n, (n + 1) * p, (n + 1) * (1 - p)))
}


# Harrell-Davis estimates for an NA-free numeric x, vectorized over probs
# (Wilcox's hd()). NA probs give NA; p = 0 and p = 1 return the extremes
# directly, so that an infinite value is not multiplied by a zero weight.
.hdQuantile <- function(x, probs) {

  n <- length(x)
  if (n == 0L)
    return(rep.int(NA_real_, length(probs)))

  y <- sort.int(x)

  vapply(probs, function(p) {
    if (is.na(p)) return(NA_real_)
    if (p <= 0)   return(y[1L])
    if (p >= 1)   return(y[n])
    sum(.hdWeights(n, p) * y)
  }, numeric(1))
}
