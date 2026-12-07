
#' Standard Error of Mean
#' 
#' Calculates the standard error of the (trimmed) mean.
#' 
#' `meanSE()` calculates the standard error of the mean defined as:
#' \deqn{\frac{\sigma}{\sqrt{n}}} \eqn{\sigma} being standard deviation of
#' `x` and n the length of `x`.
#'
#' With `trim > 0` the standard error of the trimmed mean
#' `meanX(x, trim = trim)` is returned (Tukey & McLaughlin 1963):
#' \deqn{\frac{s_w}{(1 - 2\gamma)\sqrt{n}}}
#' where \eqn{s_w} is the winsorized standard deviation
#' `sdX(x, trim = trim)` and \eqn{\gamma} = `trim`. This is the standard
#' error used by [lumen::meanCI()] with `trim` and by Wilcox (2022).
#' 
#' @param x a non-empty numeric vector of data values.
#' @param sd the standard deviation of `x`. If supplied, it is interpreted
#' as the population standard deviation. If `NULL` (default), the sample
#' standard deviation `sd(x)` is used. Cannot be combined with `trim`.
#' @param trim the fraction (0 to < 0.5) of observations trimmed from each
#' end for the trimmed mean whose standard error is wanted. Default `0`.
#' @param na.rm logical. Should missing values be removed? Defaults to
#' `FALSE`. 
#' 
#' @return the standard error as a numeric scalar
#'
#' @references
#' Tukey, J. W. and McLaughlin, D. H. (1963) Less vulnerable confidence
#' and significance procedures for location based on a single sample:
#' Trimming/Winsorization 1. *Sankhya A*, 25, 331-352.
#'
#' Wilcox, R. R. (2022) *Introduction to Robust Estimation and Hypothesis
#' Testing*, 5th ed. Academic Press.
#' 
#' @examples
#' 
#' meanSE(Pizza$price, na.rm=TRUE)
#' 
#' # evaluate data.frame
#' sapply(Pizza[, 1:4], meanSE, na.rm=TRUE)
#'
#' # standard error of the 20% trimmed mean
#' meanSE(Pizza$price, trim = 0.2, na.rm=TRUE)
#' 
#' 
#' @seealso [lumen::meanCI]
#' 
#' @family dispersion
#' @concept dispersion
#' @concept robust-statistics
#' @export
meanSE <- function(x, sd = NULL, trim = 0, na.rm = FALSE) {
  # standard error of mean
  .checkTrim(trim)
  if (trim > 0 && !is.null(sd))
    stop("'sd' and 'trim' cannot be used together.")

  if(na.rm) x <- na.omit(x)

  if (trim > 0) {
    n <- length(x)
    if (anyNA(x) || n < 2L)
      return(NA_real_)
    return(sqrt(.winVar(as.double(x), trim)) / ((1 - 2 * trim) * sqrt(n)))
  }

  # stats::sd(), spelled out: the argument of the same name shadows the
  # function for every reader, and only R's habit of skipping non-function
  # bindings in call position keeps `sd(x)` working at all
  s <- if(is.null(sd)) stats::sd(x) else sd

  s/sqrt(length(x))
}

