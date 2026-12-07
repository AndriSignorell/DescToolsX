
#' (Weighted) Median Value
#' 
#' Compute the sample median. The function basically wraps the function
#' [quantileX()], which offers the option to define weights.\cr For
#' grouped data the median can be estimated by linear interpolation within the
#' class containing the median, which is implemented in the interface for
#' `Freq`-objects.
#' 
#' This is a generic function for which methods can be written.  However, the
#' default method makes use of `is.na`, `sort` and `mean` from
#' package \pkg{base} all of which are generic, and so the default method will
#' work for most classes (e.g., `"[Date]"`) for which a median is a
#' reasonable concept.
#' 
#' For ordered factors, the result is the upper sample median: the category
#' at position `floor(n / 2) + 1` in the sorted non-missing observations.
#' If the two middle observations of an even-sized sample differ, a warning
#' is issued. Their integer level codes are not averaged, because distances
#' between ordinal categories are not defined. Unused levels are preserved
#' and cannot become the median merely by lying between observed categories.
#' Unordered factors are rejected.
#'
#' @note 
#' There are alternative approaches for calculating weighted median
#' (e.g. `matrixstats::weightedMedian`).
#' 
#' @name medianX
#' @aliases medianX medianX.Freq medianX.factor medianX.default
#' @param x an object for which a method has been defined, or a numeric vector
#' containing the values whose median is to be computed.
#' @param weights a numerical vector of weights the same length as `x`
#' giving the weights to use for elements of `x`. Only the ratios of the
#' weights matter (see Details); frequency weights reproduce the median of
#' the replicated sample. Supported for numeric `x` only.
#' @param breaks breaks for calculating the median for classified data as
#' composed by [freq()]; strictly increasing, one more than there are
#' classes. If the median falls into an open-ended class (`-Inf` or `Inf`
#' as a bound), `NA` is returned with a warning.
#' @param na.rm a logical value indicating whether `NA` values should be
#' stripped before the computation proceeds.
#' @param \dots further arguments passed to [stats::median()] in the
#' unweighted default method, otherwise unused.
#' @return the unweighted default method returns a length-one object of the
#' same type as `x`, except when `x` is integer of even length, when the
#' result will be double. With weights the result is double.
#' 
#' If there are no values or if `na.rm = FALSE` and there are `NA`
#' values the result is `NA` of the same type as `x` (or more
#' generally the result of `x[FALSE][NA]`). For ordered factors, missing
#' results retain the ordered-factor class and the original levels.
#' @seealso [quantile()] for general quantiles, \cr
#' [Maechler on R-help mailing list, 2003-Nov](https://stat.ethz.ch/pipermail/r-help/2003-November/042684.html)
#' \cr
#' [StackOverflow discussion on median](https://stackoverflow.com/questions/7925102/idiomatic-method-of-finding-the-median-of-an-ordinal) 
#' @references Becker, R. A., Chambers, J. M. and Wilks, A. R. (1988) *The
#' New S Language*.  Wadsworth & Brooks/Cole.
#' 
#' @examples
#' 
#' medianX(1:4)                # = 2.5 [even number]
#' medianX(c(1:3, 100, 1000))  # = 3 [odd, robust]
#' 
#' # Approximation for classified data
#' breaks <- seq(10,70, 10)
#' medianX(
#'   freq(cut(Pizza$temperature, breaks=breaks)),
#'   breaks=breaks)
#' 
#' # compared to
#' medianX(Pizza$temperature)
#' 
#' # starting from a classified table
#' # from     to  income
#' #    0   4000      20
#' # 4000   6000      42
#' # 6000   8000      31
#' # 8000  10000      12
#' 
#' # freq(as.table(c(20,42,31,12)))
#' #    level  freq   perc  cumfreq  cumperc
#' # 1      A    20  19.0%       20    19.0%
#' # 2      B    42  40.0%       62    59.0%
#' # 3      C    31  29.5%       93    88.6%
#' # 4      D    12  11.4%      105   100.0%
#' 
#' medianX(freq(as.table(c(20,42,31,12))), breaks=c(0,4000,6000,8000,10000))
#' 
#' # use weights
#' x <- sample(20, 30, replace = TRUE)
#' z <- as.numeric(names(w <- table(x)))
#' 
#' (m1 <- medianX(z, weights=w))
#' (m2 <- medianX(x))
#' stopifnot(identical(m1, m2))
#' 
#'
#' @rdname medianX
#'
#' @family location
#' @concept location
#' @export
medianX <- function(x, ...)
  UseMethod("medianX")


#' @rdname medianX
#' @export
medianX.default <- function(x, weights = NULL, na.rm = FALSE, ...) {
  if(is.null(weights))
    median(x=x, na.rm=na.rm, ...)
  else
    # type = 5, not the quantileX default of 7. Type 7 reads the weights
    # as replication counts and is therefore not scale invariant, so a
    # weight vector normalized to sum to 1 - which callers inside this
    # package do supply, e.g. madX() via .normWeights() - would collapse
    # every quantile onto the largest value. Type 5 depends only on the
    # ratios, which is what "weighted median" is normally taken to mean.
    quantileX(x, probs=0.5, weights=weights, na.rm=na.rm, names=FALSE, type=5)
}


# ordered interface for the median
#' @rdname medianX
#' @export
medianX.factor <- function(x, weights = NULL, na.rm = FALSE, ...) {
  
  # weights used to vanish in '...' and the unweighted median came back
  # without any notice
  if (!is.null(weights))
    stop("weights are not supported for ordered factors", call. = FALSE)

  if (!is.ordered(x))
    stop("the median of an unordered factor is not defined; ",
         "use an ordered factor", call. = FALSE)

  if (na.rm) x <- x[!is.na(x)]
  if (!length(x) || anyNA(x))
    return(unname(x[NA_integer_]))

  ranks <- sort.int(as.integer(x))
  n <- length(ranks)
  upper <- n %/% 2L + 1L

  if (n %% 2L == 0L && ranks[upper - 1L] != ranks[upper])
    warning("Median is between two values; using the upper median",
            call. = FALSE)

  ordered(ranks[upper], levels = seq_along(levels(x)), labels = levels(x))
}



#' @rdname medianX
#' @export
medianX.Freq <- function(x, breaks, ...)  {

  if (length(breaks) != nrow(x) + 1L)
    stop("'breaks' must have one more element than 'x' has classes")

  if (!is.numeric(breaks) || anyNA(breaks) ||
      is.unsorted(breaks, strictly = TRUE))
    stop("'breaks' must be strictly increasing")

  n <- tail(x$cumfreq, 1)
  if (!isTRUE(n > 0))
    return(NA_real_)

  # The median class is the first one that reaches half the mass, counted
  # on the integer cumfreq. The former `cumperc > 0.5` compared a cumulative
  # sum of proportions: when a class ends at exactly half the mass, rounding
  # decided whether that class or the next was taken. Both give the same
  # value - unless the next class is empty, where the answer jumped from
  # its lower to its upper bound. Now always the lower one.
  mi <- which(2 * x$cumfreq >= n)[1L]

  if (!all(is.finite(breaks[c(mi, mi + 1L)]))) {
    warning("the median lies in an open-ended class; ",
            "it cannot be interpolated", call. = FALSE)
    return(NA_real_)
  }

  # x[mi - 1, "cumfreq"] is x[0, ] when the FIRST class already carries
  # half the mass - a zero-row selection, so the whole expression
  # collapsed to numeric(0) and the function returned an empty vector
  # rather than a median. Below the first class the cumulative frequency
  # is zero by definition.
  cumBelow <- if (mi == 1L) 0 else x[mi - 1L, "cumfreq"]

  breaks[mi] + (n/2 - cumBelow) /
    x[mi, "freq"] * diff(breaks[c(mi, mi+1)])

}
