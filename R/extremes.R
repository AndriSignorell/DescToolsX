
#' Kth Smallest/Largest Values 
#' 
#' Find the kth smallest, resp. largest values from a vector `x` and
#' return the values and their frequencies. 
#' 
#' This does not seem to be a difficult problem at first sight. We could simply
#' tabulate and sort the vector and finally take the first or last k values.
#' However sorting and tabulating the whole vector when we're just interested
#' in the few smallest values is a considerable waste of resources. This
#' approach becomes already impracticable for medium vector lengths
#' (~\ifelse{html}{10\out{<sup>5</sup>}}{\eqn{10^5}}). There are several points and
#' solutions of this problem discussed out there. The present implementation is
#' based on highly efficient C++ code and proved to be very fast.
#' 
#' `highLow()` combines the two upper functions and reports the k extreme values on
#' both sides together with their frequencies in parentheses. It is used for
#' describing univariate variables and is interesting for checking the ends of
#' the vector, where in real data often wrong values accumulate. In
#' essence this is nothing more than a combine printing routine for `large()`
#' and `small()`.
#' 
#' @name extremes
#' @aliases large small highLow
#' 
#' @param x a numeric vector.
#' @param k a positive integer defining how many extreme values are returned.
#' Default is `k = 5`. If `k > length(x)`, all values will be
#' returned. 
#' @param unique logical, defining if unique values should be considered or
#' not. If this is set to `TRUE`, a list with the `k` extreme values
#' and their frequencies is returned. Default is `FALSE` (as unique is a
#' rather expensive function). 
#' @param na.last for controlling the treatment of `NA`s.  If `TRUE`,
#' missing values in the data are put last; if `FALSE`, they are put
#' first; if `NA`, they are removed.
#' @param nLow number of smallest values included in the formatted output;
#' defaults to 5.
#' @param nHigh number of largest values included in the formatted output;
#' defaults to `nLow`.
#' 
#' @return for `large()` and `small()`, a vector of extreme values
#' when `unique = FALSE`, otherwise a list with components:
#' \describe{
#'   \item{`value`}{extreme values.}
#'   \item{`frequency`}{corresponding frequencies.}
#' }
#' `highLow()` returns a character scalar containing formatted lowest and
#' highest values with frequencies.
#' 
#' @note Based on C++ code by Nathan Russell and Romain Francois, 
#' adapted to conform to package standards.  
#' 
#' @seealso [max()], [min()], [sort()],
#' [rank()]
#' 
#' @references
#' [StackOverflow: Largest n unique values](https://stackoverflow.com/questions/36993935)
#' 
#' [Rcpp Gallery article](https://gallery.rcpp.org/articles/top-elements-from-vectors-using-priority-queue/)
#' 
#' @examples
#' 
#' x <- sample(1:10, 1000, rep=TRUE)
#' large(x, 3)
#' large(x, k=3, unique=TRUE)
#' 
#' # works fine up to x ~ 1e6
#' x <- runif(1000000)
#' small(x, 3, unique=TRUE)
#' small(x, 3, unique=FALSE)
#' 
#' # Both ends
#' cat(highLow(bedrock::Pizza$temperature, na.last=NA))
#' 
#'  
#' @family quantile
#' @concept order-statistic
#' @concept distribution-summary
#' @rdname extremes
#' @export
large <- function (x, k = 5L, unique = FALSE, na.last = NA) {
  
  n <- length(x)
  x <- x[!is.na(x)]
  na_n <- n - length(x)
  
  #  na.last
  #  for controlling the treatment of NAs. If TRUE, missing values in the data are put last;
  #  if FALSE, they are put first;
  #  if NA, they are removed.
  
  if (unique==TRUE) {
    
    res <- top_n_cpp(x, k)
    
    if(na_n > 0){
      if(!is.na(na.last)){
        if(na.last==FALSE) {
          res$value <- tail(c(NA, res$value), k)
          res$frequency <- tail(c(na_n, res$frequency), k)
        }
        if(na.last==TRUE){
          res$value <- tail(c(res$value, NA), k)
          res$frequency <- tail(c(res$frequency, na_n), k)
        }
      }
    }
    
    if(is.factor(x))
      res$value <- levels(x)[res$value]
    else
      class(res$value) <- class(x)
    
  } else {
    
    # The C++ side gets k capped by the number of NON-MISSING values (it
    # would otherwise read past the end of the stripped vector); the
    # result, NAs included, may still hold min(k, n) elements. Capping k
    # itself dropped values: large(c(1, NA, 3), 3, na.last = TRUE) gave
    # c(3, NA) instead of c(1, 3, NA).
    res <- x[top_i_cpp(x, min(k, length(x)))]
    
    # NA is the smallest value for na.last = FALSE, the largest for TRUE,
    # as in sort(); x[NA] keeps the class (Date, factor), rep(NA) did not
    if(!is.na(na.last) && na_n > 0L){
      nas <- x[rep(NA_integer_, na_n)]
      res <- tail(if (na.last) c(res, nas) else c(nas, res), min(k, n))
    }
    
  }
  
  return(res)
  
}



#' @rdname extremes
#' @export
small <- function (x, k = 5L, unique = FALSE, na.last = NA) {
  
  n <- length(x)
  x <- x[!is.na(x)]
  na_n <- n - length(x)
  
  #  na.last
  #  for controlling the treatment of NAs. If TRUE, missing values in the data are put last;
  #  if FALSE, they are put first;
  #  if NA, they are removed.
  
  if (unique==TRUE) {
    
    res <- bottom_n_cpp(x, k)
    
    if(na_n > 0L){
      if(!is.na(na.last)){
        if(na.last==FALSE) {
          k <- min(length(res$value) + 1L, k)
          res$value <- c(NA, res$value)[seq_len(k)]
          res$frequency <- c(na_n, res$frequency)[seq_len(k)]
        }
        if(na.last==TRUE){
          k <- min(length(res$value) + 1L, k)
          res$value <- c(res$value, NA)[seq_len(k)]
          res$frequency <- c(res$frequency, na_n)[seq_len(k)]
        }
      }
    }
    if(is.factor(x))
      res$value <- levels(x)[res$value]
    else
      class(res$value) <- class(x)
    
  } else {
    
    # see large(): cap only the C++ call by the stripped length
    res <- rev(x[bottom_i_cpp(x, min(k, length(x)))])
    
    if(!is.na(na.last) && na_n > 0L){
      nas <- x[rep(NA_integer_, na_n)]
      res <- head(if (na.last) c(res, nas) else c(nas, res), min(k, n))
    }
    
  }
  
  return(res)
  
}




#' @rdname extremes
#' @export
highLow <- function (x, nLow = 5L, nHigh = nLow, na.last = NA) {
  
  # updated 1.2.2014 / Andri
  # using table() was unbearable slow and inefficient for big vectors!!
  
  # sort(partial) is the way to go..
  # http://r.789695.n4.nabble.com/Fast-way-of-finding-top-n-values-of-a-long-vector-td892565.html
  
  # updated 1.5.2016 / Andri
  # ... approach above seemed the way to go so far, but now significantly 
  # outperformed by nathan russell's C++ solution
  
  
  if ((nLow + nHigh) != 0L) {
    frqs <- small(x, k=nLow, unique=TRUE, na.last=na.last)
    frql <- large(x, k=nHigh, unique=TRUE, na.last=na.last)
    frq <- c(frqs$frequency, frql$frequency)
    
    vals <- c(frqs$value, frql$value)
    if (is.numeric(x)) {
      vals <- prettyNum(vals, big.mark = "'")
    }
    else {
      vals <- vals
    }
    frqtxt <- paste(" (", frq, ")", sep = "")
    frqtxt[frq < 2L] <- ""
    
    txt <- strTrim(paste(vals, frqtxt, sep = ""))
    lowtxt <- paste(head(txt, min(length(frqs$frequency), nLow)), collapse = ", ")
    hightxt <- paste(tail(txt, min(length(frql$frequency), nHigh)), collapse = ", ")
  }
  else {
    lowtxt <- ""
    hightxt <- ""
  }
  return(paste("lowest : ", lowtxt, "\n",
               "highest: ", hightxt, "\n", sep = ""))
}
