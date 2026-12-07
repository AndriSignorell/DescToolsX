

#' Detect Whether an Object Looks Like a Confusion/Coincidence Matrix
#'
#' Checks if `x` behaves like a rater-by-rater contingency table:
#' square 2D numeric (integer-like) counts (or, optionally, proportions), non-negative,
#' finite, and (optionally) with matching row/column names.
#'
#' @param x object to check, typically a `table`, `matrix`, or
#' numeric `data.frame`.
#' @param requireDimnames logical; if `TRUE`, both row and column names
#'   must be present. Defaults to `TRUE`.
#' @param requireSameLevels logical; if `TRUE` and dimnames are present,
#'   row and column names must be the same set (order ignored). Defaults to `TRUE`.
#' @param integerTol numeric tolerance for integer-like counts; defaults to
#'   `sqrt(.Machine$double.eps)`.
#' @param acceptProportions logical; if `TRUE`, proportion tables are
#' accepted when all entries are in \eqn{[0, 1]} and their sum is approximately
#' 1. Defaults to `TRUE`.
#' @param requireSquare logical; whether to require a square table; defaults to
#' `TRUE`.
#'
#' @return `TRUE` if `x` looks like a confusion or coincidence
#' matrix, otherwise `FALSE`
#'
#' @examples
#' tab <- table(sample(letters[1:3], 100, TRUE),
#'              sample(letters[1:3], 100, TRUE))
#' isConfusionTable(tab)               # TRUE
#'
#' M <- as.matrix(tab)
#' isConfusionTable(M)                 # TRUE (dimnames present)
#' isConfusionTable(unname(M), requireDimnames = FALSE)  # TRUE without names
#'
#' df <- as.data.frame.matrix(tab)
#' isConfusionTable(df)                # TRUE (numeric data.frame)
#'
#' # Two-column raw ratings are NOT a confusion table:
#' ratings <- cbind(r1 = sample(0:1, 50, TRUE), r2 = sample(0:1, 50, TRUE))
#' isConfusionTable(ratings)           # FALSE (not square)
#'
#'
#' @concept agreement
#' @concept confusion-matrix
#' @export
isConfusionTable <- function(
    x,
    requireDimnames   = TRUE,
    requireSameLevels= TRUE,
    integerTol        = sqrt(.Machine$double.eps),
    acceptProportions = TRUE,
    requireSquare     = TRUE
) {
  
  # Normalize input to a numeric matrix 'm' if eligible
  if (inherits(x, "table")) {
    d <- dim(x)
    if (length(d) != 2L) return(FALSE)
    if (requireSquare && d[1L] != d[2L]) return(FALSE)
    m  <- as.matrix(x)
    rn <- rownames(m)
    cn <- colnames(m)
    
  } else if (is.matrix(x)) {
    d <- dim(x)
    if (length(d) != 2L) return(FALSE)
    if (requireSquare && d[1L] != d[2L]) return(FALSE)
    if (!is.numeric(x)) return(FALSE)
    m  <- x
    rn <- rownames(m)
    cn <- colnames(m)
    
  } else if (is.data.frame(x)) {
    # Only consider numeric data frames
    if (!all(vapply(x, is.numeric, logical(1)))) return(FALSE)
    d <- dim(x)
    if (length(d) != 2L) return(FALSE)
    if (requireSquare && d[1L] != d[2L]) return(FALSE)
    m  <- as.matrix(x)
    rn <- rownames(m)
    cn <- colnames(m)
    
  } else {
    return(FALSE)
  }
  
  # Value checks
  if (!all(is.finite(m))) return(FALSE)
  if (any(m < 0)) return(FALSE)
  
  # Dimname checks
  if (requireDimnames && (is.null(rn) || is.null(cn))) return(FALSE)
  if (requireSameLevels && !is.null(rn) && !is.null(cn)) {
    if (length(rn) != length(cn)) return(FALSE)
    if (!setequal(rn, cn)) return(FALSE)
  }
  
  # Counts (integer-like) OR proportions (optional)
  if (all(abs(m - round(m)) <= integerTol)) return(TRUE)
  
  if (acceptProportions) {
    s <- sum(m)
    if (s > 0 && abs(s - 1) <= 1e-8 && all(m <= 1)) return(TRUE)
  }
  
  FALSE
}



.IsNonNegIntMatrix <- function(x, tol = .Machine$double.eps^0.5) {
  
  ### Check if x is a square, nonnegative, integer-valued matrix
  ### ("square", not "symmetric" - symmetry is not checked)
  
  
  # 1) must be a (numeric) 2D-matrix
  if (!is.matrix(x)) return(FALSE)
  if (!is.numeric(x)) return(FALSE)
  
  if(length(dim(x)) != 2L) return(FALSE)
  
  nr <- nrow(x); nc <- ncol(x)
  if (nr != nc) return(FALSE)               # quadratic
  if (nr == 0L) return(TRUE)                # empty 0x0-matrix is OK
  
  if (!all(is.finite(x))) return(FALSE)     # no NA/NaN/Inf
  
  # 2) Nonnegative
  # small tolerance allowed (for numeric rounding errors)
  if (min(x) < -tol) return(FALSE)
  
  # 3) Integer: true integer storage or numerically 'integer-like'.
  # Absolute, cell by cell, as in isConfusionTable(): all.equal() compares
  # the MEAN relative difference, so a single 0.5 among counts of 1e8
  # passed as integer.
  if (!is.integer(x)) {
    if (any(abs(x - round(x)) > tol)) return(FALSE)
  }
  
  return(TRUE)
  
}






