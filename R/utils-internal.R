

# internal utilities for the specific package of the DescToolsX ecosystem


.notThere <- function(object, ...){
  warning(gettextf('Sorry, no method implemented for class "%s",', 
                   paste(class(object), collapse=", ")))
  NA_real_
}



# internal getOption wrapper for DescToolsX options
.getOption <- function(name, default = NULL) {
  getOption(paste0("DescToolsX.", name), default)
}



# does the console show ANSI colours? cli::num_ansi_colors() does the
# detection that used to be copied verbatim from crayon here (RStudio,
# Emacs, ConEmu, TERM, ...) - and keeps it current, and honours NO_COLOR
# and options(cli.num_colors = ). cli is imported anyway.
.hasColor <- function() {
  cli::num_ansi_colors() > 1L
}



# capture.output() with a wider console, so that long test statistics are
# not wrapped before a caller picks out a line.
# The arguments are taken as unevaluated expressions and evaluated in the
# caller's frame *inside* the capture: forcing them beforehand (e.g. via
# list(...)) let a print() call write straight to the console, and its
# returned value was then printed a second time into the capture.
# Visible values are printed, invisible ones (such as print()'s return
# value) are not - as at the console, and as capture.output() does itself.
.captOut <- function(..., file = NULL, append = FALSE, width = 150) {
  opt <- options(width = width)
  on.exit(options(opt))
  exprs <- as.list(substitute(list(...)))[-1L]
  env   <- parent.frame()
  capture.output(
    for (e in exprs) {
      r <- withVisible(eval(e, env))
      if (r$visible) print(r$value)
    },
    file = file, append = append)
}


.makeEstimateResult <- function(
    est,
    lci = NULL,
    uci = NULL,
    attrs = NULL
){
  
  # unname() throughout: values arriving from quantile() carry names such
  # as "2.5%", and c(res, lci = <named scalar>) would compose these into
  # "lci.2.5%", breaking the binding est/lci/uci output convention.
  res <- c(est = unname(est))
  
  if(!is.null(lci))
    res <- c(res, lci = unname(lci))
  
  if(!is.null(uci))
    res <- c(res, uci = unname(uci))
  
  # Set attributes individually rather than assigning the whole
  # attributes() list: a wholesale assignment would drop or overwrite
  # 'names' if attrs ever carried an entry of that name.
  if(!is.null(attrs) && length(attrs)) {
    
    for(nm in names(attrs))
      attr(res, nm) <- attrs[[nm]]
    
  }
  
  res
  
}



# The table without the rows, columns, ... that contain no observations, and
# their number per dimension. One-dimensional tables are tested against the
# uniform distribution, where an empty category is an observation like any
# other, so they are left alone.
.dropEmpty <- function(x) {
  
  d <- dim(x)
  
  if (length(d) < 2L || any(d == 0L))
    return(list(tab = x, nEmpty = rep(0L, length(d))))
  
  # all zero, not a sum of 0: invalid entries (NA, negative counts) must
  # survive for the caller's checks
  keep   <- lapply(seq_along(d), function(j)
    unname(apply(x, j, function(z) !all(z %in% 0))))
  nEmpty <- vapply(keep, function(k) sum(!k), 1L)
  
  # an all-zero table would lose every cell
  if (any(nEmpty > 0L) && any(x != 0))
    x <- do.call(`[`, c(list(x), keep, list(drop = FALSE)))
  
  list(tab = x, nEmpty = nEmpty)
}



# No association is defined for a contingency table without observations or
# with a single row or column. All association measures return NA then.
# To be called with the result of .dropEmpty().
.noAssoc <- function(tab)
  any(dim(tab) < 2L) || all(tab %in% 0)

.naEstimate <- function(conf.level)
  if (is.na(conf.level)) NA_real_ else
    c(est = NA_real_, lci = NA_real_, uci = NA_real_)



# Confidence interval for the noncentrality parameter (lambda)
# of a chi-square statistic
# Author: cleaned-up version of Smithson (2001)

.chisqNcpCI <- function(chisq, df, conf = 0.95,
                          tol = 1e-6,
                          max_ncp = 1e6) {
  
  if (chisq < 0) stop("chisq must be >= 0")
  if (chisq == 0) return(c(lower = 0, upper = NA))
  
  alpha <- 1 - conf

  # pchisq(chisq, df, lambda) falls in lambda, so its value at lambda = 0
  # is the largest it can take. Where even that is below the target, the
  # bound is 0 - decided here, not inferred from a failing uniroot().
  p0 <- pchisq(chisq, df = df)

  # The roots lie near chisq - df. A fixed bracket of 1e6 did not reach
  # them for larger statistics: uniroot() failed, and the error handler
  # turned the lower bound into 0.
  hi <- max(max_ncp, 10 * chisq)

  # pchisq() with ncp is documented as reliable up to about 1e5; beyond
  # that pnchisq() stops with "not converged in 1000000 iter." and a
  # warning per call. There the noncentral chi-squared is a normal
  # distribution with mean df + ncp and variance 2 (df + 2 ncp) to a
  # skewness below 0.01, which is ample for locating a quantile.
  cdf <- function(lambda) {
    if (lambda <= 1e5)
      pchisq(chisq, df = df, ncp = lambda)
    else
      pnorm((chisq - df - lambda) / sqrt(2 * (df + 2 * lambda)))
  }

  root <- function(target) {
    if (p0 <= target)
      return(0)
    uniroot(function(lambda) cdf(lambda) - target,
            interval = c(0, hi), tol = tol)$root
  }

  c(lower = root(1 - alpha / 2), upper = root(alpha / 2))
}
