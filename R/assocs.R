
#' Association Measures for a Contingency Table (Internal)
#'
#' Report layer for `desc.table()`: collects the association measures
#' phi, contingency coefficient, Cramer's V, Goodman Kruskal's Gamma,
#' Kendall's Tau-b, Stuart's Tau-c, Somers' Delta, Pearson and Spearman
#' correlation, Guttman's Lambda, Theil's Uncertainty Coefficient and the
#' mutual information into a single matrix.
#'
#' Performs no computation of its own: the concordance-based ordinal
#' measures come from `ordAssocs()`, the remaining ones from their
#' respective exported functions. Its job is to collect them and
#' format the result.
#'
#' Not exported - the measures are individually available through
#' `gkGamma()`, `kendallTauA()`, `kendallTauB()`,
#' `stuartTauC()`, `somersDelta()` and `cStat()`. This
#' function exists only to assemble the block `desc.table()` prints,
#' and its shape is tied to that output rather than to a stable public contract.
#'
#' @param x a two-dimensional contingency table or matrix.
#' @param conf.level confidence level of the interval. If set to `NA`
#'   no confidence interval will be calculated. Default is 0.95.
#'
#' The first three rows (contingency coefficient, Cramer's V, Kendall's
#' Tau-b) are what `desc.table()` shows by default, the remaining ones are
#' added at `output = "extended"`.
#'
#' @return numeric matrix of class `AssocsTab`, one row per measure and
#'   the columns `est`, `lci`, and `uci`
#'
#' @noRd
.assocsTab <- function(x, conf.level = 0.95){

  # all association measures combined for table description
  ords <- ordAssocs(x, conf.level = conf.level)

  # ordAssocs() returns bare scalars when conf.level is NA and c(est, lci,
  # uci) otherwise; rbind() would recycle a scalar across all three
  # columns, so pad explicitly. Keeps every row 3 wide and the column
  # names fixed, independent of conf.level.
  .row <- function(z) if(length(z) == 3L) unname(z) else c(unname(z[1L]), NA, NA)

  # conf.level = NA is a legal value for every measure below and simply
  # suppresses the interval, so the two former branches (one passing
  # conf.level, one omitting it) were the same call twice.
  res <- rbind("Contingency Coeff." = .row(contCoef(x, conf.level = conf.level)),
               "Cramer V"           = .row(cramerV(x, conf.level = conf.level)),
               "Kendall Tau-b"      = .row(ords$tauB),
               "Goodman Kruskal Gamma" = .row(ords$gamma),
               "Stuart Tau-c"          = .row(ords$tauC),
               "Somers D R|C"          = .row(ords$somers),
               # a perfect correlation has no interval and warns about it; the NA
               # bounds say as much, and not every level prints these rows
               "Pearson Correlation"   = .row(suppressWarnings(pearsonCor(x, conf.level = conf.level))),
               "Spearman Correlation"  = .row(suppressWarnings(spearmanCor(x, conf.level = conf.level))),
               "Lambda R|C"            = .row(gkLambda(x, direction = "row", conf.level = conf.level)),
               "Lambda sym"            = .row(gkLambda(x, direction = "sym", conf.level = conf.level)),
               "Uncertainty Coeff. R|C"  = .row(uncertCoef(x, direction = "row", conf.level = conf.level)),
               "Uncertainty Coeff. sym"  = .row(uncertCoef(x, direction = "sym", conf.level = conf.level)),
               "Mutual Information"    = .row(mutInf(x)))

  colnames(res) <- c("est", "lci", "uci")

  class(res) <- c("AssocsTab", "matrix")
  return(res)
}

#' Print method for the internal AssocsTab class
#'
#' Registered (not user-facing): the class is produced only by
#' `.assocsTab()`, but S3 dispatch requires the method to be in the
#' namespace's method table, so it keeps `@exportS3Method`.
#'
#' @noRd
#' @exportS3Method print AssocsTab
print.AssocsTab <- function(x, digits = 4, ...){

  out <- fm(unclass(x), digits = digits)
  dimnames(out) <- dimnames(x)
  print(data.frame(out), quote = FALSE, ...)

  invisible(x)
}


#' Ordinal Association Measures
#'
#' Computes concordance-based association measures for two ordinal variables
#' or a contingency table, optionally with confidence intervals.
#'
#' @details
#' Let \eqn{P} and \eqn{Q} denote the numbers of concordant and discordant
#' pairs, \eqn{T_X} and \eqn{T_Y} the numbers tied on \eqn{X} and \eqn{Y},
#' \eqn{n_0=n(n-1)/2}, and \eqn{m} the smaller table dimension.
#' [conDisPairs()] returns these pair counts as `C`, `D`,
#' `Ties_X`, and `Ties_Y` and describes their calculation.
#' 
#' The measures are defined as follows:
#'
#' \describe{
#'   \item{Goodman--Kruskal \eqn{\gamma} (`gkGamma`):}{
#'     \deqn{\gamma = \frac{P-Q}{P+Q}}
#'   }
#'
#'   \item{Kendall \eqn{\tau_a} (`kendallTauA`):}{
#'     \deqn{\tau_a = \frac{P-Q}{n_0}}
#'   }
#'
#'   \item{Kendall \eqn{\tau_b} (`kendallTauB`):}{
#'     \deqn{
#'       \tau_b =
#'       \frac{P-Q}
#'       {\sqrt{(n_0-T_X)(n_0-T_Y)}}
#'     }
#'   }
#'
#'   \item{Stuart \eqn{\tau_c} (`stuartTauC`):}{
#'     \deqn{
#'       \tau_c =
#'       \frac{2m(P-Q)}
#'       {n^2(m-1)}
#'     }
#'   }
#'
#'   \item{Somers \eqn{D_{X\mid Y}} (`somersDelta`):}{
#'     \deqn{
#'       D_{X\mid Y} =
#'       \frac{P-Q}
#'       {n_0-T_Y}
#'     }
#'   }
#' }
#' Gamma and Kendall's coefficients are symmetric. 
#' 
#' Somers' \eqn{D} is
#' directional: for tables, `direction="row"` returns \eqn{D_{R|C}}
#' and `direction="column"` returns \eqn{D_{C|R}}. In vector mode,
#' `ordAssocs()` returns \eqn{D_{X|Y}}; reverse `x` and `y`
#' for the other direction. `somersDelta()` performs this reversal when
#' `direction="column"`.
#'
#' The c-statistic is used for a binary outcome and consistently ordered predictions
#' and is related to Somers D as \eqn{C_{stat}=(D+1)/2}. 
#' See [cStat()] for direct estimation of the
#' c-statistic from predicted values and a binary response.
#'
#' @name ordAssocs
#' @aliases gkGamma kendallTauB kendallTauA stuartTauC somersDelta 
#' 
#' @param x numeric or ordinal vector, or a two-dimensional contingency table.
#' @param y optional second vector of the same length as `x`.
#' @param which measure returned by `ordAssocs()`: `"all"`,
#'   `"gamma"`, `"tauA"`, `"tauB"`, `"tauC"`,
#'   `"somers"`, or `"cstat"`.
#' @param conf.level confidence level of the interval; `NA` returns only
#'   the estimate.
#' @param direction direction of Somers' \eqn{D}; `"row"` or
#'   `"column"`.
#' @param sides character string specifying the sidedness of the confidence
#'   interval (one of `"two.sided"` (default), `"left"` or
#'   `"right"`). See details in [ConfidenceIntervals()].
#'   The open side is closed at the boundary of the parameter's range -
#'   \eqn{\pm 1} for gamma, the tau family and Somers' \eqn{D}, and
#'   \eqn{[0, 1]} for the c statistic - rather than at an infinity none of
#'   them can reach.
#'
#' @return 
#'   The extractor functions return
#'   am unnamed numeric scalar if `conf.level = NA`, and otherwise a named
#'   numeric vector with elements:
#'   \describe{
#'   \item{`est`}{point estimate.}
#'   \item{`lci`}{lower confidence interval bound.}
#'   \item{`uci`}{upper confidence interval bound.}
#'  }
#'  
#'  `ordAssocs()` returns the same structure in a named 
#'  list containing the selected measures. 
#'  
#'
#' @references
#' Agresti, A. (2002) *Categorical Data Analysis*. Wiley, pp. 57--59.
#'
#' Brown, M. B. and Benedetti, J. K. (1977). Sampling behavior of tests for
#' correlation in two-way contingency tables. *JASA*, 72, 309--315.
#'
#' Goodman, L. A. and Kruskal, W. H. (1954, 1963). Measures of association
#' for cross classifications. *JASA*, 49, 732--764; 58, 310--364.
#'
#' Kendall, M. (1955) *Rank Correlation Methods*. Charles Griffin.
#'
#' Somers, R. H. (1962). A new asymmetric measure of association for ordinal
#' variables. *American Sociological Review*, 27, 799--811.
#'
#' @examples
#' # Table example:
#' tab <- as.table(rbind(
#'   c(26, 26, 23, 18,  9),
#'   c( 6,  7,  9, 14, 23)
#' ))
#'
#' ordAssocs(tab, conf.level = 0.95)
#' kendallTauB(tab, conf.level = 0.95)
#' somersDelta(tab, direction = "column")
#' 
#' # Vector example
#' x <- c(1,2,2,3,3,3,4,5)
#' y <- c(1,3,2,1,5,3,4,5)
#'
#' kendallTauA(x, y, conf.level=0.95)
#' somersDelta(x, y, direction = "column", conf.level=0.95)
#' 
#'
#' @family assoc.ordinal
#' @concept association-measure
#' @concept ordinal
#' @export
ordAssocs <- function(x, y = NULL,
                   conf.level = NA,
                   sides = c("two.sided", "left", "right"),
                   which = c("all", "gamma", "tauA", "tauB", "tauC", "somers", "cstat"),
                   direction = c("row", "column")
                   ) {

  direction <- match.arg(direction)
  sides     <- match.arg(sides)
  # 'which' uses the same spelling as the names of the returned list, so
  # no mapping between user-facing and internal names is needed. This is
  # a deliberate exception to the kebab-case rule for match.arg() enums
  # (design_rules.md 3.1.1): the strings here are selectors *for* the
  # result elements, and two spellings for one measure invite drift.
  which     <- match.arg(which)

  conf.level <- checkConfLevel(conf.level)

  # A one-sided bound at level gamma is the corresponding end of the
  # two-sided interval at level 2*gamma - 1. At or below 0.5 that level is
  # not positive and there is nothing to compute - the normal quantile
  # would turn negative and hand back the two bounds in reverse order.
  if(sides != "two.sided" && !is.na(conf.level) && conf.level <= 0.5)
    stop(gettextf(
      "a one-sided interval needs 'conf.level' above 0.5, not %g",
      conf.level), domain = NA)

  # The adjusted level goes into the machinery; 'conf.level' itself stays
  # untouched because the branches below test it for NA.
  confAdj <- if(sides == "two.sided") conf.level else 2 * conf.level - 1

  # ============================
  # XY MODE (use C++)
  # ============================
  if(!is.null(y)){

    # assoc_cpp() has no direction switch - it always treats the first
    # argument as the dependent variable. Silently returning the "row"
    # result under a "column" request would be a wrong answer, so refuse.
    if(direction != "row")
      stop("direction = \"column\" is only supported in table mode; ",
           "swap 'x' and 'y', or pass a contingency table")

    cl <- if(is.na(conf.level)) NA_real_ else confAdj
    z  <- assoc_cpp(x, y, cl)

    # a constant variable: no association defined, see .noAssoc()
    ok <- complete.cases(x, y)
    if(length(unique(x[ok])) < 2L || length(unique(y[ok])) < 2L)
      # ... except the c statistic, which is 0.5 for constant predictions
      z[!startsWith(names(z), "cstat") | is.nan(z)] <- NA_real_

    resAll <- list(
      gamma  = if(is.na(conf.level)) z["gamma"]  else z[c("gamma",  "gamma_l",  "gamma_u")],
      tauA   = if(is.na(conf.level)) z["tau_a"]  else z[c("tau_a",  "tau_a_l",  "tau_a_u")],
      tauB   = if(is.na(conf.level)) z["tau_b"]  else z[c("tau_b",  "tau_b_l",  "tau_b_u")],
      tauC   = if(is.na(conf.level)) z["tau_c"]  else z[c("tau_c",  "tau_c_l",  "tau_c_u")],
      somers = if(is.na(conf.level)) z["somers"] else z[c("somers", "somers_l", "somers_u")],
      cstat  = if(is.na(conf.level)) z["cstat"]  else z[c("cstat",  "cstat_l",  "cstat_u")]
    )

    if(is.na(conf.level))
      resAll <- lapply(resAll, unname)
    else
      resAll <- lapply(resAll, setNamesX, names = c("est", "lci", "uci"))

  } else {

    # ============================
    # TABLE MODE
    # ============================
    tab <- .dropEmpty(as.table(x))$tab

    if(length(dim(tab)) == 2L && .noAssoc(tab)){

      conDisPairs(tab)       # for its checks of the counts
      resAll <- lapply(.ordAssocRange, function(z) .naEstimate(conf.level))

    } else if(is.na(conf.level)){

      # Point estimates only - count the pairs once, here.
      cd <- conDisPairs(tab)

      C  <- unname(cd[["C"]])
      D  <- unname(cd[["D"]])
      # tau-b needs the INCLUSIVE marginal ties. conDisPairs() reports
      # exclusive ones (tied in x only, in y only), so the joint ties go
      # back in - without them tau-b came out too small whenever a cell
      # held more than one observation, and differed from the interval
      # branch, which builds its ties from the margins.
      Txy <- unname(cd[["Ties_XY"]])
      Tx  <- unname(cd[["Ties_X"]]) + Txy
      Ty  <- unname(cd[["Ties_Y"]]) + Txy

      n  <- sum(tab)
      n0 <- n * (n - 1) / 2
      S  <- C - D

      m      <- min(dim(tab))
      ni     <- if(direction == "row") colSums(tab) else rowSums(tab)
      denom  <- n0 - sum(ni * (ni - 1) / 2)
      somers <- S / denom

      resAll <- list(
        gamma  = S / (C + D),
        tauA   = S / n0,
        tauB   = S / sqrt((n0 - Tx) * (n0 - Ty)),
        tauC   = 2 * S * m / (n^2 * (m - 1)),
        somers = somers,
        cstat  = (somers + 1) / 2
      )

    } else {

      # .tableAssocCI() recomputes the point estimates alongside the
      # variances from the same pair counts, so calling conDisPairs()
      # here as well would count every pair twice.
      resAll <- .tableAssocCI(tab, confAdj, direction)[
        c("gamma", "tauA", "tauB", "tauC", "somers", "cstat")]
      resAll <- lapply(resAll, setNamesX, names = c("est", "lci", "uci"))
    }
  }

  # 'sides' is applied here and not in .ordAssocResult(), because
  # ordAssocs(which = "all") reports six measures with two different
  # ranges - and the range is only known per measure.
  if(!is.na(conf.level))
    resAll <- .ordAssocApplySides(resAll, sides)

  # ============================
  # SELECT WHICH
  # ============================
  if(which != "all")
    resAll <- resAll[which]

  return(resAll)
}


# == extractors ===============================================================

# Parameter range per measure, for applySides(). Gamma, the tau family
# and Somers' D are signed and live in [-1, 1]; the c statistic is a
# concordance probability and lives in [0, 1]. An unbounded side would
# claim a value none of them can take.
#' @noRd
.ordAssocRange <- list(
  gamma  = c(-1, 1),
  tauA   = c(-1, 1),
  tauB   = c(-1, 1),
  tauC   = c(-1, 1),
  somers = c(-1, 1),
  cstat  = c( 0, 1)
)


#' @noRd
.ordAssocApplySides <- function(resAll, sides) {

  nms <- names(resAll)

  out <- lapply(seq_along(resAll), function(i) {

    rng <- .ordAssocRange[[nms[[i]]]]

    # a new measure without a recorded range must not silently inherit
    # somebody else's bounds
    if(is.null(rng))
      stop(gettextf("no parameter range is recorded for measure %s",
                    dQuote(nms[[i]], FALSE)), domain = NA)

    v <- resAll[[i]]

    c(est = unname(v[[1L]]),
      applySides(unname(v[2:3]), sides, lo = rng[[1L]], hi = rng[[2L]]))
  })

  names(out) <- nms
  out
}


# .ordAssocResult() lives in ordAssocResult.R


#' @rdname ordAssocs
#' @export
gkGamma <- function(x, y = NULL,
                    conf.level = NA,
                    sides = c("two.sided", "left", "right")) {

  sides <- match.arg(sides)

  # gamma is symmetric in rows and columns, so no direction is passed
  res <- ordAssocs(
    x = x,
    y = y,
    which = "gamma",
    conf.level = conf.level,
    sides = sides
  )

  .ordAssocResult(res, conf.level)
}


#' @rdname ordAssocs
#' @export
kendallTauA <- function(x, y = NULL,
                        conf.level = NA,
                        sides = c("two.sided", "left", "right")) {

  sides <- match.arg(sides)

  res <- ordAssocs(
    x = x,
    y = y,
    which = "tauA",
    conf.level = conf.level,
    sides = sides
  )

  .ordAssocResult(res, conf.level)
}


#' @rdname ordAssocs
#' @export
kendallTauB <- function(x, y = NULL,
                        conf.level = NA,
                        sides = c("two.sided", "left", "right")) {

  sides <- match.arg(sides)

  res <- ordAssocs(
    x = x,
    y = y,
    which = "tauB",
    conf.level = conf.level,
    sides = sides
  )

  .ordAssocResult(res, conf.level)
}


#' @rdname ordAssocs
#' @export
stuartTauC <- function(x, y = NULL,
                       conf.level = NA,
                       sides = c("two.sided", "left", "right")) {

  sides <- match.arg(sides)

  # conf.level is validated once, in ordAssocs() - the copy that used to
  # stand here said "a single value" where the shared check says "a single
  # number", so the two wrappers and the parent gave three wordings for
  # one condition
  if(!is.null(y) && !is.null(dim(x)) && length(dim(x)) > 1L)
    stop("'y' must not be given when 'x' is a contingency table")

  res <- ordAssocs(
    x = x,
    y = y,
    which = "tauC",
    conf.level = conf.level,
    sides = sides
  )

  .ordAssocResult(res, conf.level)
}


#' @rdname ordAssocs
#' @export
somersDelta <- function(x, y = NULL,
                        conf.level = NA,
                        sides = c("two.sided", "left", "right"),
                        direction = c("row", "column")
                        ) {

  direction <- match.arg(direction)
  sides     <- match.arg(sides)

  # conf.level is validated once, in ordAssocs()

  if(is.null(y)) {

    res <- ordAssocs(
      x = x,
      which = "somers",
      direction = direction,
      conf.level = conf.level,
      sides = sides
    )

  } else {

    if(!is.null(dim(x)) && length(dim(x)) > 1L)
      stop("'y' must not be given when 'x' is a contingency table")

    if(direction == "column") {
      tmp <- x
      x <- y
      y <- tmp
    }

    res <- ordAssocs(
      x = x,
      y = y,
      which = "somers",
      conf.level = conf.level,
      sides = sides
    )
  }

  .ordAssocResult(res, conf.level)
}



# == internal helper ==========================================================

# Delta-method variance from an influence contribution psi that is already
# scaled by 1/n (as every psi in .tableAssocCI() is):
#
#   Var(theta.hat) = ( E psi^2 - (E psi)^2 ) / n
#                  = sum(n_ij psi_ij^2) - sum(n_ij psi_ij)^2 / n
#
# For gamma and Somers' D the centring term is algebraically zero
# (sum(n_ij psi_ij) == 0), which is why it could be omitted there without
# harm. For tau-a and tau-c it is NOT zero: sum(n_ij psi_ij) equals
# 2 * tau, so dropping it inflates the variance - most visibly at the
# boundary, where a perfectly concordant table produced a variance of
# 4/n instead of 0.
#' @noRd
.influenceVar <- function(tab, psi, n)
  max(sum(tab * psi^2) - sum(tab * psi)^2 / n, 0)


#' @noRd
.tableAssocCI <- function(tab, conf.level = 0.95, direction = "row"){

  # The C++ core takes an IntegerMatrix and truncates 2.5 to 2 on the way
  # in; without the shared checks the interval belonged to another table.
  .checkPairTable(tab)

  cd <- condis_pairs_tab_cpp(tab)

  piC <- cd$pi.c
  piD <- cd$pi.d

  nr <- nrow(tab)
  nc <- ncol(tab)

  n  <- sum(tab)
  S  <- cd$C - cd$D
  n0 <- n * (n - 1) / 2

  rowSum <- rowSums(tab)
  colSum <- colSums(tab)

  # ============================
  # SOMERS
  # ============================
  # The cell term needs the marginal total of the *independent* variable
  # at cell (i, j), i.e. a matrix that is constant along the dependent
  # dimension. Recycling the bare margin vector against the piC/piD
  # matrices fills column-major, which is only correct when the margin
  # has nrow(tab) elements - so direction = "column" happened to work
  # while the default direction = "row" silently used a transposed term.
  if(direction == "row"){
    ni    <- colSum
    niMat <- matrix(ni, nrow = nr, ncol = nc, byrow = TRUE)
  } else {
    ni    <- rowSum
    niMat <- matrix(ni, nrow = nr, ncol = nc)
  }

  tDen   <- n0 - sum(ni * (ni - 1) / 2)
  psiS   <- (tDen * (piC - piD) - S * (n - niMat)) / tDen^2
  varS   <- .influenceVar(tab, psiS, n)
  somers <- S / tDen

  # ============================
  # GAMMA
  # ============================
  denomG <- cd$C + cd$D
  psiG   <- ((piC - piD) * denomG - S * (piC + piD)) / denomG^2
  varG   <- .influenceVar(tab, psiG, n)
  gamma  <- S / denomG

  # ============================
  # TAU-A
  # ============================
  psiA <- (piC - piD) / n0
  varA <- .influenceVar(tab, psiA, n)
  tauA <- S / n0

  # ============================
  # TAU-C
  # ============================
  m    <- min(dim(tab))
  k    <- 2 * m / (n^2 * (m - 1))
  psiC <- k * (piC - piD)
  varC <- .influenceVar(tab, psiC, n)
  tauC <- k * S

  # ============================
  # TAU-B
  # ============================
  ti <- rowSum
  uj <- colSum
  n1 <- sum(ti * (ti - 1) / 2)
  n2 <- sum(uj * (uj - 1) / 2)
  tauB <- S / sqrt((n0 - n1) * (n0 - n2))

  # 'prob' and 'tDen' above are spelled out rather than reusing the base
  # names pi and T, which they would mask inside this function.
  prob   <- tab / n
  pdiff  <- (piC - piD) / n
  Pdiff  <- 2 * S / n^2

  rowsum <- rowSums(prob)
  colsum <- colSums(prob)
  rowmat <- matrix(rep(rowsum, nc), ncol = nc)
  colmat <- matrix(rep(colsum, nr), nrow = nr, byrow = TRUE)

  delta1 <- sqrt(1 - sum(rowsum^2))
  delta2 <- sqrt(1 - sum(colsum^2))

  # wrong:
  # tauphi <- (2 * pdiff + Pdiff * colmat) * delta2 * delta1 +
  #   (Pdiff * rowmat * delta2) / delta1
  
  tauphi <- 2 * pdiff * delta1 * delta2 +
    Pdiff * rowmat * delta2 / delta1 +
    Pdiff * colmat * delta1 / delta2

  # tauphi is on the O(1) scale (built from probabilities), not the
  # O(1/n) scale of the psi above, hence the explicit centring and the
  # trailing division by n here rather than a call to .influenceVar().
  sigma2B <- ((sum(prob * tauphi^2) - sum(prob * tauphi)^2) /
                (delta1 * delta2)^4) / n

  if(sigma2B < .Machine$double.eps * 10) sigma2B <- 0

  # ============================
  # CI helper
  # ============================
  z <- qnorm(1 - (1 - conf.level) / 2)

  mk <- function(est, var, lo = -1, hi = 1){
    se <- sqrt(var)
    c(est = est,
      lci = max(est - z * se, lo),
      uci = min(est + z * se, hi))
  }

  list(
    somers = mk(somers, varS),
    gamma  = mk(gamma,  varG),
    tauA   = mk(tauA,   varA),
    tauB   = mk(tauB,   sigma2B),
    tauC   = mk(tauC,   varC),
    # the c-statistic is a probability: its interval is bounded by [0, 1],
    # not by [-1, 1] like the rank correlations above
    cstat  = mk((somers + 1) / 2, varS / 4, lo = 0, hi = 1)
  )
}
