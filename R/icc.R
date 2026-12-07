
#' Intraclass Correlation Coefficient (ICC)
#'
#' Computes intraclass correlation coefficients (ICC) according to
#' Shrout and Fleiss (1979) and McGraw and Wong (1996).
#'
#' The ICC is a measure of reliability for ratings of \eqn{n} subjects
#' by \eqn{k} raters. The specific coefficient depends on three design
#' decisions:
#'
#' \itemize{
#'   \item **model**: one-way or two-way ANOVA design
#'   \item **definition**: agreement or consistency
#'   \item **unit**: single rating or average of k ratings
#' }
#'
#' The six classical Shrout--Fleiss cases are:
#'
#' \tabular{lll}{
#' model \tab definition \tab unit \cr
#' one-way \tab agreement   \tab single   (ICC1)  \cr
#' one-way \tab agreement   \tab average  (ICC1k) \cr
#' two-way \tab agreement   \tab single   (ICC2)  \cr
#' two-way \tab agreement   \tab average  (ICC2k) \cr
#' two-way \tab consistency \tab single   (ICC3)  \cr
#' two-way \tab consistency \tab average  (ICC3k) \cr
#' }
#'
#' For `model = "one-way"` only `definition = "agreement"` is meaningful.
#'
#' Confidence intervals can be computed using different inference methods:
#'
#' \itemize{
#'   \item `"anova"`: exact F-based intervals following Shrout and Fleiss (1979)
#'   \item `"reml"`: variance components estimated via REML. Point
#'     estimate only; no confidence interval is available for this method.
#'   \item `"boot"`: nonparametric percentile bootstrap
#' }
#'
#' @param x numeric matrix or data frame with subjects in rows and raters in
#' columns.
#' @param model character string, either `"one-way"` or `"two-way"`.
#' @param definition character string, either `"agreement"` or
#' `"consistency"`.
#' @param unit character string, either `"single"` or `"average"`.
#' 
#' @param method character string specifying the estimation and confidence
#' interval method; defaults to `"anova"`.
#' 
#' @param conf.level confidence level of the interval. If set to `NA`
#'   (the default), only the point estimate is returned.
#' @param sides character string specifying the sidedness of the confidence
#'   interval (one of `"two.sided"` (default), `"left"` or
#'   `"right"`). See [ConfidenceIntervals()]. The open side of a
#'   one-sided interval is reported at 1 above and at `-Inf` below: the
#'   F-based bounds of the ANOVA method are not restricted to
#'   \eqn{[0, 1]}, and clamping them would change two-sided results.
#'   One-sided intervals require `conf.level > 0.5`.
#'
#' @param na.rm logical; if `TRUE`, complete cases are used. With
#'   `FALSE` (default) and missing ratings the result is `NA`, since the
#'   mean squares assume a complete subjects x raters layout.
#' @param \dots additional arguments. For `method = "boot"`,
#' the number of bootstrap resamples can be specified via `R`.
#'
#' @return if `conf.level = NA`, a numeric scalar. Otherwise a named
#' numeric vector with elements:
#' \describe{
#'   \item{`est`}{point estimate of the intraclass correlation.}
#'   \item{`lci`}{lower confidence interval bound.}
#'   \item{`uci`}{upper confidence interval bound.}
#' }
#'
#' @section Random number generation:
#' `method = "boot"` resamples subjects and therefore advances R's
#' global random number generator. Call [base::set.seed()]
#' beforehand for reproducible intervals.
#'
#' @details
#' ICC(1) is based on a one-way random effects ANOVA and measures
#' absolute agreement. ICC(2) assumes raters are randomly sampled
#' and generalizable, while ICC(3) assumes a fixed set of raters.
#'
#' The average forms (k) reflect the reliability of the mean of k raters
#' and correspond to the Spearman--Brown adjusted reliability.
#'
#' The ANOVA-based confidence intervals follow the exact formulas
#' of Shrout and Fleiss (1979), including the variance approximation
#' for ICC(2).
#'
#' @references
#' Shrout, P. E., Fleiss, J. L. (1979).
#' Intraclass correlations: uses in assessing rater reliability.
#' *Psychological Bulletin*, 86, 420--428.
#'
#' McGraw, K. O., Wong, S. P. (1996).
#' Forming inferences about some intraclass correlation coefficients.
#' *Psychological Methods*, 1, 30--46.
#'
#' @examples
#' #example from Shrout and Fleiss (1979)
#' sf <- matrix(c( 9, 2, 5, 8,    6, 1, 3, 2,    8, 4, 6, 8,     
#'                 7, 1, 2, 6,   10, 5, 6, 9,    6, 2, 4, 7),
#'       ncol=4, byrow=TRUE,
#'       dimnames=list(c("S1","S2","S3","S4","S5","S6"), 
#'                     c("J1","J2","J3","J4"))  )
#' 
#' icc(sf)
#' 
#' # get all versions
#' args <- formals(icc)[c("model","definition","unit")]
#' grid <- expand.grid(lapply(args, eval), 
#'                     stringsAsFactors = FALSE)[-c(4,8),]
#'                     
#' out <- apply(grid, 1, function(row)
#'   icc(sf,
#'       model = row["model"],
#'       definition = row["definition"],
#'       unit  = row["unit"],
#'       method = "anova",
#'       conf.level = 0.95) )
#'       
#' t(simplify2array(out))
#'
#' @rdname icc
#' @family assoc.agreement
#' @concept agreement
#' @concept reliability
#' @concept variance-component
#' @export
icc <- function(x,
                conf.level = NA,
                sides = c("two.sided","left","right"),
                method = c("anova","reml","boot"),
                model = c("two-way","one-way"),
                definition  = c("agreement","consistency"),
                unit  = c("single","average"),
                na.rm = FALSE,
                ...) {
  
  
  # Shrout & Fleiss	Deine API	McGraw & Wong
  # ICC(1)	one-way_agreement_single	    Single_raters_absolute
  # ICC(1k)	one-way_agreement_average	  Average_raters_absolute
  # ICC(2)	two-way_agreement_single	    Single_raters_absolute
  # ICC(2k)	two-way_agreement_average	  Average_raters_absolute
  # ICC(3)	two-way_consistency_single	  Single_raters_consistency
  # ICC(3k)	two-way_consistency_average	Average_raters_consistency
  
  model  <- match.arg(model)
  definition   <- match.arg(definition)
  unit   <- match.arg(unit)
  method <- match.arg(method)
  sides  <- match.arg(sides)

  # A one-way design has no rater effect to hold constant, so consistency
  # is undefined. The switch() in .iccEstimateAnova() has no entry for the
  # combination and returned NULL, which travelled out of icc() as NULL -
  # or, with conf.level set, as a two-element vector missing its est. The
  # documented example works around it by dropping rows 4 and 8 of the
  # grid, a sign that the case was known but never refused.
  if(model == "one-way" && definition == "consistency")
    stop("definition = \"consistency\" is not defined for model = \"one-way\"; ",
         "a one-way design has no rater effect", call. = FALSE)

  checkConfLevel(conf.level)
  checkFlag(na.rm)

  # The F-based and the percentile intervals are both built from two
  # one-sided bounds at alpha/2 each, so a one-sided interval is the
  # two-sided one at 2 * conf.level - 1 with its other side opened.
  if(!is.na(conf.level) && sides != "two.sided" && conf.level <= 0.5)
    stop("'conf.level' must exceed 0.5 for a one-sided interval", call. = FALSE)
  
  dots <- list(...)
  
  # extract bootstrap arguments
  R <- if(!is.null(dots$R)) dots$R else 1000
  checkCount(R, min = 1L, name = "R")
  
  if(inherits(x,"formula"))
    x <- raterFrame(x)
  
  ratings <- as.matrix(x)

  if(!is.numeric(ratings))
    stop("ratings must be numeric", call. = FALSE)

  if(na.rm) {
    ratings <- na.omit(ratings)
  } else if(anyNA(ratings)) {
    # aov() drops the incomplete rows on its own, and the mean squares of
    # an unbalanced layout went into formulas that assume a balanced one:
    # a number came back, just not an ICC
    return(if(is.na(conf.level)) NA_real_
           else c(est = NA_real_, lci = NA_real_, uci = NA_real_))
  }

  if(nrow(ratings) < 2L || ncol(ratings) < 2L)
    stop("at least 2 subjects and 2 raters with complete ratings are needed",
         call. = FALSE)
  
  if(method == "anova" || method == "boot") {
    estObj <- .iccEstimateAnova(ratings, model, definition, unit)
  } else {
    estObj <- .iccEstimateReml(ratings, model, definition, unit)
  }
  
  if(!is.na(conf.level)) {
    confAdj <- if(sides == "two.sided") conf.level else 2 * conf.level - 1
    ci <- .iccCI(estObj, ratings, confAdj,
                 model, definition, unit, method, R)
    res <- c(est = estObj$est,
             applySides(unname(ci), sides, lo = -Inf, hi = 1))
  } else {
    res <- estObj$est
  }
  
  return(res)
}

############################################################
## ANOVA Estimator
############################################################

.iccEstimateAnova <- function(ratings, model, definition, unit) {
  
  ns <- nrow(ratings)
  nr <- ncol(ratings)
  
  df_long <- data.frame(
    value = as.vector(ratings),
    subject = factor(rep(seq_len(ns), times = nr)),
    rater   = factor(rep(seq_len(nr), each = ns))
  )
  
  aov_tab <- summary(aov(value ~ subject + rater, data=df_long))[[1]]
  
  MSB <- aov_tab["subject","Mean Sq"]
  MSJ <- aov_tab["rater","Mean Sq"]
  MSE <- aov_tab["Residuals","Mean Sq"]
  
  MSW <- (aov_tab["rater","Sum Sq"] +
            aov_tab["Residuals","Sum Sq"]) /
    (aov_tab["rater","Df"] +
       aov_tab["Residuals","Df"])
  
  icc1  <- (MSB - MSW) / (MSB + (nr - 1) * MSW)
  icc2  <- (MSB - MSE) /
    (MSB + (nr - 1) * MSE + nr * (MSJ - MSE) / ns)
  icc3  <- (MSB - MSE) / (MSB + (nr - 1) * MSE)
  
  icc1k <- (MSB - MSW) / MSB
  icc2k <- (MSB - MSE) / (MSB + (MSJ - MSE) / ns)
  icc3k <- (MSB - MSE) / MSB
  
  est <- switch(paste(model,definition,unit,sep="_"),
                "one-way_agreement_single"    = icc1,
                "one-way_agreement_average"   = icc1k,
                "two-way_agreement_single"    = icc2,
                "two-way_agreement_average"   = icc2k,
                "two-way_consistency_single"  = icc3,
                "two-way_consistency_average" = icc3k)
  
  list(est=est, icc2=icc2,
       MSB=MSB, MSJ=MSJ, MSE=MSE, MSW=MSW,
       ns=ns, nr=nr)
}

############################################################
## REML Estimator
############################################################

.iccEstimateReml <- function(ratings, model, definition, unit) {
  
  if(!requireNamespace("lme4", quietly=TRUE))
    stop("Package 'lme4' required for REML.")
  
  ns <- nrow(ratings)
  nr <- ncol(ratings)
  
  df_long <- data.frame(
    value = as.vector(ratings),
    subject = factor(rep(seq_len(ns), times = nr)),
    rater   = factor(rep(seq_len(nr), each = ns))
  )
  
  # By name, not by position: the one-way branch used vc$vcov[1] and [2],
  # which relies on VarCorr() ordering subject before Residual.
  getVc <- function(fit, grp) {
    vc <- as.data.frame(lme4::VarCorr(fit))
    vc$vcov[vc$grp == grp]
  }

  if(model=="one-way") {

    fit <- lme4::lmer(value ~ 1 + (1|subject), df_long, REML=TRUE)
    sigma_s <- getVc(fit, "subject")
    sigma_r <- 0
    sigma_e <- getVc(fit, "Residual")

  } else {

    fit <- lme4::lmer(value ~ 1 + (1|subject)+(1|rater), df_long, REML=TRUE)
    sigma_s <- getVc(fit, "subject")
    sigma_r <- getVc(fit, "rater")
    sigma_e <- getVc(fit, "Residual")

  }

  # definition and unit were ignored entirely: the function always returned the
  # single-rating ABSOLUTE-agreement coefficient, so
  # icc(x, method = "reml", unit = "average") silently gave the same
  # number as unit = "single", and definition = "consistency" the same as
  # definition = "agreement".
  #
  # consistency drops the rater variance from the denominator, agreement
  # keeps it; the average form divides the error terms by nr, which is the
  # Spearman-Brown adjustment written in variance components.
  icc <- if(unit == "single") {

    sigma_s / if(definition == "consistency") sigma_s + sigma_e
              else sigma_s + sigma_r + sigma_e

  } else {

    sigma_s / if(definition == "consistency") sigma_s + sigma_e / nr
              else sigma_s + (sigma_r + sigma_e) / nr

  }

  list(est = icc, ns = ns, nr = nr,
       sigmaS = sigma_s, sigmaR = sigma_r, sigmaE = sigma_e)
}

############################################################
## CI Dispatcher
############################################################

.iccCI <- function(obj, ratings, conf.level,
                   model, definition, unit, method, R) {
  
  switch(method,
         anova = .iccCIAnova(obj, conf.level, model, definition, unit),
         reml  = .iccCIReml(obj, conf.level),
         boot  = .iccCIBoot(ratings, conf.level,
                            model, definition, unit, R)
  )
}

############################################################
## ANOVA CI  (Shrout & Fleiss exact)
############################################################

.iccCIAnova <- function(obj, conf.level, model, definition, unit) {
  
  alpha <- 1 - conf.level
  
  MSB <- obj$MSB; MSJ <- obj$MSJ
  MSE <- obj$MSE; MSW <- obj$MSW
  ns  <- obj$ns;  nr  <- obj$nr
  icc2 <- obj$icc2
  
  if(model=="one-way") {
    
    F  <- MSB/MSW
    df1 <- ns-1
    df2 <- ns*(nr-1)
    
    FL <- F/qf(1-alpha/2,df1,df2)
    FU <- F*qf(1-alpha/2,df2,df1)
    
    if(unit=="single") {
      lwr <- (FL-1)/(FL+nr-1)
      upr <- (FU-1)/(FU+nr-1)
    } else {
      lwr <- 1-1/FL
      upr <- 1-1/FU
    }
    
  } else if(model=="two-way" && definition=="consistency") {
    
    F  <- MSB/MSE
    df1 <- ns-1
    df2 <- (ns-1)*(nr-1)
    
    FL <- F/qf(1-alpha/2,df1,df2)
    FU <- F*qf(1-alpha/2,df2,df1)
    
    if(unit=="single") {
      lwr <- (FL-1)/(FL+nr-1)
      upr <- (FU-1)/(FU+nr-1)
    } else {
      lwr <- 1-1/FL
      upr <- 1-1/FU
    }
    
  } else {
    
    Fj <- MSJ/MSE
    
    vn <- (nr-1)*(ns-1)*
      ( (nr*icc2*Fj + ns*(1+(nr-1)*icc2)-nr*icc2)^2 )
    
    vd <- (ns-1)*nr^2*icc2^2*Fj^2 +
      (ns*(1+(nr-1)*icc2)-nr*icc2)^2
    
    v <- vn/vd
    
    F_upper <- qf(1-alpha/2,ns-1,v)
    F_lower <- qf(1-alpha/2,v,ns-1)
    
    L <- ns*(MSB-F_upper*MSE)/
      (F_upper*(nr*MSJ+(nr*ns-nr-ns)*MSE)+ns*MSB)
    
    U <- ns*(F_lower*MSB-MSE)/
      (nr*MSJ+(nr*ns-nr-ns)*MSE+ns*F_lower*MSB)
    
    if(unit=="single") {
      lwr <- L
      upr <- U
    } else {
      lwr <- L*nr/(1+L*(nr-1))
      upr <- U*nr/(1+U*(nr-1))
    }
  }
  
  c(lwr,upr)
}

############################################################
## REML CI (Wald on Fisher-z)
############################################################

.iccCIReml <- function(obj, conf.level) {

  # The former body read
  #
  #     z  <- atanh(obj$est)
  #     se <- 1/sqrt(50)          # <- a constant
  #     c(tanh(z - qnorm(...)*se), tanh(z + qnorm(...)*se))
  #
  # The standard error did not depend on the number of subjects, the
  # number of raters, or the fitted variance components, so the interval
  # was exactly as wide for ns = 10 as for ns = 10000 - the 50 amounts to
  # a fixed n of 53 - while being documented as a REML "Wald
  # approximation". A number that looks like a confidence interval and is
  # not one is worse than none.
  #
  # A defensible interval needs the sampling covariance of the variance
  # components, which lme4 does not expose directly; the usual route is a
  # profile or parametric bootstrap over the fit (lme4::confint.merMod).
  # Until that exists, refuse.
  stop("confidence intervals for method = \"reml\" are not implemented; ",
       "use method = \"anova\" for the exact F-based interval, ",
       "or method = \"boot\"", call. = FALSE)
}

############################################################
## Bootstrap CI (percentile)
############################################################

.iccCIBoot <- function(ratings, conf.level,
                       model, definition, unit, R) {
  
  alpha <- 1-conf.level
  ns <- nrow(ratings)
  
  vals <- replicate(R,{
    idx <- sample(seq_len(ns),replace=TRUE)
    .iccEstimateAnova(ratings[idx,,drop=FALSE],
                      model,definition,unit)$est
  })

  # a resample that draws the same subject throughout has no between-
  # subject variation and gives NaN, on which quantile() stops
  bad <- !is.finite(vals)
  if(all(bad))
    stop("no bootstrap resample gave a finite ICC", call. = FALSE)
  if(any(bad)) {
    warning(sum(bad), " of ", R, " bootstrap resamples gave no finite ICC ",
            "and were dropped", call. = FALSE)
    vals <- vals[!bad]
  }
  
  unname(quantile(vals, c(alpha/2, 1-alpha/2)))
}
