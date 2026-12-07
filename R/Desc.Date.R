#' Descriptive statistics for calendar date variables
#'
#' Computes a structured descriptive summary for objects of class
#' `"Date"`. The description focuses on time-axis characteristics
#' (range, span, coverage, quantiles) and distributional structure over
#' weekdays and months.
#'
#' In addition to core time-axis statistics, observed and expected
#' frequencies for weekdays and months are calculated together with
#' standardized residuals and chi-square p-values. The function also
#' performs heuristic detection of suspicious sentinel dates (e.g.,
#' extreme future or implausibly early values) to highlight potential
#' data-quality issues.
#'
#' @inheritParams desc
#'
#' @param wprobs numeric vector of length 7 specifying expected
#' probabilities for weekdays (Monday to Sunday). The default is a
#' uniform distribution `rep(1/7, 7)`.
#'
#' @param mprobs numeric vector of length 12 specifying expected
#' probabilities for months (January to December). If `NULL`
#' (default), probabilities proportional to the number of days per month
#' in a non-leap year are used.
#'
#' @details
#' The core time-axis summary includes:
#' \itemize{
#'   \item Number of observations and missing values
#'   \item Minimum and maximum date
#'   \item Span in days (`max - min`)
#'   \item Number of unique observed days
#'   \item Coverage: proportion of observed days relative to the total
#'         number of calendar days within the observed range
#'   \item Fundamental quantiles (5\%, 25\%, 50\%, 75\%, 95\%)
#'   \item Interquartile range (IQR) in days
#' }
#'
#' Weekday and month distributions are compared to their expected
#' probabilities using chi-square goodness-of-fit tests.
#'
#' Standardized residuals are defined as
#' \deqn{(Observed - Expected) / sqrt(Expected)}.
#' They describe the magnitude and direction of deviation from the
#' expected distribution.
#'
#' Sentinel detection is based on simple heuristics such as extremely
#' large future dates or implausibly early calendar dates. It is meant
#' as a diagnostic aid rather than a formal validation procedure.
#'
#' @return an object of class `c("Desc.Date", "Desc")` with components:
#' \describe{
#'   \item{`core`}{time-axis statistics.}
#'   \item{`weekday`}{observed and expected weekday counts, standardized
#'     residuals, and p-value.}
#'   \item{`month`}{observed and expected month counts, standardized
#'     residuals, and p-value.}
#'   \item{`sentinel`}{heuristic data-quality diagnostics: `flag`,
#'     `reason` (character vector of all triggered checks, empty if
#'     none), `lowest`, `highest`.}
#'   \item{`meta`}{metadata.}
#' }
#'
#' @seealso [desc()], [print.Desc.Date()], [plot.Desc.Date()]
#'
#' @method desc Date
#' @family desc
#' @concept data-description
#' @concept date-handling
#' @concept descriptive-statistics
#'
#' @export
desc.Date <- function(x,
                      main    = NULL,
                      plotit  = NULL,
                      output = NULL,
                      wprobs  = rep(1/7, 7),
                      mprobs  = NULL,
                      ...) {

  # ------------------------------
  # Basic handling

  xname  <- deparse1(substitute(x))
  nTotal <- length(x)
  ok     <- !is.na(x)
  xOk    <- x[ok]
  n      <- length(xOk)

  if (n == 0L)
    return(.descAllNA(x, xname, main, plotit, output))

  if (is.null(main))
    main <- xname

  # ------------------------------
  # Core statistics

  minD       <- min(xOk)
  maxD       <- max(xOk)
  span       <- as.numeric(maxD - minD)
  uniqueDays <- length(unique(xOk))
  coverage   <- uniqueDays / (span + 1)

  qProbs <- c(.05, .25, .50, .75, .95)
  qVals  <- as.Date(quantile(as.numeric(xOk), probs = qProbs, names = FALSE),
                    origin = "1970-01-01")
  names(qVals) <- c("q05", "q25", "median", "q75", "q95")

  iqrDays <- as.numeric(qVals["q75"] - qVals["q25"])

  # ------------------------------
  # Weekday distribution

  # format.Date, not strftime(): the latter goes through as.POSIXlt(tz = "")
  # and must not be allowed to depend on the session time zone
  wdNum    <- as.integer(format(xOk, "%u"))     # 1 = Monday ... 7 = Sunday
  wdObs    <- tabulate(wdNum, nbins = 7)
  wdLevels <- weekdays(as.Date("2023-01-02") + 0:6)
  names(wdObs) <- wdLevels

  if (length(wprobs) != 7)
    stop("wprobs must have length 7.")
  wprobs <- wprobs / sum(wprobs)

  wdChi    <- suppressWarnings(chisq.test(wdObs, p = wprobs))
  wdExp    <- wdChi$expected
  wdStdres <- wdChi$stdres

  # ------------------------------
  # Month distribution

  moNum    <- as.integer(format(xOk, "%m"))
  moObs    <- tabulate(moNum, nbins = 12)
  refMonths <- as.Date(paste0("2023-", sprintf("%02d", 1:12), "-01"))
  moLevels  <- months(refMonths)
  names(moObs) <- moLevels

  if (is.null(mprobs)) {
    monthDays <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)
    mprobs    <- monthDays / sum(monthDays)
  }

  if (length(mprobs) != 12)
    stop("mprobs must have length 12.")
  mprobs <- mprobs / sum(mprobs)

  moChi    <- suppressWarnings(chisq.test(moObs, p = mprobs))
  moExp    <- moChi$expected
  moStdres <- moChi$stdres

  # ------------------------------
  # Sentinel detection

  # all reasons are collected - each check used to overwrite the previous
  # one, so a vector with both 1899-01-01 and 9999-12-31 reported only
  # the sentinel year
  yrs <- as.integer(format(xOk, "%Y"))
  sentinelReason <- c(
    "Date far in future (possible open-ended coding)"
      [maxD > Sys.Date() + 365],
    "Very early date (possible default value)"
      [minD < as.Date("1900-01-01")],
    "Suspicious sentinel year detected"
      [any(yrs %in% c(2099, 2999, 3000, 9999))]
  )
  sentinelFlag <- length(sentinelReason) > 0L

  sentinelInfo <- list(
    flag   = sentinelFlag,
    reason = sentinelReason,
    lowest  = minD,
    highest = maxD
  )

  # ------------------------------
  # Assemble result

  res <- list(

    meta = .descMeta(x, xname, main, plotit, output),

    core = list(
      length     = nTotal,
      n          = n,
      nMissing   = nTotal - n,
      min        = minD,
      max        = maxD,
      span       = span,
      uniqueDays = uniqueDays,
      coverage   = coverage,
      quantiles  = qVals,
      iqrDays    = iqrDays
    ),

    weekday = list(
      observed = wdObs,
      expected = wdExp,
      stdres   = wdStdres,
      p.value  = wdChi$p.value
    ),

    month = list(
      observed = moObs,
      expected = moExp,
      stdres   = moStdres,
      p.value  = moChi$p.value
    ),

    sentinel = sentinelInfo
  )

  class(res) <- c("Desc.Date", "Desc")
  return(res)
}


#' Print method for `"Desc.Date"` objects
#'
#' Prints a structured summary of a `"Desc.Date"` object as created
#' by [desc()]. The output includes core time-axis statistics
#' such as range, span, coverage and fundamental quantiles.
#'
#' Depending on `output`, weekday and month
#' distributions are shown including observed and expected counts,
#' standardized residuals and chi-square p-values.
#'
#' Standardized residuals are displayed together with a directional
#' deviation marker using "+" and "-" symbols. These markers reflect
#' the magnitude and direction of deviation from expectation but do not
#' represent separate hypothesis tests.
#'
#' @param x an object of class `"Desc.Date"`.
#'
#' @param output character string controlling the amount of printed
#' output. If `NULL` (default), the level given to [desc()] is used.
#'
#' \describe{
#'   \item{`"reduced"`}{core statistics only (range, span, coverage,
#'               quantiles, and sentinel detection)}
#'   \item{`"default"`}{additionally prints weekday distribution with observed
#'            counts, expected counts, standardized residuals and
#'            chi-square p-value}
#'   \item{`"extended"`}{additionally prints month distribution}
#' }
#'
#' @param ... further arguments passed to underlying print methods.
#'
#' @return `x`, invisibly. Called for its side effect of printing the
#'   summary to the console.
#'
#' @details
#' Weekday and month distributions are compared to their expected
#' probabilities as defined in [desc()].
#'
#' Standardized residuals are computed as
#' \deqn{(Observed - Expected) / sqrt(Expected)}.
#' Larger absolute values indicate stronger deviations from the expected
#' distribution.
#'
#' Sentinel values (e.g., extreme future dates such as 3000-01-01 or
#' implausibly early dates) are reported as potential data-quality issues.
#'
#' @method print Desc.Date
#' @export
print.Desc.Date <- function(x, output = NULL, ...) {

  .printHeader(x$meta)

  output <- .resolveOutput(output %||% x$meta$output)
  core   <- x$core

  # -------------------------
  # Core (always)

  m <- with(core, .printCore(length, n, nMissing, uniqueDays))
  m <- cbind(m,
             c("coverage", fm(core$coverage, fmt = "%", digits = 1), ""),
             c("span", gettextf("%s days", fm(core$span, fmt = "abs.sty")), ""))
  m <- rbind(m,
             rep("", ncol(m)),
             cbind(
               c("median", fm(core$quantiles["median"], fmt = "yyyy-MM-dd")),
               c("iqr",    gettextf("%s days", core$iqrDays)),
               c("range     ", format(core$min)),
               c("", paste0("- ", format(core$max))),
               rep("", 2),
               rep("", 2)
             ))

  printCharMatrix(m, align = "right", sep = 2, showRowNames = FALSE, useCliStyle = TRUE)
  cat("\n")

  if (x$sentinel$flag)
    cat("\n\u26A0 Sentinel detected:",
        paste(x$sentinel$reason, collapse = "; "), "\n")

  # .plotIfRequested() at every exit: the early returns skipped it, so
  # plotit = TRUE never took effect for dates
  if (output == "reduced")
    return(.plotIfRequested(x))

  # -------------------------
  # Weekday block

  cat("\nWeekday distribution:\n\n")

  wd  <- x$weekday
  out <- data.frame(
    level  = names(wd$observed),
    obs    = wd$observed,
    perc   = fm(proportions(wd$observed), fmt = "%", digits = 1),
    stdres = round(wd$stdres, 2),
    dev    = .residMark(wd$stdres),
    row.names = NULL
  )
  out <- cbind(out[, 1:4], " ", out[, 5])
  colnames(out) <- c("level", "obs", "perc", "stdres", "", "dev")
  printCharMatrix(out, align = c(rep("right", 5), "left"), showRowNames = FALSE, useCliStyle = TRUE)
  .printFootnote(gettextf("Chi-squared p-value: %s", fm(wd$p.value, fmt = "p")))

  if (output == "default")
    return(.plotIfRequested(x))

  # -------------------------
  # Month block

  cat("\nMonth distribution:\n\n")

  mo   <- x$month
  out2 <- data.frame(
    level  = names(mo$observed),
    obs    = as.numeric(mo$observed),
    perc   = fm(proportions(mo$observed), fmt = "%", digits = 1),
    stdres = round(mo$stdres, 2),
    dev    = .residMark(mo$stdres),
    row.names = NULL
  )
  out2 <- cbind(out2[, 1:4], " ", out2[, 5])
  colnames(out2) <- c("level", "obs", "perc", "stdres", "", "dev")
  printCharMatrix(out2, align = c(rep("right", 5), "left"), showRowNames = FALSE, useCliStyle = TRUE)
  .printFootnote(gettextf("Chi-squared p-value: %s", fm(mo$p.value, fmt = "p")))

  .plotIfRequested(x)
}


#' Plot Method for Desc.Date Objects
#'
#' Bar plots of the weekday or month distribution of a date variable.
#'
#' @param x an object of class `"Desc.Date"`.
#' @param main main title for the plot; defaults to the title stored in
#'   `x$meta$main`.
#' @param which integer vector selecting the plots to draw: `1` (default)
#'   for the weekdays, `2` for the months.
#' @param ... further arguments passed to [pharos::plotBar()].
#'
#' @return `x`, invisibly
#'
#' @seealso [desc.Date()], [pharos::plotBar()]
#'
#' @examples
#' d <- desc(Pizza$date, plotit = FALSE)
#' plot(d)
#' plot(d, which = 2)
#'
#' @method plot Desc.Date
#' @export
plot.Desc.Date <- function(x, main = x$meta$main, which = 1, ...) {

  # abbreviated labels: barplot() drops full names that do not fit
  bars <- function(height, labels)
    pharos::plotBar(setNamesX(height, labels), main = main, ...)

  for (j in which) {

    switch(as.character(j),
           "1" = bars(x$weekday$observed, format(as.Date("2023-01-02") + 0:6, "%a")),
           "2" = bars(x$month$observed, format(as.Date(paste0("2023-", 1:12, "-01")), "%b")),
           warning(gettextf("No plot defined for which = %s (valid: 1-2).", j))
    )
  }

  invisible(x)
}


# == internal helper functions ================================================

.residMark <- function(z) {
  cut(z,
      breaks = c(-Inf, -3, -2, -1.5, 1.5, 2, 3, Inf),
      labels = c("---", "--", "-", "", "+", "++", "+++"),
      right  = FALSE)
}

.printCore <- function(nTotal, n, nMissing, uniqueN) {
  m <- rbind(
    c("length", "n", "NAs", "unique"),
    fm(c(nTotal, n, nMissing, uniqueN), fmt = style("abs.sty")),
    c("",
      fm(n        / nTotal, fmt = "%", digits = 1),
      fm(nMissing / nTotal, fmt = "%", digits = 1),
      "")
  )
  return(m)
}


# .printMatrix <- function(m, justify = "left", padding = 2) {
# 
#   m      <- as.matrix(m)
#   mChar  <- apply(m, 2, as.character)
#   ncols  <- ncol(mChar)
# 
#   if (length(justify) == 1)
#     justify <- rep(justify, ncols)
#   if (length(justify) != ncols)
#     stop("Length of 'justify' must be 1 or equal to number of columns.")
# 
#   colWidths <- sapply(seq_len(ncols), function(j) {
#     max(nchar(c(colnames(mChar)[j], mChar[, j])))
#   })
# 
#   if (ncols > 1)
#     colWidths[1:ncols] <- colWidths[1:ncols] + padding
# 
#   header <- mapply(function(x, w, j) format(x, width = w, justify = j),
#                    colnames(mChar), colWidths, justify)
#   cat(cli::style_bold(paste(header, collapse = ""), "\n"))
# 
#   for (i in seq_len(nrow(mChar))) {
#     row <- mapply(function(x, w, j) format(x, width = w, justify = j),
#                   mChar[i, ], colWidths, justify)
#     cat(paste(row, collapse = ""), "\n")
#   }
# 
#   invisible(NULL)
# }



.printFootnote <- function(x, len = 20) {
  cat(gettextf("\n%s\n%s \n\n", strrep("\u2500", len), x))
}
