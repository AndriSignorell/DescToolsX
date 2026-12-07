
#' Describe a Contingency Table
#'
#' Computes and displays a comprehensive set of descriptive statistics and
#' association measures for a contingency table (r x c or 2 x 2). The function
#' is also dispatched for `matrix` and cross-classified factor pairs via
#' `Desc.qq` and `Desc.matrix`.
#'
#' @param x a `table` or `matrix` object. For the formula interface,
#'   use `desc(y ~ x, data)` which dispatches to this function
#'   automatically.
#' @param prop character string controlling which proportions are shown in the
#'   cross-tabulation. One of `"rows"`, `"cols"`, `"total"`, or
#'   `"no"` (frequencies only). If `NULL` (default), `"rows"` is used,
#'   and all three proportions at `output = "extended"`; an explicit
#'   value is always respected.
#' @param output character string controlling the amount of printed output,
#'   one of `"default"`, `"reduced"` or `"extended"`. `NULL` (default)
#'   falls back to the level stored in the object when printing, and to
#'   the option `output` (see [setDescToolsXOption()]) in `desc()`.
#'   See Details for what each level produces.
#' @param conf.level numeric, confidence level for all confidence intervals.
#'   Default is `0.95`.
#' @param \dots further arguments passed to or from other methods.
#' @param main main title for the plot.
#' @param plotit whether a plot is produced automatically.
#' @param printHeader whether the header is printed.
#'
#' @name desc.table
#' @details
#' The `output` argument controls which statistics are displayed. All
#' of them are computed in any case; the lists below describe the printed
#' output. The cross-tabulation always shows the frequencies together with
#' the proportions selected by `prop`.
#'
#' **2 x 2 tables**
#' \itemize{
#'   \item `output = "reduced"`: chi-squared test with Yates continuity
#'     correction, Fisher's exact test
#'   \item `output = "default"`: additionally McNemar's test and a table
#'     of odds ratio, relative risks (col1, col2) and proportion difference,
#'     each with confidence interval
#'   \item `output = "extended"`: additionally the uncorrected Pearson chi-squared
#'     test, and relative risks (row1, row2), Cramér's V and Cohen's h in
#'     the table of estimates
#' }
#'
#' **r x c tables**
#' \itemize{
#'   \item `output = "reduced"`: Pearson chi-squared test
#'   \item `output = "default"`: additionally the G-test (log likelihood
#'     ratio) and the Mantel-Haenszel chi-squared test, and the point
#'     estimates of the first three association measures
#'   \item `output = "extended"`: the full table of nominal and ordinal association
#'     measures with confidence intervals (Cramér's V, contingency
#'     coefficient, lambda, uncertainty coefficient, mutual information,
#'     gamma, tau-b, tau-c, Somers' D, Pearson and Spearman correlation)
#' }
#'
#' **Table types:**
#'
#' For **r x c tables** (arbitrary number of rows and columns) all
#' nominal and ordinal association measures listed above are available.
#' For **2 x 2 tables** the output additionally includes tests and
#' measures specific to the 2 x 2 case (Fisher's exact, McNemar, odds ratio,
#' relative risk, proportions difference).
#'
#' **Dispatching:**
#'
#' `desc.matrix` and `desc.qq` both redirect to `desc.table`.
#' When called via the formula interface `desc(y ~ x, data)`, the type
#' of `y` and `x` is known and ordinal-specific measures
#' (tau-b and above) are activated automatically when both variables are
#' `ordered` factors.
#'
#' **Empty rows and columns:**
#'
#' Rows and columns without observations, such as unused factor levels, are
#' shown in the table, but left out of all tests and association measures.
#' A note is printed. If fewer than two rows or columns remain, only the
#' table is shown.
#'
#' @section Plots:
#' The plot method [pharos::plot.Desc.table()] is part of pharos; its help
#' page documents `which` and all further arguments. The displays are
#' drawn by [pharos::plotMosaic()], [pharos::plotAssoc()] and
#' [pharos::plotHeatmap()], among others.
#'
#' @return an object of class `c("Desc.table", "Desc")`.
#'   The object is a list containing all computed statistics and is intended
#'   to be used via its `print` and `plot` methods.
#'
#' @seealso
#'   [desc()] for the generic function and formula interface,
#'   [desc.qq()] for categorical ~ categorical via the formula interface,
#'   [desc.numeric()] for univariate numeric descriptions,
#'   [desc.factor()] for univariate factor descriptions,
#'   [stats::chisq.test()], [stats::fisher.test()],
#'   [cramerV()], [oddsRatio()]
#'
#'   Plot method: [pharos::plot.Desc.table()]
#'
#' @examples
#' # from an existing table
#' tab <- table(Pizza$driver, Pizza$area)
#' desc(tab)
#' desc(tab, prop = "rows", output = "extended")
#'
#' # 2x2 table — additional measures are shown automatically
#' tab2 <- tab[1:2, 1:2]
#' desc(tab2)
#'
#' # formula interface — dispatches to desc.table internally
#' desc(driver ~ area, data = Pizza)
#'
#' # from a matrix
#' m <- matrix(c(153, 153, 167, 123, 108, 109, 89, 122, 167),
#'             nrow = 3, byrow = TRUE,
#'             dimnames = list(c("Brent","Camden","Westminster"),
#'                             c("Allanah","Maria","Rhonda")))
#' desc(m, output = "reduced")
#'
#' # plots, see pharos::plot.Desc.table()
#' desc(tab, plotit = FALSE) |> plot(which = 4)
#'
#' @family desc
#' @concept data-description
#' @concept descriptive-statistics
#' @concept table-manipulation
NULL



#' @method desc table
#' @rdname desc.table
#' @export
desc.table <- function(x, conf.level = 0.95, prop = NULL,
                       main = NULL, output = NULL, plotit = NULL,
                       ...) {

  # Empty rows and columns, e.g. unused factor levels left over by a subset,
  # stay in the table shown, but have no part in the tests and measures:
  # their expected counts are 0, and the statistics became NaN or stopped.
  e  <- .dropEmpty(x)
  xi <- e$tab
  
  hasCells <- all(dim(x) > 0L)
  testable <- sum(x) > 0 && 
    if (length(dim(x)) == 1L) length(x) >= 2L else sum(dim(xi) >= 2L) >= 2L
  
  ttype <- if (identical(dim(xi), c(2L, 2L))) {
    "t2x2"
  } else if (length(dim(x)) > 2) {
    "tndim"
  } else if (length(dim(x)) < 2) {
    "t1dim"
  } else {
    "trxc"
  }
  
  # single-row or single-column tables keep the r x c layout, but there is
  # nothing to test
  t2x2 <- testable && ttype == "t2x2"
  trxc <- testable && ttype %in% c("t2x2", "trxc")
  
  r.chisq <- if (testable) .chisqIndependence(xi)
  
  res <- list(
    
    meta = .descMeta(x, deparse(substitute(x)), main, plotit, output),
    
    n = sum(x),
    dim = dim(x),
    nEmpty = e$nEmpty,
    testable = testable,
    # unique = NULL,
    ttype = ttype,
    conf.level = conf.level,
    chisq.test = r.chisq, 
    chisq.test.cont = if (t2x2) {
                        .chisqIndependence(xi, correct = TRUE)
                      } else { NULL },
    loglik.chisq.test = if (testable && ttype != "tndim") {
                          suppressWarnings(gTest(xi))
                        } else { NULL },
    mh.test = if (trxc) mantelTrendTest(xi) else NULL,
    fisher.test = if (t2x2) fisher.test(xi) else NULL,
    mcnemar.test = if (t2x2) mcnemar.test(xi),
    or = if (t2x2) oddsRatio(xi, conf.level = conf.level),
    relRisk1 = if (t2x2) {
      relRisk(xi, conf.level = conf.level, method = "wald", delta = 0)
    },
    relRisk2 = if (t2x2) {
      relRisk(revX(xi, margin = 2), conf.level = conf.level, method = "wald", delta = 0)
    },
    propdiff = if (t2x2) {
      binomDiffCI(xi[1,1], sum(xi[1,]), xi[2,1], sum(xi[2,]), 
                  conf.level = conf.level, 
                  method = "miettinen-nurminen")
    },
    relRisk1r = if (t2x2) {
      relRisk(t(xi), conf.level = conf.level, method = "wald", 
              delta = 0)
    },
    relRisk2r = if (t2x2) {
      relRisk(t(revX(xi, margin = 1)), conf.level = conf.level, method = "wald", delta = 0)
    },
    cohenH = if (t2x2) {
      cohenH(xi, conf.level = conf.level)
    },
    assocs = if (trxc) {
      .assocsTab(xi, conf.level = conf.level)
    } else {
      NULL
    },
    tab = x,
    pfreq = prop.table(x),
    pfreqr = if (ttype != "t1dim") prop.table(x, 1) else NULL,
    pfreqc = if (ttype != "t1dim") prop.table(x, 2),
    perctab = if (ttype == "t1dim") {
      freq(x)
    } else if (ttype == "tndim") {
      NULL
    } else {
      if (hasCells) percTable(x, margins=c(1,2), prop=prop %||% "rows", ...)
    },
    # shown at output = "extended", unless the proportions were chosen
    # explicitly; computed here so that print() can switch the level
    perctabExt = if (hasCells && is.null(prop) && ttype %in% c("t2x2", "trxc")) {
      percTable(x, margins=c(1,2), prop=c("rows","cols","total"), ...)
    },
    approx.ok = if (!testable) {
      TRUE
    } else if (ttype == "tndim") {
      r.chisq$approx.ok
    } else {
      !(any(r.chisq$expected < 5) && is.finite(r.chisq$parameter))
    }
  )

  
  class(res) <- c("Desc.table", "Desc")
  return(res)
  
}




#' @rdname desc.table
#' @export
desc.matrix <- desc.table 
                       

#' @rdname desc.table
#' @export
desc.array <- desc.table 


#' @rdname desc.table
#' @export
print.Desc.table <- function(x, output = NULL, printHeader=TRUE, ...) {
  
  output   <- .resolveOutput(output %||% x$meta$output)
  reduced  <- output == "reduced"
  extended <- output == "extended"
  
  if(printHeader)
    .printHeader(x$meta)
  
  # x[c(6, 8)] <- NULL
  
  footnote <- .getOption("footnote")[1]

  # legend for the footnote marker on a table of estimates with intervals;
  # printed wherever such a table is printed
  printCiLegend <- function() {
    out <- gettextf("\n%s\n%s %s%s conf. level\n",
                    strrep("\u2500", 20),
                    footnote, x$conf.level * 100, "%")
    cat(if (.hasColor()) cli::col_silver(out) else out)
  }
  
  noteCol <- function(txt) cat(cli::col_cyan(paste0("  Note: ", txt, "\n")))
  
  printEmptyNote <- function() {
    if (x$n == 0)
      return(noteCol("the table is empty, no tests computed"))
    k    <- x$nEmpty
    what <- if (length(x$dim) == 2L) c("row(s)", "column(s)")
            else paste("level(s) in dimension", seq_along(k))
    if (any(k > 0))
      noteCol(paste(paste(paste(k, "empty", what)[k > 0], collapse = ", "),
                    "ignored in tests and measures"))
    if (!x$testable)
      noteCol(if (length(x$dim) == 1L) "fewer than two categories, no tests computed"
              else "fewer than two non-empty rows or columns, no tests computed")
  }
  
  if (x$ttype == "tndim") { # multdim table
    
    if(printHeader)
      cat("Summary: \n",
          "n: ", fm(x$n, fmt = "abs.sty"), ", ",
          length(x$dim), "-dim table: ", paste(x$dim, collapse = " x "),
          "\n\n",
          sep = ""
        )
    
    print(ftable(addmargins(x$tab, c(1, length(x$dim)))))
    cat("\n")

    printEmptyNote()
    if (x$testable) cat(gettextf(
      "%s\n  X-squared = %s, df = %s, p-value = %s",
      x[["chisq.test"]][["method"]],
      fm(x[["chisq.test"]][["statistic"]], digits = 3),
      x[["chisq.test"]][["parameter"]],
      fm(x[["chisq.test"]][["p.value"]], fmt = "p")
    ), "\n", sep = "")
    if (!x$approx.ok) {
      cat(cli::col_red("\nWarning message:\n  Exp. counts < 5: Chi-squared approx. may be incorrect!!\n"))
    }
    
    cat("\n")
  } else { # <= 2-dimensional table
    
    
    if (x$ttype == "t1dim") { # 1-dim table ****
      cat("Summary: \n",
          "n: ", fm(x$n, fmt = "abs.sty"),
          ", rows: ", x$dim[1],
          "\n\n",
          sep = ""
      )
      if (x$testable) cat("Pearson's Chi-squared test (1-dim uniform):\n  ",
          .captOut(x$chisq.test)[5], "\n\n",
          sep = ""
      )
      if (!x$approx.ok) {
        cat(cli::col_cyan("  Note: expected counts < 5 in some cells\n"))
      }

      print(x$perctab)
      printEmptyNote()
      
    } else { # 2-dim tabl *****
      
      if (!is.null(attr(x, "missings"))) {
        missn <- paste(",", attr(x, "missings"), paste = "")
      } else {
        missn <- ""
      }
      
      # 1. summary --------------------------------------------
      if(printHeader)
        cat("Summary: \n",
            "n: ", fm(x$n, fmt = "abs.sty"),
            ", rows: ", fm(x$dim[1], fmt = "abs.sty"),
            ", columns: ", fm(x$dim[2], fmt = "abs.sty"),
            missn,
            "\n\n",
            sep = ""
        )
      
      # 2. data --------------------------------------------
      perctab <- (if (extended) x$perctabExt) %||% x$perctab %||% x$tab
      print(perctab)
      cat("\n\n")
      
      # 3. inference --------------------------------------------
      printEmptyNote()
      
      if (!x$testable) {
        # nothing to report
      } else if (x$ttype == "t2x2") {
        if (extended) {
          cat("Pearson's Chi-squared test:\n  ",
              .captOut(x$chisq.test)[5], "\n",
              sep = ""
          )
        }
        if (!x$approx.ok) {
          cat(cli::col_cyan("  Note: expected counts < 5 in some cells\n"))
        }
        cat("Pearson's Chi-squared test (cont. adj):\n  ",
            .captOut(x$chisq.test.cont)[5], "\n",
            sep = ""
        )
        cat("Fisher's exact test ",
            .captOut(x$fisher.test)[5], "\n",
            sep = ""
        )
        
        if (!reduced) {
          cat("", .captOut(x$mcnemar.test)[5], "\n", sep = "")
        }

        if (!reduced) {
          cat("\n")
          if (!extended) {
            m <- ftable(fm(rbind(
              "odds ratio    " = x$or,
              "rel. risk (col1)  " = x$relRisk1,
              "rel. risk (col2)  " = x$relRisk2,
              "prop. diff        " = x$propdiff
            ), digits = 3, align = "\\r"))
          } else {
            m <- ftable(fm(rbind(
              "odds ratio    " = x$or,
              "rel. risk (col1)  " = x$relRisk1,
              "rel. risk (col2)  " = x$relRisk2,
              "rel. risk (row1)  " = x$relRisk1r,
              "rel. risk (row2)  " = x$relRisk2r,
              "prop. diff        " = x$propdiff,
              "Cramer's V        " = x$assocs["Cramer V", ],
              "Cohen's H         " = x$cohenH
            ), digits = 3, align = "\\r"))
          }
          attr(m, "col.vars")[[1]][1] <- "est"
          txt <- capture.output(print(m))
          txt[1] <- paste(txt[1], footnote, sep = "")
          cat(txt, sep = "\n")
          # the legend used to sit in the r x c branch behind a
          # `|| ttype == "t2x2"` that could never be true there, so the
          # marker on this table was never explained
          printCiLegend()
        }
      } else {
        # we report chisquare without cont-corr for rxc and with cont-corr for 2x2 by default
        cat("Pearson's Chi-squared test:\n  ",
            .captOut(x$chisq.test)[5], "\n",
            sep = ""
        )
        if (!x$approx.ok) {
          cat(cli::col_cyan("  Note: expected counts < 5 in some cells\n"))
        }
        
        if (!reduced) {
          
          # Log-likelihood chi-squared (G2) test of independence (homogeneity)
          cat("Log likelihood ratio (G-test) test of independence:\n  ",
              .captOut(x$loglik.chisq.test)[5], "\n",
              sep = ""
          )
          # Mantel-Haenszel ChiSquared (linear hypothesis)
          cat("Mantel-Haenszel Chi-squared:\n  ",
              .captOut(x$mh.test)[5], "\n",
              sep = ""
          )
        }
        

      switch(output,
             "reduced" = {
               cat("\n")
             },
             "default" = {
               cat("\n")
               printCharMatrix(fm(x$assocs[1:3, 1], 3))
               cat("\n")
               
             },
             "extended" = {
               cat("\n")
                 print(fm(as.data.frame(x$assocs),
                          fmt="num.sty", naForm = "-  "),
                       print.gap=3)
             }
      )
      
      if (extended)
        printCiLegend()
    }
    
  }
  }
  
  # an empty table has nothing to draw
  if (x$n == 0)
    return(invisible(x))
  
  .plotIfRequested(x)
}


# == internal helper functions =================================================

.chisqIndependence <- function(x, correct = FALSE) {
  
  d <- dim(x)
  n <- sum(x)
  
  O <- x

  if (length(d) == 1L) {
    # 1-dim: goodness of fit against the uniform distribution. The
    # "independence" expectation of a single margin is the margin itself,
    # which gave X-squared = 0 and p = 1 for every 1-dim table.
    E  <- rep(n / d, d)
    df <- d - 1L
  } else {
    # expected values under complete (mutual) independence
    marg_probs <- lapply(seq_along(d), function(j) {
      prop.table(margin.table(x, j))
    })
    E  <- Reduce(function(a, b) outer(a, b), marg_probs) * n
    # prod(d - 1) is right for 2 dimensions only; mutual independence
    # in k dimensions has prod(d) - 1 - sum(d - 1), cf. summary.table()
    df <- prod(d) - 1L - sum(d - 1L)
  }
  
  stat <- if (correct && identical(d, c(2L, 2L))) {
    sum((pmax(abs(O - E) - 0.5, 0))^2 / E)
  } else {
    sum((O - E)^2 / E)
  }
  
  structure(
    list(
      statistic = c("X-squared" = stat),
      parameter = c("df" = df),
      p.value   = pchisq(stat, df, lower.tail = FALSE),
      method    = if (correct && identical(d, c(2L, 2L)))
        "Pearson's Chi-squared test with Yates' continuity correction"
      else
        "Pearson's Chi-squared test for independence",
      expected  = E,
      approx.ok = !any(E < 5)
    ),
    class = "htest"
  )
}
