#' Describe Data
#'
#' Produce summaries of various types of variables. Descriptive statistics
#' and plots are chosen automatically depending on the class of `x`.
#' The intention is to provide a fast but rich summary with minimal typing.
#'
#' `desc()` is an S3 generic that computes basic descriptive statistics
#' depending on the class of its input. The result is an object of class
#' `"desc"` with a more specific subclass such as
#' `"desc.numeric"`, `"desc.factor"` or `"desc.data.frame"`.
#'
#' For numeric vectors, summary statistics such as mean and standard deviation
#' are computed. For factors, frequency tables are returned. For data frames,
#' `desc()` is applied column-wise.
#'
#' @name desc
#' @aliases desc desc.data.frame desc.list
#' 
#' @param x object to be described.
#' 
#' @param main character string, `NULL`, or `NA`, defining the main
#' title. By default (`main = NULL`) the title will
#' be composed as: <variable name> (<class(es)>). 
#' If `NA`, no title is printed.
#'
#' @param plotit logical. Should a plot be created? The plot type depends 
#' on the classes of the variables. Default can be defined by 
#' the option `plotit`, if it does not exist then it's set to `FALSE`.
#' 
#' @param output character string controlling the amount of printed output,
#' one of `"default"`, `"reduced"` or `"extended"`. `NULL` (default) uses
#' the option `output` (see [setDescToolsXOption()]), and `"default"` if
#' that is not set. Everything is computed in any case, so the level can
#' also be chosen when printing: `print(x, output = "extended")`.
#' The levels differ for dates, tables and the variable pairs
#' numeric ~ numeric, categorical ~ numeric and
#' categorical ~ categorical; the other descriptions accept the argument
#' but have a single level.
#' 
#' @param conf.level confidence level of the interval (default 0.95).
#' If set to `NA`, no confidence interval is calculated.
#'
#' @details
#' `desc` is a **generic function**. It dispatches to the
#' method of the class of its first argument.
#'
#' Typing `?desc` + TAB at the prompt lists all available methods.
#' You usually call `desc(x)`, but direct calls like
#' `desc.numeric(x)` are also possible.
#'
#' **Univariate descriptions**
#' \itemize{
#'   \item Numeric variables: [desc.numeric()]
#'   \item Factors and character vectors: [desc.factor()]
#'   \item Boolean variables: [desc.logical()]
#'   \item Contingency tables: [desc.table()]
#'   \item Dates: [desc.Date()]
#'   \item Time series: [desc.ts()]
#' }
#'
#' **Bivariate descriptions**
#' \itemize{
#'   \item numeric ~ numeric: [desc.nn()]
#'   \item numeric ~ qualitative: [desc.nq()]
#'   \item qualitative ~ numeric: [desc.qn()]
#'   \item qualitative ~ qualitative: [desc.qq()] 
#'      (wrapper around [desc.table()])
#' }
#' 
#' **Design**
#' The `desc` system separates:
#' \itemize{
#'   \item computation (internal `.desc_*` functions)
#'   \item printing (`print.Desc.*`)
#'   \item visualization (`plot.Desc.*`)
#' }
#'  
#' @return an object of class `"Desc"` with a subclass determined by the
#' input, such as `"Desc.numeric"` or `"Desc.qn"`
#'
#' @seealso [summary()], [plot()]

#' @rdname desc

#' @family descriptive  
#' @concept summary
#'
#'
#' @export
desc <- function(x, ...) {
  UseMethod("desc")
}


#' @rdname desc
#' @method desc list
#' @export
desc.list <- function(x, ...) {

  # lapply() over names(x) returned an empty result for an unnamed list;
  # unnamed elements are labelled by position, as print() shows them
  nms <- names(x)
  if (is.null(nms)) nms <- rep("", length(x))
  nms[!nzchar(nms)] <- sprintf("[[%d]]", which(!nzchar(nms)))

  res <- lapply(seq_along(x), function(i) {
    desc(x[[i]], main = nms[i], ...)
  })
  
  names(res) <- nms
  
  structure(
    list(
      data = res,
      n = length(x)
    ),
    class = c("Desc.list", "Desc")
  )
}


#' @rdname desc
#' @method print Desc.list
#' @export
print.Desc.list <- function(x, ...) {
  
  if(!is.null(x$abstract))
    print(x$abstract)
  
  for (nm in names(x$data)) {
    print(x$data[[nm]], ...)
  }
  
  invisible(x)
}


#' @rdname desc
#' @method desc data.frame
#' @export
desc.data.frame <- function(x, ...) {
  
  res <- desc.list(as.list(x), ...)
  
  abst <- abstract(x)
      attr(abst, which="main") <- 
        # class collapsed: a tibble has three classes, and gettextf() then
        # returned three headers
        cli::style_bold(gettextf("Describe %s (%s):", 
                                 deparse(substitute(x)),
                                 paste(class(x), collapse = ", ")))
  res$abstract <- abst     
  
  return(res)
      
}



#' @rdname desc
#' @exportS3Method
print.Desc <- function(x, ...) {
  
  # Containers never plot: every leaf print method draws its own plot
  # (via .plotIfRequested()), so plotting here as well drew each one twice.
  for (i in seq_along(x))
    print(x[[i]], ...)
  
  invisible(x)
}



#' @rdname desc
#' @exportS3Method
plot.Desc <- function(x, ...) {
  
  for (i in seq_along(x)) {
    plot(x[[i]], ...)
  }
  
  invisible(x)
}



# == internal helper functions ===============================================

# The single place where a print method turns into a plot. Called as the
# last statement of every leaf print.Desc.* method - and only there, never
# in containers such as print.Desc() or print.Desc.list().
.plotIfRequested <- function(x) {
  if (isTRUE(x$meta$plotit))
    plot(x, main = x$meta$main)
  invisible(x)
}

# Level of detail of a description: argument > option > "default".
# The print methods pass `output %||% x$meta$output`, so a level given to
# print() wins over the one given to desc().
.resolveOutput <- function(output = NULL) {

  output <- output %||% .getOption("output", "default")
  levels <- c("default", "reduced", "extended")

  i <- if (is.character(output) && length(output) == 1L)
    pmatch(output, levels) else NA_integer_

  if (is.na(i))
    stop("'output' must be one of \"default\", \"reduced\" or \"extended\"",
         call. = FALSE)

  levels[i]
}

.descMeta <- function(x, xname, main, plotit, output) {

    list(
      xname      = xname,
      label      = label(x),
      main       = main %||% xname,
      class      = class(x),
      classlabel = paste(class(x), collapse = ","),
      plotit     = plotit %||% .getOption("plotit", FALSE),
      call       = match.call(),
      timestamp  = Sys.time(),
      output     = .resolveOutput(output)
    )

}



.printHeader <- function(meta) {
  
  cat(lineSep(), "\n")
  
  if (!identical(meta$main, NA)) {
    
    header <- gettextf("%s (%s)", meta$main, 
                       paste(naReplace(meta$class, "-"), collapse=", ")) 
    
    if (.hasColor()) 
      header <- cli::style_bold(header)
    
    cat(header) 
  }
  
  if (!(is.null(meta$label) || is.na(meta$label))) {
    cat(" :", strwrap(meta$label, indent = 2, exdent = 2), sep = "\n")
    cat("\n")  
  } else {
    cat("\n")
  }
  
  cat("\n")  

}




# RStudio styles console lines beginning with "Warning message:" itself
# (grey bar), but only as plain text: ANSI codes in front defeat the
# match. So colour is left to RStudio there, and applied elsewhere.
.printWarning <- function(msg, col = cli::col_grey) {
  txt <- gettextf("Warning message:\n  %s\n", msg)
  if (!identical(Sys.getenv("RSTUDIO"), "1"))
    txt <- col(txt)
  cat(txt)
  # separate chunk: RStudio drops a blank line inside its warning block
  # cat("\u00a0\n")
}


.ChisqWarning <- function() {
  cat("\n")
  .printWarning("Exp. counts < 5: Chi-squared approx. may be incorrect!!")
}






