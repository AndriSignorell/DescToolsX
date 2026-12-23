

#' @param formula formula of the form `y ~ x`, or `y ~ 1` for a single
#'   variable. With several terms on the right-hand side, `y` is described
#'   by each of them in turn. See [Formulas].
#' @param data optional matrix or data frame containing the variables in the
#'   formula. If omitted, they are taken from `environment(formula)`.
#' @param subset optional expression specifying a subset of observations,
#'   evaluated in `data` and applied before missing values are handled.
#' @param na.action function specifying how missing values are handled. The
#'   default [na.pass()] keeps incomplete cases, so that they are counted
#'   and reported; [na.omit()] drops them beforehand.
#' @rdname desc
#' @method desc formula
#' @export
desc.formula <- function(formula, data, subset, na.action = na.pass,
                         main = NULL, output = NULL, plotit = NULL, ...) {
  
  call <- match.call()
  
  # the subset as written, for the title of a one-sample description
  subsetExpr <- if (!missing(subset)) substitute(subset)
  
  # ── One resolveFormula() call per right-hand side term ─────────────────────
  # Built from this function's own call, as resolveFormulaFromCall() does:
  # data and subset are handed on unevaluated and evaluated in the caller's
  # frame, so that 'subset' is evaluated in 'data' as in lm(). The former
  # do.call() with list(data = data) forced 'data' and failed without it
  # ("argument "data" is missing"); only the formula differs per term.
  rfCall <- call[c(1L, match(c("data", "subset"), names(call), 0L))]
  rfCall[[1L]]     <- quote(resolveFormula)
  rfCall$na.action <- na.action
  rfCall$allowed   <- c("one-sample", "n-sample-independent", "numeric-numeric")
  callerEnv        <- parent.frame()
  
  # names of the arguments in '...', read without evaluating them
  dotNames <- ...names()
  nDots    <- ...length()
  
  # ── Zielgrösse und RHS-Terme bestimmen ─────────────────────────────────────
  y_name  <- deparse1(formula[[2L]])
  x_names <- attr(terms(formula), "term.labels")
  
  # y ~ 1 has no term label; without this it returned an empty result
  if (!length(x_names))
    x_names <- "1"
  
  res <- lapply(x_names, function(nm) {
    
    rfCall$formula <- as.formula(paste(y_name, "~", nm),
                                 env = environment(formula))
    rf <- eval(rfCall, callerEnv)
    
    # ── Variablen aus rf ──────────────────────────────────────────────────────
    y <- rf$x                                                 # response
    
    # 'group' (categorical) and 'predictor' (continuous) are distinct
    # fields under the resolveFormula() contract - reading rf$group for
    # a numeric-numeric design returns NULL and silently degrades the
    # pair to a one-sample case, failing downstream with
    # "Unknown type combination: n".
    xi <- switch(rf$type,
                 "one-sample"      = NULL,
                 "numeric-numeric" = rf$predictor,
                 rf$group)                                     # n-sample-independent
    
    # ── one-sample: direkt zu desc() ─────────────────────────────────────────
    # the title shows the subset only if there is one ("y[NULL]" otherwise)
    if (rf$type == "one-sample")
      return(desc(y,
                  main    = main %||% (if (is.null(subsetExpr)) y_name
                                       else gettextf("%s[%s]", y_name,
                                                     deparse1(subsetExpr))),
                  plotit  = plotit,
                  output  = output, ...))
    
    # ── Typ bestimmen ─────────────────────────────────────────────────────────
    ty   <- .typeOf(y)
    type <- if (is.null(xi)) ty else paste0(ty, .typeOf(xi))
    
    FUN <- switch(type,
                  "nn" = .descNN,
                  "nq" = .descNQ,
                  "qn" = .descQN,
                  "qq" = .descQQ,
                  stop(gettextf("Unknown type combination: %s", type))
    )
    
    # which method is chosen depends on the data, so an argument meant for
    # one pair type (breaks for qn) reached another and died there with
    # "unused argument" - or was swallowed by a '...' without a word
    .checkDescDots(dotNames, nDots, type, y_name, nm)
    
    structure(
      list(
        meta = .descMetaXY(nm, y_name, main, plotit, output,
                           gettextf("Desc.%s", type), call = call),
        pair = .calcPairSummary(xi, y),
        res  = FUN(y, xi, ...),
        data = list(x = xi, y = y)
      ),
      class = c(gettextf("Desc.%s", type), "Desc")
    )
  })
  
  names(res) <- x_names
  class(res) <- c("Desc", "list")
  res
}




# == internal helper functions ===============================================



.descMetaXY <- function(xname, yname, main, plotit, output, class, call){
  
  list(
    xname      = xname,
    yname      = yname,
    label      = NA,
    main       = main %||% gettextf("%s ~ %s (%s)", yname, xname, deparse(call$data)),
    class      = class,
    label      = NULL, 
    #    classlabel = paste(class(x), collapse = ","),
    plotit     = plotit %||% .getOption("plotit", FALSE),
    call       = call,
    timestamp  = Sys.time(),
    output     = .resolveOutput(output)
  )
  
}



# Arguments a pair type accepts via '...' of desc.formula(): the formals
# of its computing function, without the data arguments and without those
# desc.formula() handles itself. qq goes through desc.table(), whose '...'
# ends in percTable().
.descDotArgs <- function(type) {
  
  nms <- switch(type,
                "nn" = names(formals(.descNN)),
                "nq" = names(formals(.descNQ)),
                "qn" = names(formals(.descQN)),
                "qq" = c(names(formals(desc.table)),
                         names(formals(percTable))))
  
  # margins: desc.table() sets it for percTable() itself, passing it
  # again would fail with "matched by multiple actual arguments"
  setdiff(unique(nms),
          c("x", "y", "g", "...", "main", "plotit", "output", "margins"))
}


.checkDescDots <- function(dotNames, nDots, type, yname, xname) {
  
  if (nDots == 0L)
    return(invisible())
  
  if (is.null(dotNames) || !all(nzchar(dotNames)))
    stop("further arguments to desc() must be named", call. = FALSE)
  
  ok  <- .descDotArgs(type)
  bad <- setdiff(dotNames, ok)
  
  if (length(bad)) {
    lbl <- c(n = "numeric", q = "categorical")[strsplit(type, "")[[1L]]]
    stop(gettextf(
      "%s %s not used for %s ~ %s (%s ~ %s, see ?desc.%s). Valid: %s",
      if (length(bad) == 1L) "argument" else "arguments",
      paste0("'", bad, "'", collapse = ", "),
      yname, xname, lbl[1L], lbl[2L], type,
      if (length(ok)) paste0("'", ok, "'", collapse = ", ") else "none"),
      call. = FALSE)
  }
  
  invisible()
}



.calcPairSummary <- function(x, y) {
  
  nTotal   <- length(x)
  ok       <- complete.cases(x, y)
  nValid   <- sum(ok)
  nMissing <- nTotal - nValid
  
  pctValid   <- 100 * nValid   / nTotal
  pctMissing <- 100 * nMissing / nTotal
  
  isCat <- function(v) is.factor(v) || is.character(v) || is.logical(v)
  
  nGroups <- NA_integer_
  
  if (isCat(x) && !isCat(y)) {
    nGroups <- length(unique(x[ok]))
  } else if (!isCat(x) && isCat(y)) {
    nGroups <- length(unique(y[ok]))
  } else if (isCat(x) && isCat(y)) {
    nGroups <- nrow(unique(cbind(x[ok], y[ok])))
  }
  
  strOut <- gettextf("Summary:\npairs: %s, valid: %s (%s), missings: %s (%s)%s\n\n",
                     fm(nTotal,            fmt = "abs.sty"),
                     fm(nValid,            fmt = "abs.sty"),
                     fm(pctValid / 100,    fmt = "per.sty"),
                     fm(nMissing,          fmt = "abs.sty"),
                     fm(pctMissing / 100,  fmt = "per.sty"),
                     if(xor(isCat(x), isCat(y))) gettextf(", groups: %s", fm(nGroups, fmt = "abs.sty")) else ""
  )
  
  list(
    nTotal          = nTotal,
    nValid          = nValid,
    nMissing        = nMissing,
    pctValid        = pctValid,
    pctMissing      = pctMissing,
    nGroups         = nGroups,
    nMissingGroups  = sum(is.na(x)),
    pctMissingGroups = sum(is.na(x)) / nTotal,
    strOut          = strOut
  )
}



# only used in this context...
.typeOf <- function(x) {
  if (is.numeric(x)) return("n")
  if (is.factor(x) || is.character(x) || is.logical(x)) return("q")
  stop("Unsupported type")
}
