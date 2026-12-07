# Empty rows and columns and degenerate tables give the same kind of answer
# in every association measure, see ?Association

m  <- as.table(rbind(c(3, 4, 5), c(2, 2, 1)))
m0 <- as.table(rbind(cbind(m, 0), 0))

single <- list(row      = as.table(rbind(c(3, 4, 5))),
               col      = as.table(cbind(c(3, 4))),
               emptyRow = as.table(rbind(c(0, 0), c(3, 4))),
               emptyCol = as.table(cbind(c(3, 4), c(0, 0))))

funs <- c("cramerV", "contCoef", "gkLambda", "gkTau", "uncertCoef",
          "gkGamma", "kendallTauA", "kendallTauB", "stuartTauC",
          "somersDelta", "pearsonCor", "spearmanCor", "tschuprowT", "phiCoef")

# all variants of a function worth testing: each direction it has
calls <- function(nm) {
  FUN <- get(nm)
  dir <- eval(formals(FUN)$direction)
  if (is.null(dir)) list(FUN) else
    lapply(dir, function(d) function(...) FUN(..., direction = d))
}

hasCI <- function(nm) "conf.level" %in% names(formals(get(nm)))


test_that("empty rows and columns do not change an association measure", {
  for (nm in c(funs, "mutInf")) for (f in calls(nm)) {
    expect_equal(f(m0), f(m), info = nm)
    if (hasCI(nm)) {
      set.seed(1); a <- f(m0, conf.level = 0.95)
      set.seed(1); b <- f(m,  conf.level = 0.95)
      expect_equal(a, b, info = nm)
    }
  }
})

test_that("a single row or column gives NA, silently", {
  for (nm in funs) for (f in calls(nm)) for (z in names(single)) {
    lbl <- paste(nm, z)
    expect_no_warning(r <- f(single[[z]]))
    expect_identical(unname(r), NA_real_, info = lbl)
    if (hasCI(nm)) {
      expect_no_warning(r <- f(single[[z]], conf.level = 0.95))
      expect_identical(r, c(est = NA_real_, lci = NA_real_, uci = NA_real_),
                       info = lbl)
    }
  }
  for (z in single)
    expect_equal(mutInf(z), 0)
})

test_that("a degenerate table does not mask an invalid call", {
  for (nm in Filter(hasCI, setdiff(funs, c("pearsonCor", "spearmanCor"))))
    for (z in single) {
      expect_error(get(nm)(z, conf.level = 0.4, sides = "left"), "0.5",
                   info = nm)
      expect_error(get(nm)(z, conf.level = 2), "conf.level", info = nm)
    }
  expect_error(gkGamma(as.table(rbind(c(3, -4, 5)))), "non-negative")
})

test_that("constant vectors give NA in the ordinal measures", {
  for (nm in c("gkGamma", "kendallTauA", "kendallTauB", "stuartTauC",
               "somersDelta")) {
    expect_identical(unname(get(nm)(rep(1, 5), 1:5)), NA_real_, info = nm)
    expect_identical(get(nm)(1:5, rep(1, 5), conf.level = 0.95),
                     c(est = NA_real_, lci = NA_real_, uci = NA_real_),
                     info = nm)
  }
  r <- ordAssocs(single$row)
  expect_named(r, c("gamma", "tauA", "tauB", "tauC", "somers", "cstat"))
})

test_that("the c statistic of constant predictions stays 0.5", {
  y <- c(0, 1, 1, 0, 1)
  expect_equal(unname(ordAssocs(rep(0.6, 5), y)$cstat), 0.5)
  expect_true(is.na(ordAssocs(1:5, rep(1, 5))$cstat))
})
