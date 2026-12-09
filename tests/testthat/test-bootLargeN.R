# BCa of boot.ci() needs at least as many replicates as observations. The
# default falls back to "perc", an explicit "bca" gets jackknife values.

test_that(".extractBootArgs switches the default only", {
  type <- function(dots = list(), ...) .extractBootArgs(dots, ...)$type
  expect_identical(type(n = 999), "bca")
  expect_identical(type(n = 1000), "perc")
  expect_identical(type(list(R = 1999), n = 1000), "bca")
  expect_identical(type(list(type = "bca"), n = 1000), "bca")
  expect_identical(type(list(type = "norm"), n = 1000), "norm")
  expect_identical(type(), "bca")
  # the minimum for BCa applies to BCa only
  expect_identical(type(list(R = 40), n = 100), "perc")
  expect_error(type(list(R = 40, type = "bca"), n = 100), "49")
  expect_error(type(list(R = 40), n = 30), "49")
  expect_error(type(list(R = -1), n = 100), "'R'")
})

test_that(".bootInfluence yields the acceleration of the regression", {
  set.seed(1)
  x <- rexp(60)
  b <- boot::boot(x, function(v, i) mean(v[i]), R = 1999)
  expect_null(.bootInfluence(b, "bca"))
  bb <- b; bb$R <- 59
  expect_null(.bootInfluence(bb, "perc"))
  L <- .bootInfluence(bb, "bca")
  a <- function(L) sum(L^3) / (6 * sum(L^2)^1.5)
  # for the mean the influence values are the deviations
  expect_equal(a(L), a(x - mean(x)))
  expect_equal(boot::boot.ci(b, type = "bca", L = L)$bca[4:5],
               boot::boot.ci(b, type = "bca")$bca[4:5], tolerance = 0.01)
})

test_that("all bootstrap intervals work for more observations than replicates", {
  set.seed(2)
  x <- rexp(300); y <- x + rexp(300)
  funs <- list(
    gini   = function(...) gini(x, conf.level = 0.95, ...),
    giniW  = function(...) gini(x, conf.level = 0.95, weights = y + 1,
                                  weightType = "sampling", ...),
    huberM = function(...) huberM(x, conf.level = 0.95, method = "boot", ...),
    skew   = function(...) skew(x, conf.level = 0.95, method = "boot", ...),
    kurt   = function(...) kurt(x, conf.level = 0.95, method = "boot", ...),
    hl     = function(...) hodgesLehmann(x, conf.level = 0.95, method = "boot", ...),
    cor    = function(...) winsorCor(x, y, conf.level = 0.95, ...),
    akp    = function(...) c(cohenD(x, y, conf.level = 0.95, trim = 0.2, ...)))

  for (nm in names(funs)) {
    f <- funs[[nm]]
    set.seed(3); d <- f(R = 249)
    set.seed(3); b <- suppressWarnings(f(R = 249, type = "bca"))
    set.seed(3); p <- f(R = 249, type = "perc")
    expect_true(all(is.finite(d)) && all(is.finite(b)), info = nm)
    expect_equal(d, p, info = nm)
  }
})
