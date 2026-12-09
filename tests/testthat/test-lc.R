test_that("lc returns an object of class 'Lc'", {
  expect_s3_class(lc(c(1,2,3,4,5)), "Lc")
})

test_that("lc object has required components", {
  obj <- lc(c(1,2,3,4,5))
  expect_named(obj, c("p","L","L.general","Gini","x","n", "weightType"))
})

test_that("lc p starts at 0 and ends at 1", {
  obj <- lc(runif(50))
  expect_equal(obj$p[1], 0)
  expect_equal(tail(obj$p, 1), 1)
})

test_that("lc L starts at 0 and ends at 1", {
  obj <- lc(runif(50))
  expect_equal(obj$L[1], 0)
  expect_equal(tail(obj$L, 1), 1)
})

test_that("lc L is monotonically non-decreasing", {
  obj <- lc(runif(100))
  expect_true(all(diff(obj$L) >= -1e-10))
})

test_that("lc Gini is in [0, 1]", {
  obj <- lc(runif(100))
  expect_gte(obj$Gini, 0); expect_lte(obj$Gini, 1)
})

test_that("lc Gini = 0 for a constant vector (perfect equality)", {
  obj <- lc(rep(5, 20))
  expect_equal(obj$Gini, 0, tolerance = 1e-10)
})

test_that("lc formula interface returns class lc or LcList", {
  set.seed(1)
  x <- rlnorm(60)
  g <- sample(c("a","b"), 60, replace=TRUE)
  df <- data.frame(x=x, g=g)
  res <- lc(x ~ g, data=df)
  expect_true(inherits(res, "lc") || inherits(res, "LcList"))
})

test_that("predict.Lc returns a data frame with p and L columns", {
  obj <- lc(runif(50))
  pred <- predict(obj)
  expect_s3_class(pred, "data.frame")
  expect_named(pred, c("p","L"))
})

test_that("predict.Lc with conf.level adds lci and uci columns", {
  set.seed(5)
  obj <- lc(rlnorm(50))
  pred <- predict(obj, conf.level=0.95, R=200)
  expect_named(pred, c("p","L","lci","uci"))
})

test_that("lc na.rm = TRUE removes NAs", {
  x <- c(1, 2, NA, 4, 5)
  expect_s3_class(lc(x, na.rm=TRUE), "Lc")
})


# Additional branch coverage and reference checks
test_that("lc checks missing, negative and empty data", {
  expect_error(lc(numeric()), "empty input")
  expect_error(lc(c(NA_real_, NA_real_), na.rm = TRUE), "empty input")
  expect_error(lc(c(1, NA_real_)), "non-negative")
  expect_error(lc(c(-1, 2)), "non-negative")
})

test_that("lc weighted curves agree with hand-calculated population and income shares", {
  obj <- lc(c(4, 1, 2), weights = c(1, 2, 1))
  expect_equal(obj$p, c(0, 0.5, 0.75, 1))
  expect_equal(obj$L, c(0, 0.25, 0.5, 1))
  expect_equal(obj$L.general, c(0, 0.5, 1, 2))
  clean <- lc(c(4, 1, 2, NA), weights = c(1, 2, 1, 5), na.rm = TRUE)
  expect_equal(clean$L, obj$L)
  expect_equal(clean$p, obj$p)
})

test_that("lc formula dispatch handles one sample and a subset", {
  d <- data.frame(value = c(1, 2, 4, 8, 3, 6), group = rep(c("a", "b"), each = 3))
  expect_equal(lc(value ~ 1, data = d)$L, lc(d$value)$L)
  grouped <- lc(value ~ group, data = d, subset = value <= 6)
  expect_s3_class(grouped, "LcList")
  expect_equal(grouped$a$L, lc(c(1, 2, 4))$L)
  expect_equal(grouped$b$L, lc(c(3, 6))$L)
})

test_that("predict.Lc validates inputs and interpolates both curve types", {
  obj <- lc(c(1, 2, 4))
  expect_error(DescToolsX:::predict.Lc(list()), "class 'Lc'")
  expect_error(predict(obj, "0.5"), "numeric")
  expect_error(predict(obj, c(-0.1, 0.5)), "in \\[0, 1\\]")
  expect_error(predict(obj, 1.1), "in \\[0, 1\\]")
  expect_error(predict(obj, conf.level = 0), "conf.level")
  expect_error(predict(obj, conf.level = 1), "conf.level")
  expect_equal(predict(obj, general = TRUE), data.frame(p = obj$p, L = obj$L.general))
  p <- c(0, 0.5, 1)
  expect_equal(predict(obj, p)$L, c(0, 2 / 7, 1))
  expect_equal(predict(obj, p, general = TRUE)$L, c(0, 2 / 3, 7 / 3))
})

test_that("predict.Lc generalized intervals for constant data have exact endpoints", {
  # Correct degenerate case; the non-degenerate bootstrap regression is separate.
  obj <- lc(rep(4, 8))
  p <- c(0, 0.25, 0.5, 1)
  set.seed(814)
  ans <- predict(obj, p, general = TRUE, conf.level = 0.9, R = 199)
  expect_equal(ans$L, 4 * p)
  expect_equal(ans$lci, 4 * p)
  expect_equal(ans$uci, 4 * p)
})


# Regressions for fresh bootstrap samples and pointwise intervals.
test_that("Lorenz bootstrap varies across replicates and is reproducible", {
  obj <- lc(c(1, 2, 3, 5, 8, 13, 21, 34))
  set.seed(9001)
  a <- predict(obj, newdata = 0.5, conf.level = 0.95, R = 199)
  expect_gt(a$uci - a$lci, 0)
  set.seed(9001)
  b <- predict(obj, newdata = 0.5, conf.level = 0.95, R = 199)
  expect_identical(a, b)
})

test_that("Lorenz pointwise bootstrap agrees with a direct income-share reference", {
  x <- c(1, 3, 8)
  w <- c(2, 3, 1)
  obj <- lc(x, weights = w)
  p <- c(0, 0.17, 0.43, 0.81, 1)
  n <- sum(w)
  # Income owned by the poorest p*n sample members, interpolating the
  # contribution of the next member. No lc() or predict.Lc() in the oracle.
  income_at <- function(z, p) {
    z <- sort(z)
    vapply(p, function(q) {
      rank <- q * length(z)
      k <- floor(rank)
      total <- sum(z[seq_len(k)])
      if (k < length(z)) total <- total + (rank - k) * z[k + 1L]
      total
    }, numeric(1))
  }
  for (general in c(FALSE, TRUE)) {
    set.seed(9002)
    actual <- predict(obj, p, conf.level = 0.9, general = general, R = 199)
    set.seed(9002)
    draws <- vapply(seq_len(199), function(i) {
      z <- rep(x, rmultinom(1, n, w))
      income_at(z, p) / if (general) n else sum(z)
    }, numeric(length(p)))
    expect_equal(actual$lci, unname(apply(draws, 1, quantile, probs = 0.05)))
    expect_equal(actual$uci, unname(apply(draws, 1, quantile, probs = 0.95)))
  }
})

test_that("lc retains the effective sample and prediction handles legacy missing values", {
  x <- c(1, NA, 3, 8, 13)
  w <- c(2, 9, 1, NA, 3)
  obj <- lc(x, weights = w, na.rm = TRUE)
  ref <- lc(c(1, 3, 13), weights = c(2, 1, 3))
  expect_identical(obj$x, ref$x)
  expect_identical(obj$n, ref$n)
  set.seed(9003)
  a <- predict(obj, 0.5, conf.level = 0.9, R = 199)
  set.seed(9003)
  expect_identical(predict(ref, 0.5, conf.level = 0.9, R = 199), a)
  # Older Lc objects retained the original unsorted vectors with NAs.
  legacy <- obj
  legacy$x <- x
  legacy$n <- w
  set.seed(9003)
  expect_identical(predict(legacy, 0.5, conf.level = 0.9, R = 199), a)
})

test_that("Lorenz bootstrap samples a single income value without sample's 1:x shortcut", {
  obj <- lc(5, weights = 4)
  set.seed(9004)
  ans <- predict(obj, c(0, 0.5, 1), general = TRUE, conf.level = 0.9, R = 199)
  expect_equal(ans$lci, c(0, 2.5, 5))
  expect_equal(ans$uci, c(0, 2.5, 5))
})

test_that("Lorenz bootstrap handles zero-income resamples and missing prediction points", {
  obj <- lc(c(0, 1))
  set.seed(9005)
  ans <- predict(obj, c(0, 0.5, 1, NA_real_), conf.level = 0.9, R = 199)
  expect_true(all(is.finite(ans$lci[1:3])))
  expect_true(all(is.finite(ans$uci[1:3])))
  expect_equal(ans$lci[c(1, 3)], c(0, 1))
  expect_equal(ans$uci[c(1, 3)], c(0, 1))
  expect_true(is.na(ans$lci[4]))
  expect_true(is.na(ans$uci[4]))
  set.seed(9006)
  generalized <- predict(obj, 1, general = TRUE, conf.level = 0.9, R = 199)
  expect_equal(generalized$lci, 0)
  expect_equal(generalized$uci, 1)
})

test_that("predict.Lc validates scalar confidence levels before branching", {
  obj <- lc(c(1, 2, 3))
  for (bad in list(numeric(), c(0.9, 0.95), NaN, Inf, "0.95", TRUE))
    expect_error(predict(obj, conf.level = bad), "conf.level")
  expect_equal(predict(obj, conf.level = NA_real_), predict(obj))
})


test_that("predict.Lc uses percentile validation instead of the shared BCa default", {
  obj <- lc(c(1, 2, 3, 5, 8, 13))
  set.seed(9010)
  expect_silent(a <- predict(obj, 0.5, conf.level = 0.9, R = 199))
  set.seed(9010)
  expect_silent(b <- predict(obj, 0.5, conf.level = 0.9, R = 199, type = "perc"))
  expect_identical(a, b)
  expect_error(predict(obj, conf.level = 0.9, R = 199, type = "bca"),
               "supports only type")
  expect_error(predict(obj, conf.level = 0.9, R = 199, type = "norm"),
               "supports only type")
})

test_that("lc formula interface sets data.name and the group levels", {
  d <- data.frame(value = c(1, 2, 4, 8, 3, 6), group = rep(c("a", "b"), each = 3))
  res <- lc(value ~ group, data = d)
  # used to be NULL: the field is 'dataName', not 'data.name'
  expect_identical(attr(res, "data.name"), "value ~ group")
  expect_identical(attr(res, "groups"), c("a", "b"))
})

test_that("lc formula interface finds subset variables of a calling function", {
  d <- data.frame(value = c(1, 2, 4, 8, 3, 6), group = rep(c("a", "b"), each = 3))
  f <- function(dat, lim) lc(value ~ 1, data = dat, subset = value <= lim)
  expect_equal(f(d, 4)$L, lc(c(1, 2, 4, 3))$L)
})

test_that("lc formula interface builds the cells of y ~ a:b", {
  d <- data.frame(value = c(1, 2, 4, 8, 3, 6, 5, 7),
                  a = rep(c("u", "v"), each = 4),
                  b = rep(c("s", "t"), times = 4))
  res <- lc(value ~ a:b, data = d)
  expect_s3_class(res, "LcList")
  expect_setequal(names(res), c("u:s", "u:t", "v:s", "v:t"))
  expect_equal(res[["u:s"]]$L, lc(c(1, 4))$L)
})


test_that("sampling weights: their scale does not affect the interval", {
  set.seed(1)
  x <- rlnorm(300)
  w <- rgamma(300, 2)
  ci <- function(w, type) {
    set.seed(2)
    unlist(predict(lc(x, weights = w, weightType = "sampling"), 0.95, conf.level = 0.95, R = 399,
                   weightType = type)[c("lci", "uci")])
  }
  a <- ci(w, "sampling")
  expect_equal(ci(w * 30000, "sampling"), a)
  # taken as frequencies, the population is much too sure of itself
  b <- ci(round(w * 30000), "frequency")
  expect_lt(diff(b), diff(a) / 20)
  # non-integer frequencies are suspicious
  expect_warning(ci(w, "frequency"), "sampling")
  expect_no_warning(ci(rep(1, 300), "frequency"))
  expect_error(suppressWarnings(ci(w * 1e8, "frequency")), "too large")
})

test_that("without weights the two weight types have the same distribution", {
  set.seed(3)
  obj <- lc(rlnorm(200))
  f <- function(type) unlist(predict(obj, 0.9, conf.level = 0.9, R = 4999,
                                     weightType = type))
  expect_equal(f("frequency"), f("sampling"), tolerance = 0.02)
})

test_that("a population of millions is no obstacle", {
  set.seed(4)
  obj <- lc(rlnorm(2000), weights = rep(4500, 2000))
  expect_lt(system.time(predict(obj, 0.95, conf.level = 0.95))[["elapsed"]], 20)
})

test_that("weightType rules the Gini coefficient, not the look of the weights", {
  x <- c(1, 4, 9, 30); w <- c(0.5, 0.2, 0.2, 0.1)
  g <- function(w) lc(x, weights = w, weightType = "sampling")$Gini
  expect_equal(g(w), gini(x, weights = w, weightType = "sampling"))
  # scaled from fractions to whole numbers
  expect_equal(g(w * 10), g(w))
  z <- function(w) lc(c(0, 1), weights = w, weightType = "sampling")$Gini
  expect_equal(z(c(0.5, 0.5)), 1)
  expect_equal(z(c(5, 5)), 1)
  # frequencies are counts
  expect_equal(lc(c(0, 1), weights = c(5, 5))$Gini, gini(rep(0:1, each = 5)))
  expect_error(lc(x, weights = w), "whole numbers")
  # through the formula
  d <- data.frame(x = c(x, x), g = rep(c("a", "b"), each = 4))
  expect_identical(lc(x ~ g, data = d, weightType = "sampling")$b$weightType,
                   "sampling")
})

test_that("predict() takes weightType from the object", {
  set.seed(1)
  x <- rlnorm(100); w <- sample(500:2000, 100)
  p <- function(obj, ...) {
    set.seed(2)
    predict(obj, 0.9, conf.level = 0.95, R = 199, ...)
  }
  s <- lc(x, weights = w, weightType = "sampling")
  f <- lc(x, weights = w)
  expect_identical(p(s), p(f, weightType = "sampling"))
  expect_identical(p(f), p(s, weightType = "frequency"))
  expect_gt(with(p(s), uci - lci), 5 * with(p(f), uci - lci))
  f$weightType <- NULL                       # an older object
  expect_identical(p(f), p(s, weightType = "frequency"))
  expect_error(p(f, weightType = "other"))
})

test_that("the formula interface splits the weights along with the data", {
  d <- data.frame(x = c(1, 3, 2, 8), g = c("A", "B", "A", "B"),
                  w = c(1, 2, 3, 4))
  A <- lc(c(1, 2), weights = c(1, 3), weightType = "sampling")
  B <- lc(c(3, 8), weights = c(2, 4), weightType = "sampling")

  r <- lc(x ~ g, data = d, weights = c(1, 2, 3, 4), weightType = "sampling")
  expect_identical(r$A, A)
  expect_identical(r$B, B)

  # a column of data, a variable of the caller, no data at all
  expect_identical(lc(x ~ g, data = d, weights = w, weightType = "sampling"), r)
  f <- function(v) lc(x ~ g, data = d, weights = v, weightType = "sampling")
  expect_identical(f(d$w), r)
  x <- d$x; g <- d$g; w <- d$w
  expect_identical(lc(x ~ g, weights = w, weightType = "sampling")$B, B)

  # rows left out by subset and na.action; a group may be missing
  dd <- rbind(data.frame(x = c(99, NA), g = c("A", NA), w = c(50, 60)), d)
  s <- lc(x ~ g, data = dd, subset = x < 50, weights = w,
          weightType = "sampling", na.action = na.omit)
  expect_identical(s$A, A)
  expect_identical(s$B, B)

  # missing values and weights go together
  dn <- rbind(d, data.frame(x = c(NA, 7), g = "A", w = c(9, NA)))
  n <- lc(x ~ g, data = dn, weights = w, weightType = "sampling", na.rm = TRUE)
  expect_identical(n$A, A)

  # frequencies, and no weights as before
  expect_identical(lc(x ~ g, data = d, weights = w)$A,
                   lc(c(1, 2), weights = c(1, 3)))
  expect_identical(lc(x ~ g, data = d)$B, lc(c(3, 8)))
  expect_error(lc(x ~ g, data = d, weights = 1:2), "same length")
})
