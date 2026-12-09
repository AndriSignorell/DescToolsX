test_that("gini returns 0 for a perfectly equal distribution", {
  expect_equal(gini(rep(10, 100)), 0)
})

test_that("gini returns (n-1)/n for maximal inequality (one person has everything)", {
  # Theoretical max for finite n is (n-1)/n, not 1 (that is only the limit as n → Inf)
  x <- c(rep(0, 9), 100)
  expect_equal(gini(x, unbiased = FALSE), (length(x) - 1) / length(x),
               tolerance = 1e-10)
})

test_that("gini result is in [0, 1] for typical data", {
  x <- c(10, 20, 30, 40)
  g <- gini(x)
  expect_gte(g, 0); expect_lte(g, 1)
})

test_that("gini increases with greater inequality", {
  eq   <- gini(rep(10, 4))
  ineq <- gini(c(1, 1, 1, 100))
  expect_lt(eq, ineq)
})

test_that("gini unbiased = FALSE gives lower value than unbiased = TRUE", {
  x <- c(10, 20, 30, 40)
  expect_lt(gini(x, unbiased = FALSE), gini(x, unbiased = TRUE))
})

test_that("gini na.rm = TRUE strips NAs", {
  x <- c(10, 20, NA, 40)
  expect_equal(gini(x, na.rm = TRUE), gini(c(10, 20, 40)))
})

test_that("gini stops for negative values", {
  expect_error(gini(c(1, -2, 3)))
})

test_that("missing values give NA of the requested shape", {
  na3 <- c(est = NA_real_, lci = NA_real_, uci = NA_real_)
  expect_identical(gini(c(1, NA, 3)), NA_real_)
  expect_identical(gini(c(1, NaN, 3)), NA_real_)
  expect_identical(gini(1:3, weights = c(1, NA, 1)), NA_real_)
  expect_identical(gini(c(1, NA, 3), conf.level = 0.95), na3)
  # nothing left
  expect_identical(gini(NA), NA_real_)
  expect_identical(gini(c(NA, NA), na.rm = TRUE, conf.level = 0.95), na3)
  expect_identical(gini(numeric()), NA_real_)
  # invalid arguments are still errors, missing values or not
  expect_error(gini(c(-1, NA)), "non-negative")
  expect_error(gini(c(Inf, NA)), "finite")
  expect_error(gini(c(1, NA), weights = c(-1, 1)), "non-negative")
  expect_error(gini(c(1, NA), conf.level = 0.4, sides = "left"), "exceed 0.5")
})

test_that("gini conf.level returns named vector est/lci/uci", {
  x <- c(10, 20, 30, 40)
  # type = "perc": the bca adjustment pushes the quantiles of R = 300
  # replicates of n = 4 onto the extreme order statistics and warns
  res <- gini(x, conf.level = 0.95, R = 300, type = "perc")
  expect_length(res, 3)
  expect_named(res, c("est", "lci", "uci"))
})

test_that("gini CI: lci < est < uci", {
  x <- c(10, 20, 30, 40, 50, 60)
  res <- gini(x, conf.level = 0.95, R = 300, type = "perc")
  expect_lt(res["lci"], res["est"])
  expect_gt(res["uci"], res["est"])
})

test_that("gini weighted: uniform weights give same result as unweighted", {
  x <- c(10, 20, 30, 40)
  expect_equal(gini(x, weights = rep(1, 4)), gini(x))
})



test_that("gini stays inside [0, 1] however the weights are expressed", {
  
  # frequency weights and the equivalent replicated vector must agree
  weighted <- gini(c(10, 0), weights = c(2, 3))
  replicated <- gini(c(0, 0, 0, 10, 10))
  
  expect_equal(weighted, replicated)
  expect_lte(weighted, 1)
  expect_gte(weighted, 0)
  
  # unweighted correction is unchanged: n/(n-1)
  x <- c(10, 20, 30, 40)
  expect_equal(gini(x, unbiased = TRUE),
               gini(x, unbiased = FALSE) * length(x) / (length(x) - 1))
})


test_that("gini honours sides", {
  
  set.seed(1)
  x <- rlnorm(60)
  
  two   <- gini(x, conf.level = 0.95, R = 299)
  left  <- gini(x, conf.level = 0.95, R = 299, sides = "left")
  right <- gini(x, conf.level = 0.95, R = 299, sides = "right")
  
  expect_equal(unname(left[["uci"]]), 1)
  expect_equal(unname(right[["lci"]]), 0)
  expect_true(is.finite(left[["lci"]]))
  expect_true(is.finite(right[["uci"]]))
  
  expect_gte(unname(two[["lci"]]), 0)
  expect_lte(unname(two[["uci"]]), 1)
})


# Review 25.09.2026 ------------------------------------------------------------

test_that("weights are frequency weights, as the replicated vector shows", {
  expect_equal(gini(c(10, 0), weights = c(2, 3)), gini(c(0, 0, 0, 10, 10)))
  expect_equal(gini(c(10, 0), weights = c(2, 3), unbiased = FALSE),
               gini(c(0, 0, 0, 10, 10), unbiased = FALSE))
})

test_that("one-sided intervals open at the range boundary", {
  x <- c(3, 8, 1, 12, 5, 7, 2, 9, 4, 15)
  set.seed(5)
  two <- gini(x, conf.level = 0.90, R = 300, type = "perc")
  set.seed(5)
  l <- gini(x, conf.level = 0.95, sides = "left", R = 300, type = "perc")
  set.seed(5)
  r <- gini(x, conf.level = 0.95, sides = "right", R = 300, type = "perc")
  expect_equal(unname(l[["lci"]]), unname(two[["lci"]]))
  expect_equal(unname(r[["uci"]]), unname(two[["uci"]]))
  expect_equal(unname(l[["uci"]]), 1)
  expect_equal(unname(r[["lci"]]), 0)
  expect_error(gini(x, conf.level = 0.4, sides = "left"), "exceed 0.5")
})

test_that("zero total weight gives NA of the requested shape", {
  expect_true(is.na(gini(c(1, 2), weights = c(0, 0))))
  res <- gini(c(1, 2), weights = c(0, 0), conf.level = 0.95)
  expect_named(res, c("est", "lci", "uci"))
  expect_true(all(is.na(res)))
})

test_that("gini validates its arguments", {
  expect_error(gini(letters), "numeric")
  expect_error(gini(1:3, weights = 1:2), "same length")
  expect_error(gini(c(1, Inf, 3)), "finite")
  expect_error(gini(1:3, unbiased = NA), "unbiased")
  expect_error(gini(1:3, na.rm = "yes"), "na.rm")
  for (cl in list(NULL, NaN, c(0.9, 0.95)))
    expect_error(gini(1:3, conf.level = cl), "conf.level")
  expect_error(gini(1:3, sides = "up"))
  expect_error(gini(c(1, 2), weights = c(0.5, 0.5)), "whole numbers")
  expect_error(gini(1, weights = 1), "effective sample size")
  expect_equal(gini(c(1, NA, 3), na.rm = TRUE), gini(c(1, 3)))
})


test_that("frequency weights give the interval of the expanded data", {
  x <- c(0, 1); w <- c(100, 100)
  ci <- function(..., type = "perc") {
    set.seed(11)
    gini(..., conf.level = 0.95, R = 1999, type = type)
  }
  expect_equal(ci(x, weights = w), ci(rep(x, w)), tolerance = 0.02)
  expect_identical(ci(x, weights = w, type = "bca"), ci(rep(x, w), type = "bca"))
  x <- c(1, 4, 9, 30); w <- c(50, 30, 15, 5)
  expect_equal(ci(x, weights = w), ci(rep(x, w)), tolerance = 0.03)
  # the default is the same, too
  set.seed(1); a <- gini(x, 0.95, weights = w)
  set.seed(1); b <- gini(rep(x, w), 0.95)
  expect_identical(a, b)
})

test_that("sampling weights: scale is irrelevant for estimate and interval", {
  set.seed(1)
  x <- rlnorm(200); w <- rgamma(200, 3)
  f <- function(w) {
    set.seed(2)
    gini(x, 0.95, weights = w, weightType = "sampling", R = 499)
  }
  expect_equal(f(w), f(w * 1e6))
  expect_equal(f(w), f(w / sum(w)))
  # equal weights: as without
  a <- f(rep(7, 200))
  set.seed(2)
  expect_equal(a, gini(x, 0.95, R = 499))
  expect_lte(gini(c(10, 0), weights = c(2, 3), weightType = "sampling"), 1)
})

test_that("non-integer frequencies", {
  x <- c(1, 4, 9, 30); w <- c(50, 30, 15, 5) + 0.5
  f <- function(...) gini(x, ..., weights = w, unbiased = FALSE)
  expect_warning(r <- f(0.95), "sampling")
  expect_true(r[["lci"]] < r[["est"]] && r[["est"]] < r[["uci"]])
  expect_error(suppressWarnings(f(0.95, type = "bca")),
               "integer")
  expect_error(gini(x, 0.95, weights = round(w) * 1e9), "too large")
  expect_no_warning(f())

  # the sum of fractions is no sample size: this was 3
  expect_error(gini(c(0, 1), weights = c(0.6, 0.6)), "whole numbers")
  expect_error(gini(c(0, 1), 0.95, weights = c(0.6, 0.6)), "whole numbers")
  expect_equal(gini(c(0, 1), weights = c(0.6, 0.6), unbiased = FALSE), 0.5)
  expect_equal(gini(c(0, 1), weights = c(0.6, 0.6), weightType = "sampling"), 1)
  expect_error(gini(c(0, 1), 0.95, weights = c(0.4, 0.4), unbiased = FALSE),
               "at least 1")
  # an error also in company of a missing value; 0.1 * 30 is whole enough
  expect_error(gini(c(0, NA), weights = c(0.6, 0.6)), "whole numbers")
  expect_equal(gini(c(0, 1), weights = c(0.1 * 30, 2)),
               gini(c(0, 1), weights = 3:2))
})

test_that("positional na.rm, weights of zero, no spread", {
  expect_equal(gini(c(1:3, NA), NA, "two.sided", TRUE, rep(1, 4), TRUE),
               gini(1:3))
  for (type in c("frequency", "sampling")) {
    set.seed(1)
    a <- gini(1:3, 0.95, weights = c(0, 1, 1), weightType = type, R = 499,
              type = "perc")
    set.seed(1)
    b <- gini(2:3, 0.95, weights = c(1, 1), weightType = type, R = 499,
              type = "perc")
    expect_identical(a, b)
    expect_identical(gini(1:3, weights = c(0, 5, 0), weightType = type), 0)
  }
  z <- c(est = 0, lci = 0, uci = 0)
  expect_identical(gini(rep(5, 10), 0.95), z)
  expect_identical(gini(rep(0, 10), 0.95), z)
  expect_identical(gini(c(2, 2), 0.95, weights = c(3, 9)), z)
  expect_identical(gini(rep(0.1, 7), 0.95, sides = "left"),
                   c(est = 0, lci = 0, uci = 1))
})

test_that("almost whole frequencies are rounded", {
  # one observation is left
  expect_identical(gini(c(0, 1), weights = c(1, 1e-9)), gini(0))
  expect_error(gini(c(5, 9), weights = c(1, 1e-9)), "effective sample size")
  expect_error(gini(c(5, 9), 0.95, weights = c(1, 1e-9)), "effective")
  expect_identical(gini(c(0, 1, 2), weights = c(2, 3, 1e-9)),
                   gini(c(0, 1), weights = c(2, 3)))
  expect_identical(gini(c(0, 1), weights = c(1e-9, 1e-9)), NA_real_)
  # never above 1
  set.seed(1)
  for (i in 1:50) {
    w <- rpois(4, 1) + sample(c(0, 1e-9, -1e-9), 4, TRUE)
    w <- pmax(w, 0)
    if (sum(round(w)) > 1)
      expect_lte(gini(rexp(4) * rbinom(4, 1, 0.5), weights = w), 1 + 1e-12)
  }
  # sampling weights are left alone
  expect_gt(gini(c(0, 1, 2), weights = c(1, 1e-9, 1), weightType = "sampling"), 0)
})
