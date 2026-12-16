# DescToolsX 0.0.0.973 | Regression tests for tests/testthat/
# Run with testthat and DescToolsX loaded. Targets the corrected behaviour.

test_that("01 Sato-Vartia preserves identical expenditure shares", {
  x <- 1:5
  expect_equal(priceIndex(x, 1.1*x, x, x, "sato-vartia"), 1.1)
  expect_equal(priceIndex(c(1,1), c(1.1,2.2), c(9,92), c(9,46),
                          "sato-vartia"), 1.1 * 2^(92/101))
})

test_that("02 integer baskets agree with double baskets", {
  expect_equal(priceIndex(50000L, 60000L, 50000L), 1.2)
  expect_equal(quantityIndex(50000L, 60000L, 50000L), 1.2)
  expect_equal(priceIndex(10L, 12L, 50000L, 50000L, "walsh"), 1.2)
  expect_equal(chainedIndex(c(50000L,60000L), c(1,1), 1:2,
                            c(50000L,50000L))$index, c(1,1.2))
})

test_that("03 sdX forwards the grouped ML estimator", {
  fr <- freq(as.table(c(1,1)))
  expect_equal(sdX(fr, breaks = 0:2, estimator = "ml"), 0.5)
  expect_equal(sdX(fr, breaks = 0:2), sqrt(0.5))
})

test_that("04 grouped variance is invariant to translation", {
  fr <- freq(as.table(c(1,1)))
  expect_equal(varX(fr, breaks = 1e9 + 0:2), 0.5)
})

test_that("05 type 2 distinguishes a strict majority from a tie", {
  expect_equal(medianX(c(0,100), weights = c(5e7,5e7+1)), 100)
  p <- 0.50000001
  expect_equal(quantileX(c(0,100), p, c(1,1), type = 2, names = FALSE),
               quantile(c(0,100), p, type = 2, names = FALSE))
  expect_equal(medianX(1:10, weights = rep(0.1,10)), 5.5)
})

test_that("06 cumulative weights and midpoints do not overflow", {
  for (t in c(2,7))
    expect_equal(quantileX(1:2, 0.9, rep(1500000000L,2), type = t,
                           names = FALSE), 2)
  expect_equal(medianX(c(1500000000L,1600000000L), weights = c(1,1)), 1.55e9)
})

test_that("07 lc validates original lengths before removing missing pairs", {
  expect_error(lc(1:2, weights = c(1,1,NA,NA), na.rm = TRUE), "length")
  expect_error(lc(1:4, weights = 1:2, na.rm = TRUE), "length")
})

test_that("08 generalized Lorenz curve of zero income is zero", {
  obj <- lc(c(0,0))
  expect_equal(obj$L.general, rep(0,3))
  expect_equal(predict(obj, c(0,0.5,1), general = TRUE)$L, rep(0,3))
})

test_that("09 AP separates distant integer scores", {
  expect_equal(averagePrecision(c(2000000000L,-2000000000L), c(1,0)), 1)
})

test_that("10 clipping works below half an ulp at one", {
  eps <- 1e-20
  expect_equal(logLoss(1, 0, eps = eps), -log(eps))
  expect_equal(logLoss(1, 1, eps = eps), -log1p(-eps), tolerance = 1e-15)
  expect_equal(logLoss(0, 1, eps = eps), -log(eps))
})

test_that("11 a rare shared category still connects the two groups", {
  u <- 1e-12
  d <- smd(c("a","b","b","c"), c(1,1,2,2), c(1,u,u,1))
  expect_equal(d, 2/sqrt(u), tolerance = 1e-6)
})
