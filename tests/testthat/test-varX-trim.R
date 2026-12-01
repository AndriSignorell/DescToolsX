# trim = for varX(), sdX(), meanSE(); reference values from Wilcox's
# Rallfun-v25 (winvar(), trimse())

x <- c(2.1, 2.5, 2.7, 3.0, 3.1, 3.4, 3.6, 3.9, 4.2, 25, -1.3, 2.9)

test_that("winsorized variance matches Wilcox's winvar()", {
  expect_equal(varX(x, trim = 0.1), 0.540833333333, tolerance = 1e-10)
  expect_equal(varX(x, trim = 0.2), 0.319015151515, tolerance = 1e-10)
  expect_equal(sdX(x, trim = 0.2), sqrt(0.319015151515), tolerance = 1e-10)
})

test_that("trim = 0 is the ordinary variance", {
  expect_identical(varX(x, trim = 0), varX(x))
  expect_identical(sdX(x, trim = 0), sd(x))
  expect_identical(meanSE(x, trim = 0), meanSE(x))
})

test_that("winsorizing cuts at the positions of mean(trim =)", {
  # g = floor(0.2 * 12) = 2 values at each end
  xs <- sort(x)
  w  <- pmin(pmax(x, xs[3]), xs[10])
  expect_equal(varX(x, trim = 0.2), var(w))
  # g = 0: nothing is winsorized
  expect_equal(varX(1:4, trim = 0.2), var(1:4))
})

test_that("ml estimator uses denominator n", {
  n <- length(x)
  expect_equal(varX(x, trim = 0.2, estimator = "ml"),
               varX(x, trim = 0.2) * (n - 1) / n)
})

test_that("missing values follow the suite rule", {
  expect_identical(varX(c(x, NA), trim = 0.2), NA_real_)
  expect_equal(varX(c(x, NA), trim = 0.2, na.rm = TRUE), varX(x, trim = 0.2))
  expect_identical(meanSE(c(x, NA), trim = 0.2), NA_real_)
  expect_equal(meanSE(c(x, NA), trim = 0.2, na.rm = TRUE),
               meanSE(x, trim = 0.2))
})

test_that("invalid trim and incompatible arguments are errors", {
  expect_error(varX(x, trim = 0.5), "trim")
  expect_error(varX(x, trim = -0.1), "trim")
  expect_error(varX(x, trim = NA), "trim")
  expect_error(varX(x, trim = c(0.1, 0.2)), "trim")
  expect_error(varX(x, trim = 0.1, weights = rep(1, 12)), "weights")
  expect_error(meanSE(x, trim = 0.5), "trim")
  expect_error(meanSE(x, sd = 1, trim = 0.1), "sd")
})

test_that("matrix input gives the winsorized covariance matrix", {
  y <- c(1.0, 2.2, 1.9, 3.5, 2.4, 3.0, 4.1, 2.8, 5.0, 3.3, 0.2, -9)
  m <- cbind(x = x, y = y)
  v <- varX(m, trim = 0.2)
  expect_equal(v[1, 1], varX(x, trim = 0.2))
  expect_equal(v[2, 2], varX(y, trim = 0.2))
  expect_equal(cov2cor(v)[1, 2], winsorCor(x, y, trim = 0.2))
  # data frame, and complete cases with na.rm
  expect_equal(varX(as.data.frame(m), trim = 0.2), v)
  m2 <- rbind(m, c(NA, 1))
  expect_true(is.na(varX(m2, trim = 0.2)[1, 1]))
  expect_equal(varX(m2, trim = 0.2, na.rm = TRUE), v)
})

test_that("meanSE(trim =) is the Tukey-McLaughlin SE of Wilcox's trimse()", {
  expect_equal(meanSE(x, trim = 0.2), 0.271746388914, tolerance = 1e-10)
  expect_equal(meanSE(x, trim = 0.1), 0.265369566726, tolerance = 1e-10)
  expect_identical(meanSE(1, trim = 0.2), NA_real_)
})

test_that("meanSE(trim =) agrees with the trimmed interval of lumen::meanCI()", {
  ci <- lumen::meanCI(x, trim = 0.2, conf.level = 0.95)
  h  <- length(x) - 2 * floor(0.2 * length(x))
  half <- qt(0.975, h - 1) * meanSE(x, trim = 0.2)
  expect_equal(unname(ci["uci"] - ci["est"]), half, tolerance = 1e-10)
})
