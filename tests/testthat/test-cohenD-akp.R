# cohenD(trim =): robust effect size of Algina, Keselman & Penfield (2005).
# Reference values from Wilcox's akp.effect() / D.akp.effect(); those
# integrate the normalizing constant numerically (about 1e-9 off), hence
# the tolerance.

x <- c(2.1, 2.5, 2.7, 3.0, 3.1, 3.4, 3.6, 3.9, 4.2, 25, -1.3, 2.9)
z <- c(1.4, 1.9, 2.0, 2.2, 2.6, 2.6, 3.1, 30)

test_that("two-sample estimate matches akp.effect()", {
  expect_equal(as.vector(cohenD(x, z, trim = 0.2)), 0.875442800237, tolerance = 1e-7)
  expect_equal(as.vector(cohenD(x, z, trim = 0.1)), -0.346144184486, tolerance = 1e-7)
})

test_that("one-sample estimate matches D.akp.effect()", {
  expect_equal(as.vector(cohenD(x, trim = 0.2)), 3.56592654611, tolerance = 1e-7)
})

test_that("normalizing constant is exact", {
  for (g in c(0.1, 0.2, 0.25)) {
    b  <- qnorm(1 - g)
    ex <- integrate(function(u) u^2 * dnorm(u), -b, b,
                    rel.tol = 1e-12)$value + 2 * g * b^2
    expect_equal(DescToolsX:::.winsorNormSD(g), sqrt(ex), tolerance = 1e-10)
  }
  expect_equal(DescToolsX:::.winsorNormSD(0.2), 0.6419398, tolerance = 1e-6)
})

test_that("d_R is close to d for normal data and resists an outlier", {
  set.seed(10)
  a <- rnorm(2000, 0.5); b <- rnorm(2000)
  expect_equal(as.vector(cohenD(a, b, trim = 0.2)), as.vector(cohenD(a, b)), tolerance = 0.05)
  a[1:20] <- 100
  expect_lt(cohenD(a, b), 0.3)
  expect_gt(cohenD(a, b, trim = 0.2), 0.45)
})

test_that("attributes", {
  r <- cohenD(x, z, trim = 0.2)
  expect_identical(attr(r, "magnitude"), "large")
  nx <- length(x); nz <- length(z)
  sw <- sqrt(((nx - 1) * varX(x, trim = .2) + (nz - 1) * varX(z, trim = .2)) /
               (nx + nz - 2))
  expect_equal(attr(r, "sdPooled"), sw / DescToolsX:::.winsorNormSD(0.2))
})

test_that("bootstrap interval", {
  set.seed(4)
  r <- cohenD(x, z, trim = 0.2, conf.level = 0.95, R = 199)
  expect_named(r, c("est", "lci", "uci"))
  expect_true(r[["lci"]] <= r[["est"]] && r[["est"]] <= r[["uci"]])
  set.seed(4)
  expect_identical(cohenD(x, z, trim = 0.2, conf.level = 0.95, R = 199), r)

  set.seed(4)
  l <- cohenD(x, trim = 0.2, conf.level = 0.95, sides = "left", R = 199)
  expect_identical(l[["uci"]], Inf)
})

test_that("trim = 0 leaves cohenD unchanged", {
  expect_identical(cohenD(x, z, trim = 0), cohenD(x, z))
  expect_identical(cohenD(x, z, conf.level = 0.95, trim = 0),
                   cohenD(x, z, conf.level = 0.95))
})

test_that("invalid combinations are errors", {
  expect_error(cohenD(x, z, trim = 0.2, correct = TRUE), "correct")
  expect_error(cohenD(x, z, R = 99), "trim")
  expect_error(cohenD(x, z, trim = 0.5), "trim")
})

test_that("missing values", {
  expect_true(is.na(cohenD(c(x, NA), z, trim = 0.2)))
  expect_equal(cohenD(c(x, NA), z, trim = 0.2, na.rm = TRUE),
               cohenD(x, z, trim = 0.2))
})
