# cliffDelta(); reference values from Wilcox's Rallfun-v25 (cid())

x <- c(2.1, 2.5, 2.7, 3.0, 3.1, 3.4, 3.6, 3.9, 4.2, 25, -1.3, 2.9)
z <- c(1.4, 1.9, 2.0, 2.2, 2.6, 2.6, 3.1, 30)

test_that("estimate and Cliff's interval match cid()", {
  r <- cliffDelta(x, z, conf.level = 0.95)
  expect_equal(as.vector(r), c(0.385416666667, -0.192499402863, 0.764826950614),
               tolerance = 1e-10)
  # heavy ties, other level
  r <- cliffDelta(round(x), round(z), conf.level = 0.9)
  expect_equal(as.vector(r), c(0.260416666667, -0.186236250751, 0.617866019615),
               tolerance = 1e-10)
})

test_that("estimate agrees with the pairwise definition and with U", {
  set.seed(5)
  a <- sample(1:6, 40, TRUE); b <- sample(1:6, 33, TRUE)
  expect_equal(as.vector(cliffDelta(a, b)), mean(sign(outer(a, b, "-"))))
  U <- suppressWarnings(wilcox.test(a, b, exact = FALSE)$statistic)
  expect_equal(as.vector(cliffDelta(a, b)), unname(2 * U / (40 * 33) - 1))
  p <- attr(cliffDelta(a, b), "probs")
  expect_equal(sum(p), 1)
  expect_equal(unname(p["P(X>Y)"] - p["P(X<Y)"]), as.vector(cliffDelta(a, b)))
})

test_that("antisymmetry and invariance under monotone maps", {
  expect_equal(as.vector(cliffDelta(z, x)), -as.vector(cliffDelta(x, z)))
  expect_equal(cliffDelta(exp(x), exp(z)), cliffDelta(x, z))
  r1 <- cliffDelta(x, z, conf.level = 0.95)
  r2 <- cliffDelta(z, x, conf.level = 0.95)
  expect_equal(as.vector(r2), -as.vector(r1)[c(1, 3, 2)])
})

test_that("complete separation uses the binomial bound as cid() does", {
  r <- cliffDelta(11:20, 1:10, conf.level = 0.95)
  expect_equal(as.vector(r), c(1, 0.4822689, 1), tolerance = 1e-6)
  r <- cliffDelta(1:8, 11:22, conf.level = 0.95)
  expect_equal(as.vector(r), c(-1, -1, -0.5581556), tolerance = 1e-6)
})

test_that("one-sided intervals", {
  r2 <- cliffDelta(x, z, conf.level = 0.9)
  l  <- cliffDelta(x, z, conf.level = 0.95, sides = "left")
  expect_equal(l[["lci"]], r2[["lci"]])
  expect_identical(l[["uci"]], 1)
  r  <- cliffDelta(x, z, conf.level = 0.95, sides = "right")
  expect_equal(r[["uci"]], r2[["uci"]])
  expect_identical(r[["lci"]], -1)
})

test_that("missing values and tiny samples", {
  expect_identical(c(cliffDelta(c(x, NA), z)), NA_real_)
  expect_equal(cliffDelta(c(x, NA), c(NA, z), na.rm = TRUE), cliffDelta(x, z))
  r <- cliffDelta(c(1, 3), 2, conf.level = 0.95)
  expect_identical(r[["est"]], 0)
  expect_true(all(is.na(r[c("lci", "uci")])))
  expect_identical(c(cliffDelta(numeric(0), 1)), NA_real_)
})

test_that("magnitude follows Romano et al.", {
  expect_identical(attr(cliffDelta(x, z), "magnitude"), "medium")
  expect_identical(attr(cliffDelta(11:20, 1:10), "magnitude"), "large")
})

test_that("invalid arguments are errors", {
  expect_error(cliffDelta(letters, 1:3), "numeric")
  expect_error(cliffDelta(x, z, conf.level = 2))
  expect_error(cliffDelta(x, z, conf.level = 0.3, sides = "left"), "0.5")
})
