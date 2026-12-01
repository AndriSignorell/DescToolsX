# winsorCor(), percBendCor(); reference values from Wilcox's Rallfun-v25
# (wincor(), pbcor())

x <- c(2.1, 2.5, 2.7, 3.0, 3.1, 3.4, 3.6, 3.9, 4.2, 25, -1.3, 2.9)
y <- c(1.0, 2.2, 1.9, 3.5, 2.4, 3.0, 4.1, 2.8, 5.0, 3.3, 0.2, -9)

test_that("point estimates match Wilcox", {
  expect_equal(winsorCor(x, y),             0.768712899083, tolerance = 1e-10)
  expect_equal(winsorCor(x, y, trim = 0.1), 0.771174323142, tolerance = 1e-10)
  expect_equal(percBendCor(x, y),           0.802672608559, tolerance = 1e-10)
  expect_equal(percBendCor(x, y, beta = 0.1), 0.77566687556, tolerance = 1e-10)
})

test_that("trim = 0 is Pearson's correlation", {
  expect_equal(winsorCor(x, y, trim = 0), cor(x, y))
})

test_that("both are symmetric and invariant under positive linear maps", {
  expect_equal(winsorCor(x, y), winsorCor(y, x))
  expect_equal(percBendCor(x, y), percBendCor(y, x))
  expect_equal(winsorCor(3 * x + 1, 2 * y - 5), winsorCor(x, y))
  expect_equal(percBendCor(3 * x + 1, 2 * y - 5), percBendCor(x, y))
  expect_equal(percBendCor(-x, y), -percBendCor(x, y))
})

test_that("missing values follow the suite rule", {
  expect_identical(winsorCor(c(x, NA), c(y, 1)), NA_real_)
  expect_equal(winsorCor(c(x, NA), c(y, 1), na.rm = TRUE), winsorCor(x, y))
  expect_equal(percBendCor(c(x, 1), c(y, NA), na.rm = TRUE),
               percBendCor(x, y))
  r <- percBendCor(c(x, NA), c(y, 1), conf.level = 0.95)
  expect_named(r, c("est", "lci", "uci"))
  expect_true(all(is.na(r)))
})

test_that("degenerate input gives NA", {
  expect_identical(winsorCor(1:2, 2:3), NA_real_)
  expect_identical(winsorCor(rep(1, 10), 1:10), NA_real_)
  expect_identical(percBendCor(c(rep(1, 9), 2), 1:10), NA_real_)
})

test_that("invalid arguments are errors", {
  expect_error(winsorCor(x, y[-1]), "same length")
  expect_error(winsorCor(letters, y), "numeric")
  expect_error(winsorCor(x, y, trim = 0.5), "trim")
  expect_error(percBendCor(x, y, beta = 0.6), "beta")
  expect_error(winsorCor(x, y, conf.level = 1.2))
  expect_error(winsorCor(x, y, conf.level = 0.95, B = 99), "only R")
  expect_error(winsorCor(x, y, conf.level = 0.4, sides = "left"), "0.5")
})

test_that("bootstrap interval has the contract shape and is reproducible", {
  set.seed(1)
  a <- winsorCor(x, y, conf.level = 0.95, R = 199)
  set.seed(1)
  b <- winsorCor(x, y, conf.level = 0.95, R = 199)
  expect_identical(a, b)
  expect_named(a, c("est", "lci", "uci"))
  expect_true(a[["lci"]] <= a[["est"]] && a[["est"]] <= a[["uci"]])
  expect_true(a[["lci"]] >= -1 && a[["uci"]] <= 1)
})

test_that("one-sided intervals open towards the bound", {
  set.seed(2)
  l <- percBendCor(x, y, conf.level = 0.95, sides = "left", R = 199)
  expect_identical(l[["uci"]], 1)
  set.seed(2)
  r <- percBendCor(x, y, conf.level = 0.95, sides = "right", R = 199)
  expect_identical(r[["lci"]], -1)
})

test_that("other interval types are available", {
  set.seed(3)
  r <- winsorCor(x, y, conf.level = 0.9, R = 299, type = "bca")
  expect_true(all(is.finite(r)))
  expect_error(winsorCor(x, y, conf.level = 0.9, type = "stud"), "type")
})
