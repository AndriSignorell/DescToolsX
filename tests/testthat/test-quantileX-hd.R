# quantileX(type = "hd"); reference values from Wilcox's hd()

x <- c(2.1, 2.5, 2.7, 3.0, 3.1, 3.4, 3.6, 3.9, 4.2, 25, -1.3, 2.9)

test_that("Harrell-Davis matches Wilcox's hd()", {
  expect_equal(quantileX(x, c(0.1, 0.5, 0.9), type = "hd", names = FALSE),
               c(0.424930618644, 3.10881757811, 14.9041827025),
               tolerance = 1e-10)
})

test_that("weights are a convex combination of the order statistics", {
  # symmetric data: median estimate is the centre
  expect_equal(unname(quantileX(c(1, 2, 3, 4, 5), 0.5, type = "hd")), 3)
  expect_equal(quantileX(x, c(0, 1), type = "hd", names = FALSE),
               range(x))
  q <- quantileX(x, seq(0, 1, 0.1), type = "hd", names = FALSE)
  expect_false(is.unsorted(q))
})

test_that("names, NA probs and missing data", {
  expect_named(quantileX(x, c(0.25, 0.75), type = "hd"), c("25%", "75%"))
  r <- quantileX(x, c(0.5, NA), type = "hd", names = FALSE)
  expect_true(is.na(r[2]) && !is.na(r[1]))
  expect_true(is.na(quantileX(c(x, NA), 0.5, type = "hd")))
  expect_equal(quantileX(c(x, NA), 0.5, type = "hd", na.rm = TRUE),
               quantileX(x, 0.5, type = "hd"))
})

test_that("iqrX passes type = 'hd' through", {
  q <- quantileX(x, c(0.25, 0.75), type = "hd", names = FALSE)
  expect_equal(iqrX(x, type = "hd"), diff(q))
})

test_that("invalid combinations are errors", {
  expect_error(quantileX(x, weights = rep(1, 12), type = "hd"), "weighted")
  expect_error(quantileX(x, type = "HD"), "hd")
  expect_error(quantileX(letters, type = "hd"), "numeric")
})
