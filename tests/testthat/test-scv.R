x <- c(A = 10, B = 30, C = 22, D = 85)
e <- c(12, 20, 25, 90)

test_that("scv follows the definition", {
  expect_equal(scv(x, e), 100 / 4 * (sum((x - e)^2 / e^2) - sum(1 / e)))
  r <- scv(x, e, output = "extended")
  expect_equal(r[["scv"]], scv(x, e))
  expect_equal(r[["eq"]], max(x / e) / min(x / e))
  ct <- chisq.test(x, p = e / sum(e))
  expect_equal(r[["statistic"]], unname(ct$statistic))
  expect_equal(r[["p.value"]], ct$p.value)
  # a general shift does not affect the test
  expect_equal(scv(x, 2 * e, output = "extended")[["p.value"]], ct$p.value)
})

test_that("scv recovers the variance between regions", {
  set.seed(1)
  ex <- rep(c(20, 50, 200), 4000)
  th <- rgamma(12000, shape = 1 / 0.06, scale = 0.06)   # variance 0.06
  expect_equal(scv(rpois(12000, ex * th), ex), 6, tolerance = 0.05)
  expect_lt(abs(scv(rpois(12000, ex), ex)), 0.2)
})

test_that("missing values and invalid arguments", {
  expect_identical(scv(c(x, NA), c(e, 1)), NA_real_)
  expect_equal(scv(c(x, NA), c(e, 1), na.rm = TRUE), scv(x, e))
  expect_length(scv(c(x, NA), c(e, 1), output = "extended"), 7)
  expect_identical(scv(1, 1), NA_real_)
  expect_error(scv(x, e[-1]), "length")
  expect_error(scv(x + 0.5, e), "'x'")
  expect_error(scv(x, e - 12), "'expected'")
})

test_that("funnel limits are close to the Poisson quantiles", {
  l <- .funnelLimits(c(5, 50, 5000), 0.95)
  expect_equal(l$lci[3], 1 - 1.96 / sqrt(5000), tolerance = 1e-3)
  expect_equal(l$uci[3], 1 + 1.96 / sqrt(5000), tolerance = 1e-3)
  expect_true(all(l$lci >= 0))
})

test_that("plotFunnel marks the regions outside", {
  local_null_device()
  r <- plotFunnel(c(a = 50, b = 101, c = 160), c(50, 100, 100))
  expect_identical(r$out, c(FALSE, FALSE, TRUE))
  expect_identical(rownames(r), c("a", "b", "c"))
  expect_no_error(plotFunnel(x, e, conf.level = 0.95, labels = FALSE))
  expect_no_error(plotFunnel(unname(x), e, main = "Funnel", labels = 1:4))
  expect_warning(plotFunnel(c(x, NA), c(e, 1)), "missing")
  expect_no_warning(plotFunnel(c(x, NA), c(e, 1), na.rm = TRUE))
  expect_error(plotFunnel(x, e, conf.level = 95), "conf.level")
})

test_that("funnel: no more than 1 - conf.level outside, limits and test agree", {
  for (cl in c(0.95, 0.998)) for (e in c(0.01, 0.1, 0.5, 1, 3, 3.7, 10, 80)) {
    k   <- 0:300
    out <- .funnelOut(k, e, cl)
    expect_lte(sum(dpois(k[out], e)), 1 - cl)
    l <- .funnelLimits(e, cl)
    expect_identical(k / e < l$lci | k / e > l$uci, out)
  }
  # a single event where 0.1 is expected has a probability of 9.5%
  local_null_device()
  expect_false(plotFunnel(c(1, 5), c(0.1, 5), conf.level = 0.95)$out[1])
  expect_true(plotFunnel(c(2, 5), c(0.1, 5), conf.level = 0.95)$out[1])
  # large numbers, missing values
  expect_true(all(is.finite(unlist(.funnelLimits(c(1e-3, 1e6), 0.998)))))
  expect_true(is.na(.funnelLimits(c(1, NA), 0.95)$uci[2]))
})
