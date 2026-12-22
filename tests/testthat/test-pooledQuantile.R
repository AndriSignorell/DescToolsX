
# tests for pooledQuantile() / pooledMedian()

q2 <- rbind(c(0, 10, 20, 35,  90),
            c(2, 15, 30, 50, 120))
n2 <- c(1000, 2000)


test_that("reference values for the standard example", {
  expect_equal(pooledMedian(n2, q2), 80 / 3)
  expect_equal(pooledQuantile(n2, q2, probs = c(.25, .5, .75)),
               c(13.03030303, 26.66666667, 47.69230769), tolerance = 1e-8)
})


test_that("a single group reproduces its quantiles exactly", {
  expect_identical(pooledQuantile(10, q2[1, ], probs = c(0, .25, .5, .75, 1)),
                   q2[1, ])
  expect_identical(pooledQuantile(c(1, 2), rbind(q2[1, ], q2[1, ]),
                                  probs = c(0, .25, .5, .75, 1)),
                   q2[1, ])
})


test_that("identical groups reproduce their quantiles on a decile grid", {
  set.seed(3)
  qd <- sort(rexp(11))
  expect_equal(pooledQuantile(runif(50), matrix(qd, 50, 11, byrow = TRUE),
                              p = seq(0, 1, .1), probs = seq(0, 1, .1)),
               qd)
})


test_that("result is invariant to group order and scaling of n", {
  m <- pooledMedian(n2, q2)
  expect_equal(pooledMedian(rev(n2), q2[2:1, ]), m)
  expect_equal(pooledMedian(n2 / 1000, q2), m)
  expect_equal(pooledMedian(n2 * 1e6, q2), m)
})


test_that("positive affine transformations carry over", {
  pr <- c(.1, .5, .9)
  expect_equal(pooledQuantile(n2, 3 * q2 + 5, probs = pr),
               3 * pooledQuantile(n2, q2, probs = pr) + 5)
})


test_that("point masses from tied quantiles are handled", {
  qt <- rbind(c(0, 10, 10, 20, 30),
              c(5, 12, 18, 25, 40))
  nt <- c(50, 80)
  # analytical values of the piecewise uniform mixture
  expect_equal(pooledQuantile(nt, qt, probs = c(.1, .25, .4, .5, .75, .9)),
               c(6.643478261, 10, 12.98181818, 15.81818182,
                 23.47826087, 30.25),
               tolerance = 1e-8)
  # single group with point mass of 25 % at 10
  expect_identical(pooledQuantile(1, qt[1, ], probs = c(.25, .4, .5, .6)),
                   c(10, 10, 10, 14))
  # tied minimum and maximum
  expect_identical(pooledQuantile(c(1, 1), rbind(c(0, 0, 2, 3, 4),
                                                 c(1, 2, 3, 4, 4)),
                                  probs = c(.01, .99)),
                   c(0, 4))
})


test_that("constant groups are handled", {
  expect_identical(pooledMedian(5, rep(7, 5)), 7)
  expect_equal(pooledQuantile(c(10, 20), rbind(rep(7, 5), c(0, 5, 10, 15, 20)),
                              probs = c(.25, .5, .75)),
               c(7, 7, 12.5))
  expect_identical(pooledMedian(c(5e7, 5e7 + 1), rbind(rep(0, 5), rep(100, 5))),
                   100)
  expect_identical(pooledMedian(c(5e7 + 1, 5e7), rbind(rep(0, 5), rep(100, 5))),
                   0)
})


test_that("gaps between groups return the lower end (generalised inverse)", {
  expect_identical(pooledMedian(c(1, 1), rbind(0:4, 10:14)), 4)
  expect_identical(pooledQuantile(c(1, 2), rbind(0:4, 10:14), probs = 1 / 3), 4)
  expect_identical(pooledQuantile(c(1, 1, 1), rbind(0:4, 10:14, 20:24),
                                  probs = c(1 / 3, 2 / 3)),
                   c(4, 14))
})


test_that("probs 0 and 1 return the smallest and largest knot", {
  expect_identical(pooledQuantile(n2, q2, probs = c(0, 1)), c(0, 120))
})


test_that("integer input does not overflow", {
  qi <- c(-2e9L, -1e9L, 0L, 1e9L, 2e9L)
  expect_identical(pooledMedian(c(2e9L, 2e9L), rbind(qi, qi)), 0)
  expect_type(pooledQuantile(1L, 1:5), "double")
})


test_that("invariants hold on random input", {
  set.seed(2)
  for (r in 1:2000) {
    k  <- sample(1:4, 1)
    qq <- t(apply(matrix(round(rexp(5 * k), sample(0:1, 1)), k), 1, cumsum))
    nn <- runif(k, 1, 100)
    m  <- pooledMedian(nn, qq)
    pq <- pooledQuantile(nn, qq, probs = seq(0, 1, .01))
    expect_true(m >= min(qq[, 3]) && m <= max(qq[, 3]))
    expect_false(is.unsorted(pq))
  }
})


test_that("agrees with simulation from the same model", {
  qt <- rbind(c(0, 10, 10, 20, 30),
              c(5, 12, 18, 25, 40))
  nt <- c(50, 80)
  p  <- c(0, .25, .5, .75, 1)
  set.seed(1)
  s <- unlist(lapply(seq_along(nt), function(i)
    approx(p, qt[i, ], xout = runif(round(4e5 * nt[i] / sum(nt))))$y))
  pr <- c(.1, .4, .5, .75, .9)
  expect_equal(pooledQuantile(nt, qt, probs = pr),
               unname(quantile(s, pr, type = 1)), tolerance = 0.01)
})


test_that("invalid input is rejected", {
  expect_error(pooledMedian(c(1, 2), q2[1, ]),            "Invalid")
  expect_error(pooledMedian(c(0, 2), q2),                 "Invalid")
  expect_error(pooledMedian(c(NA, 2), q2),                "Invalid")
  expect_error(pooledMedian(n2, q2[, 5:1]),               "Invalid")
  expect_error(pooledMedian(n2, cbind(q2[, 1:4], NA)),    "Invalid")
  expect_error(pooledMedian(n2, q2[, 1:4]),               "Invalid")
  expect_error(pooledMedian("a", q2[1, ]),                "Invalid")
  expect_error(pooledQuantile(n2, q2[, 2:4], p = c(.25, .5, .75)), "'p'")
  expect_error(pooledQuantile(n2, q2, p = c(0, .5, .25, .75, 1)), "'p'")
  expect_error(pooledQuantile(n2, q2, probs = 1.1),       "'probs'")
  expect_error(pooledQuantile(n2, q2, probs = NA),        "'probs'")
})
