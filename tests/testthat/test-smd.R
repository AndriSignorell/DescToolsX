test_that("numeric: mean difference over the average variance", {
  x <- mtcars$mpg; g <- mtcars$am
  m <- tapply(x, g, mean); v <- tapply(x, g, var)
  expect_equal(smd(x, g), unname((m[2] - m[1]) / sqrt(mean(v))))
  # independent of the group sizes, and of location and scale
  expect_equal(smd(3 * x + 7, g), smd(x, g))
  expect_equal(smd(x, -g), -smd(x, g))
})

test_that("dichotomous: the type does not matter", {
  g <- mtcars$am
  p <- tapply(mtcars$vs, g, mean)
  d <- unname((p[2] - p[1]) / sqrt(mean(p * (1 - p))))
  expect_equal(smd(mtcars$vs, g), d)
  expect_equal(smd(mtcars$vs == 1, g), d)
  expect_equal(smd(factor(mtcars$vs), g), d)
  expect_equal(smd(c("a", "b")[mtcars$vs + 1], g), d)
})

test_that("categorical: Mahalanobis distance of Yang and Dalton", {
  x <- factor(mtcars$cyl); g <- mtcars$am
  p <- prop.table(table(x, g), 2)
  # dropping the first level
  dd <- p[-1, 2] - p[-1, 1]
  S  <- (diag(p[-1, 1]) - tcrossprod(p[-1, 1]) +
         diag(p[-1, 2]) - tcrossprod(p[-1, 2])) / 2
  expect_equal(smd(x, g), sqrt(drop(dd %*% solve(S) %*% dd)))
  # an unused level changes nothing
  expect_equal(smd(factor(x, levels = c(levels(x), "z")), g), smd(x, g))
})

test_that("weights", {
  x <- mtcars$hp; g <- mtcars$am
  expect_equal(smd(x, g, weights = rep(5, 32)), smd(x, g))
  # scale within the groups is irrelevant
  set.seed(1); w <- runif(32)
  expect_equal(smd(x, g, weights = ifelse(g == 1, 10 * w, w)),
               smd(x, g, weights = w))
  expect_equal(smd(c(x, 999), c(g, 1), weights = c(w, 0)),
               smd(x, g, weights = w))
  # integer weights replicate proportions exactly
  k <- sample(1:3, 32, TRUE)
  expect_equal(smd(factor(mtcars$cyl), g, weights = k),
               smd(factor(rep(mtcars$cyl, k)), rep(g, k)))
  m <- sapply(split(1:32, g), function(i) weighted.mean(x[i], w[i]))
  v <- sapply(split(1:32, g), function(i) cov.wt(cbind(x[i]), w[i] / sum(w[i]))$cov)
  expect_equal(smd(x, g, weights = w), unname((m[2] - m[1]) / sqrt(mean(v))))
})

test_that("more than two groups: the largest pairwise value", {
  x <- mtcars$mpg; g <- mtcars$cyl
  pr <- combn(unique(g), 2)
  expect_equal(smd(x, g), max(abs(apply(pr, 2, function(p)
    smd(x[g %in% p], g[g %in% p])))))
})

test_that("a data frame gives one value per variable", {
  r <- smd(mtcars[, c("mpg", "vs")], mtcars$am)
  expect_equal(r, c(mpg = smd(mtcars$mpg, mtcars$am),
                    vs = smd(mtcars$vs, mtcars$am)))
})

test_that("missing values", {
  x <- c(NA, mtcars$mpg); g <- c(0, mtcars$am)
  expect_identical(smd(x, g), NA_real_)
  expect_equal(smd(x, g, na.rm = TRUE), smd(mtcars$mpg, mtcars$am))
  expect_identical(smd(c(NA, NA), 1:2, na.rm = TRUE), NA_real_)
  expect_identical(smd(1:3, rep(1, 3)), NA_real_)
  expect_error(smd(x, g, weights = -g - 1), "weights")
})

test_that("the unit does not matter", {
  x <- c(1, 2, 3, 2, 3, 4); g <- rep(0:1, each = 3)
  for (u in c(1e-100, 1e-15, 1, 1e15, 1e100))
    expect_equal(smd(x * u, g), 1)
})

test_that("no variation", {
  g <- rep(0:1, each = 3)
  expect_identical(smd(rep(0.1, 6), g), 0)
  expect_identical(smd(rep(0.1, 6), g, weights = c(0.3, 7, 1/3, 2, 0.1, 11)), 0)
  expect_identical(smd(c(1, 1, 1, 2, 2, 2), g), Inf)
  expect_identical(smd(c(2, 2, 2, 1, 1, 1), g), -Inf)
  expect_identical(smd(letters[1:6], g), Inf)
  expect_equal(smd(rep(c("a", "b", "c"), 2), g), 0)
  expect_identical(smd(c(1, 2, 3), c(0, 1, 1)), NA_real_)
})

test_that("tOne appends the column", {
  # cyl x am has small cells: mute only chisq.test()'s approximation warning
  tOne_q <- function(...)
    withCallingHandlers(tOne(...), warning = function(w)
      if (grepl("Chi-squared approximation", conditionMessage(w)))
        invokeRestart("muffleWarning"))
  fmt <- list(abs = style(digits = 0), num = style(digits = 1),
              per = style(fmt = "%", digits = 1),
              pval = style(fmt = "*", naForm = "   "))
  d <- data.frame(num = mtcars$mpg, dich = mtcars$vs, cat = factor(mtcars$cyl))
  a <- unclass(tOne_q(d, mtcars$am, fmt = fmt))
  b <- tOne_q(d, mtcars$am, fmt = fmt, smd = TRUE)
  expect_s3_class(b, "TOne")
  expect_false(is.null(attr(b, "legend")))
  b <- unclass(b)
  expect_identical(ncol(b), ncol(a) + 1L)
  expect_equal(unname(b[, -ncol(b)]), unname(a[, seq_len(ncol(a))]),
               ignore_attr = TRUE)
  expect_identical(colnames(b)[ncol(b)], "SMD")
  v <- b[, "SMD"]
  expect_equal(as.numeric(v[v != ""]),
               unname(round(abs(smd(d, mtcars$am)), 3)))
  # n, num, dich, cat and its three levels
  expect_identical(unname(v == ""), c(TRUE, FALSE, FALSE, FALSE, rep(TRUE, 3)))
  # other layouts
  expect_identical(ncol(unclass(tOne_q(d, mtcars$am, fmt = fmt, smd = TRUE,
                                     tests = NA, total = FALSE))), 4L)
  expect_identical(dim(tOne(d, fmt = fmt, smd = TRUE)), dim(tOne(d, fmt = fmt)))
  expect_identical(nrow(tOne_q(d, mtcars$am, fmt = fmt, smd = TRUE,
                             addLength = FALSE)), 6L)
  expect_identical(ncol(tOne(NA, mtcars$am, fmt = fmt, smd = TRUE,
                             varNames = "Title", tests = NA)),
                   ncol(tOne_q(d, mtcars$am, fmt = fmt, smd = TRUE, tests = NA)))
})
