withr::local_options(list(DescToolsX.plotit = FALSE))

tab <- as.table(matrix(c(12, 5, 7, 9), 2,
                       dimnames = list(a = c("a1", "a2"), b = c("b1", "b2"))))

m <- matrix(c(153, 153, 167, 123, 108, 109, 89, 122, 167),
            nrow = 3, byrow = TRUE,
            dimnames = list(c("Brent", "Camden", "Westminster"),
                            c("Allanah", "Maria", "Rhonda")))

test_that("2x2 tables get the 2x2 tests, matching stats::", {
  d <- desc(tab)
  expect_s3_class(d, c("Desc.table", "Desc"))
  expect_identical(d$ttype, "t2x2")
  expect_equal(d$n, 33)
  expect_identical(d$dim, c(2L, 2L))

  ref  <- chisq.test(tab, correct = FALSE)
  refc <- chisq.test(tab, correct = TRUE)
  expect_equal(unname(d$chisq.test$statistic), unname(ref$statistic))
  expect_equal(d$chisq.test$p.value, ref$p.value)
  expect_equal(unname(d$chisq.test$parameter), 1)
  expect_equal(as.vector(d$chisq.test$expected), as.vector(ref$expected))
  expect_equal(unname(d$chisq.test.cont$statistic), unname(refc$statistic))
  expect_equal(d$fisher.test$p.value, fisher.test(tab)$p.value)
  expect_equal(d$mcnemar.test$p.value, mcnemar.test(tab)$p.value)
  expect_false(is.null(d$or))
  expect_true(d$approx.ok)
  expect_false(desc(as.table(matrix(c(1, 2, 3, 4), 2)))$approx.ok)
})

test_that("r x c matrices dispatch to desc.table", {
  d <- desc(m)
  expect_s3_class(d, "Desc.table")
  expect_identical(d$ttype, "trxc")
  ref <- chisq.test(m)
  expect_equal(unname(d$chisq.test$statistic), unname(ref$statistic))
  expect_equal(unname(d$chisq.test$parameter), 4)
  expect_null(d$fisher.test)
  expect_null(d$or)
  expect_false(is.null(d$loglik.chisq.test))
  expect_false(is.null(d$mh.test))
  expect_no_error(desc(m, prop = "cols"))
})

test_that("1-dim tables are tested against the uniform distribution", {
  t1 <- table(c(rep("a", 10), rep("b", 5), rep("c", 3)))
  d  <- desc(t1)
  expect_identical(d$ttype, "t1dim")
  ref <- chisq.test(c(10, 5, 3))
  expect_equal(unname(d$chisq.test$statistic), unname(ref$statistic))
  expect_equal(unname(d$chisq.test$parameter), 2)
  expect_equal(d$chisq.test$p.value, ref$p.value)
  expect_output(expect_invisible(print(d)), "1-dim uniform")
})

test_that("n-dim tables test mutual independence like summary.table()", {
  d   <- desc(Titanic)
  ref <- summary(Titanic)
  expect_identical(d$ttype, "tndim")
  expect_equal(unname(d$chisq.test$statistic), unname(ref$statistic))
  expect_equal(unname(d$chisq.test$parameter), unname(ref$parameter))
  expect_equal(d$chisq.test$p.value, ref$p.value)
  expect_null(d$perctab)
  expect_output(expect_invisible(print(d)), "4-dim table")
  expect_s3_class(desc(array(1:8, c(2, 2, 2))), "Desc.table")
})

test_that("output is stored and every level prints", {
  for (v in c("reduced", "default", "extended")) {
    dm <- desc(m, output = v)
    dt <- desc(tab, output = v)
    expect_identical(dm$meta$output, v)
    expect_output(expect_invisible(print(dm)), "Chi-squared", info = v)
    expect_output(print(dt), "Fisher", info = v)
  }
})

test_that(".chisqIndependence() applies Yates only to 2x2", {
  expect_identical(.chisqIndependence(m, correct = TRUE)$statistic,
                   .chisqIndependence(m, correct = FALSE)$statistic)
  expect_match(.chisqIndependence(tab, correct = TRUE)$method, "Yates")
})


test_that("the conf. level legend accompanies every table of intervals", {
  # 2x2: the estimates table with intervals appears unless reduced;
  # its legend used to be unreachable
  out1 <- capture.output(print(desc(tab, output = "reduced")))
  out2 <- capture.output(print(desc(tab, output = "default")))
  expect_false(any(grepl("conf. level", out1, fixed = TRUE)))
  expect_true(any(grepl("95% conf. level", out2, fixed = TRUE)))
  # r x c: intervals only in the full table of the extended output
  expect_false(any(grepl("conf. level",
                         capture.output(print(desc(m, output = "default"))),
                         fixed = TRUE)))
  expect_true(any(grepl("conf. level",
                        capture.output(print(desc(m, output = "extended"))),
                        fixed = TRUE)))
})

test_that("output only selects what is printed, so print() can override it", {
  lev <- c("reduced", "default", "extended")
  for (z in list(m, tab)) {
    strip <- function(d) { d$meta <- NULL; d }
    # the interval of the contingency coefficient is bootstrapped
    d <- lapply(lev, function(v) { set.seed(1); desc(z, output = v) })
    expect_equal(strip(d[[1]]), strip(d[[3]]))
    for (i in seq_along(lev))
      expect_identical(capture.output(print(d[[2]], output = lev[i],
                                            printHeader = FALSE)),
                       capture.output(print(d[[i]], printHeader = FALSE)),
                       info = lev[i])
    # strictly more lines per level
    k <- vapply(d, function(y) length(capture.output(print(y))), 1L)
    expect_true(all(diff(k) > 0))
  }
})

test_that("an explicit prop is respected at every level", {
  d <- desc(m, prop = "cols", output = "extended")
  expect_null(d$perctabExt)
  expect_false(any(grepl("p.row", capture.output(print(d)), fixed = TRUE)))
  out <- capture.output(print(desc(m, output = "extended")))
  expect_true(any(grepl("p.row", out, fixed = TRUE)))
  expect_true(any(grepl("p.col", out, fixed = TRUE)))
})

test_that("the 2x2 estimates show Cramer's V under its own name", {
  # row 1 of the association table is the contingency coefficient
  ln <- grep("Cramer's V",
             capture.output(print(desc(tab, output = "extended"))),
             value = TRUE)
  expect_length(ln, 1L)
  expect_match(ln, sprintf("%.3f", cramerV(tab)), fixed = TRUE)
  expect_false(isTRUE(all.equal(round(unname(cramerV(tab)), 3),
                                round(unname(contCoef(tab)), 3))))
})

test_that("a perfect association does not warn about rows not shown", {
  expect_no_warning(desc(as.table(diag(3) * 5)))
})
