day <- function(x) as.Date(x, origin = "2025-12-31")     # 1 = 1 Jan 2026

test_that("the boundary of the gap", {
  ne <- function(s, gap) nrow(episodes(c(1, 1), c(1, s), c(5, s + 3), gap = gap))
  expect_identical(ne(5, 0), 1L)      # overlap
  expect_identical(ne(6, 0), 1L)      # adjoining
  expect_identical(ne(7, 0), 2L)
  expect_identical(ne(7, 1), 1L)
  expect_identical(ne(8, 1), 2L)
  expect_identical(ne(1000, Inf), 1L)
})

test_that("a short interval within a long one does not end the episode", {
  r <- episodes(c(1, 1, 1), c(1, 5, 20), c(30, 10, 40))
  expect_identical(nrow(r), 1L)
  expect_equal(r$end, 40)
  expect_equal(r$covered, 40)
})

test_that("the summary is right", {
  r <- episodes(c(2, 1, 1, 1), day(c(5, 100, 1, 8)), day(c(9, 110, 5, 10)),
                gap = 3)
  expect_identical(r$id, c(1, 1, 2))
  expect_identical(r$episode, c(1L, 2L, 1L))
  expect_s3_class(r$start, "Date")
  expect_equal(r$start, day(c(1, 100, 5)))
  expect_equal(r$end, day(c(10, 110, 9)))
  expect_equal(r$n, c(2, 1, 1))
  expect_equal(r$days, c(10, 11, 5))
  expect_equal(r$covered, c(8, 11, 5))
})

test_that("index is in the order of the input", {
  expect_identical(episodes(c("b", "a", "a", "b"), c(1, 100, 1, 2),
                            c(5, 110, 5, 3), output = "index"),
                   c(1L, 2L, 1L, 1L))
})

test_that("agreement with a day-by-day count", {
  set.seed(1)
  for (k in 1:20) {
    n  <- 60
    id <- sample(5, n, TRUE)
    s  <- sample(-300:300, n, TRUE)
    e  <- s + rpois(n, 8)
    g  <- sample(0:6, 1)
    r  <- episodes(id, s, e, gap = g)
    for (i in unique(id)) {
      d <- sort(unique(unlist(Map(seq, s[id == i], e[id == i]))))
      brk <- which(diff(d) - 1 > g)
      ri  <- r[r$id == i, ]
      expect_equal(ri$start, d[c(1, brk + 1)])
      expect_equal(ri$end, d[c(brk, length(d))])
      expect_equal(ri$covered,
                   as.vector(table(findInterval(d, ri$start))))
    }
    expect_identical(sum(r$n), as.integer(n))
  }
})

test_that("missing values and empty input", {
  expect_warning(r <- episodes(c(1, 1, NA), c(1, NA, 1), c(2, 5, 3)), "2 ")
  expect_identical(nrow(r), 1L)
  expect_identical(episodes(c(1, 1), c(1, NA), c(2, 5), output = "index",
                            na.rm = TRUE), c(1L, NA))
  z <- episodes(numeric(), day(numeric()), day(numeric()))
  expect_identical(nrow(z), 0L)
  expect_identical(names(z), names(episodes(1, 1, 1)))
  expect_s3_class(z$start, "Date")
})

test_that("invalid arguments", {
  expect_error(episodes(1, 5, 4), "before")
  expect_error(episodes(1, 1:2, 4), "length")
  expect_error(episodes(1, 1, 4, gap = -1), "gap")
  expect_error(episodes(1, Sys.time(), Sys.time()), "Date")
  expect_error(episodes(1, "2026-01-01", "2026-01-02"), "Date")
  expect_error(episodes(1, Sys.Date(), 5), "same class")
  expect_error(episodes(1, 1.5, 4), "whole")
})
