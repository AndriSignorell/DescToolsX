day <- function(x) as.Date(x, origin = "2025-12-31")     # 1 = 1 Jan 2026

test_that("all ways to end a gap time", {
  r <- gapTimes(rep(1, 5), as.Date("2025-01-06") + c(0, 28, 84, 140, 168),
                end = as.Date("2025-12-31"), state = c("A", "A", "A", "B", "B"),
                maxGap = 180)
  expect_equal(r$time, c(28, 56, 56, 28, 180))
  expect_identical(as.character(r$status),
                   c("event", "event", "switch", "event", "gap"))
  expect_identical(r$episode, rep(1L, 5))
  expect_identical(r$segment, c(1L, 1L, 1L, 2L, 2L))
  expect_identical(r$n, c(1L, 2L, 3L, 1L, 2L))
  expect_s3_class(r$date, "Date")
})

test_that("the boundary of maxGap", {
  st <- function(d, end = 1000) {
    r <- gapTimes(c(1, 1), c(0, d), end = end, maxGap = 180)
    paste(r$status[1], r$time[1], r$episode[2])
  }
  expect_identical(st(180), "event 180 1")
  expect_identical(st(181), "gap 180 2")
  lst <- function(end) {
    r <- gapTimes(1, 0, end = end, maxGap = 180)
    paste(r$status, r$time)
  }
  expect_identical(lst(180), "end 180")
  expect_identical(lst(181), "gap 180")
  expect_identical(lst(0), "end 0")
  # without maxGap only the end censors
  expect_equal(gapTimes(1, 0, end = 5000)$time, 5000)
})

test_that("an event after the end of its predecessor starts a new episode", {
  r <- gapTimes(rep(1, 4), c(0, 30, 60, 90), end = c(40, 40, 200, 200))
  expect_equal(r$time, c(30, 10, 30, 110))
  expect_identical(as.character(r$status), c("event", "end", "event", "end"))
  expect_identical(r$episode, c(1L, 1L, 2L, 2L))
  expect_identical(r$segment, c(1L, 1L, 2L, 2L))
  expect_identical(r$n, c(1L, 2L, 1L, 2L))
  # on the last day the next event is still observed
  expect_identical(as.character(gapTimes(c(1, 1), c(0, 40), end = c(40, 90))$
                                  status[1]), "event")
})

test_that("a long gap takes precedence over a switch", {
  r <- gapTimes(c(1, 1), c(0, 200), end = 300, state = c("A", "B"),
                maxGap = 180)
  expect_identical(as.character(r$status), c("gap", "end"))
  expect_identical(r$episode, 1:2)
})

test_that("a return to a former state is a new segment", {
  r <- gapTimes(rep(1, 3), c(0, 30, 60), end = 90,
                state = factor(c("A", "B", "A")))
  expect_identical(r$segment, 1:3)
  expect_s3_class(r$state, "factor")
})

test_that("sorting, and no state", {
  r <- gapTimes(c("b", "a", "b", "a"), day(c(50, 9, 10, 2)), end = day(60))
  expect_identical(r$id, c("a", "a", "b", "b"))
  expect_equal(r$date, day(c(2, 9, 10, 50)))
  expect_equal(r$time, c(7, 51, 40, 10))
  expect_false("state" %in% names(r))
})

test_that("agreement with an event-by-event evaluation", {
  set.seed(1)
  for (k in 1:30) {
    n   <- 80
    x   <- unique(data.frame(id = sample(6, n, TRUE), d = sample(400, n, TRUE)))
    x$s <- sample(c("A", "B", "C"), nrow(x), TRUE, c(6, 2, 1))
    cut <- sample(100:300, 1)
    x$e <- ifelse(x$d <= cut, cut, 420)
    g   <- sample(c(10, 30, 60, Inf), 1)
    r   <- gapTimes(x$id, x$d, end = x$e, state = x$s, maxGap = g)
    x   <- x[order(x$id, x$d), ]
    ep <- sg <- nn <- 0
    for (i in seq_len(nrow(x))) {
      if (i == 1 || x$id[i] != x$id[i - 1]) { ep <- sg <- nn <- 1 }
      else if (stt %in% c("gap", "end")) { ep <- ep + 1; sg <- sg + 1; nn <- 1 }
      else if (stt == "switch") { sg <- sg + 1; nn <- 1 }
      else nn <- nn + 1
      z    <- x$d[x$id == x$id[i] & x$d > x$d[i]]
      nx   <- if (length(z)) min(z) else Inf
      stop.at <- min(nx, x$e[i])
      stt  <- if (stop.at - x$d[i] > g) "gap" else if (nx > x$e[i]) "end" else
        if (x$s[i + 1] != x$s[i]) "switch" else "event"
      expect_identical(
        c(as.character(r$status[i]), r$time[i], r$episode[i], r$segment[i], r$n[i]),
        as.character(c(stt, min(stop.at - x$d[i], g), ep, sg, nn)))
    }
  }
})

test_that("missing values and empty input", {
  expect_warning(r <- gapTimes(c(1, 1, NA, 1), c(1, NA, 5, 11), end = 20), "2 ")
  expect_equal(r$time, c(10, 9))
  expect_no_warning(gapTimes(c(1, NA), c(1, 5), end = 20, na.rm = TRUE))
  expect_error(gapTimes(1, 1, end = NA_real_), "end")
  expect_error(gapTimes(1, 1, end = 5, state = NA), "state")
  z <- gapTimes(numeric(), day(numeric()), end = day(5), state = character())
  expect_identical(nrow(z), 0L)
  expect_identical(names(z), names(gapTimes(1, 1, end = 2, state = "A")))
  expect_s3_class(z$date, "Date")
})

test_that("invalid arguments", {
  expect_error(gapTimes(c(1, 1), c(5, 5), end = 9), "same day")
  expect_error(gapTimes(1, 5, end = 4), "after the end")
  expect_error(gapTimes(1, 1:2, end = 4), "length")
  expect_error(gapTimes(1:3, 1:3, end = 4:5), "length")
  expect_error(gapTimes(1, 1, end = 4, state = 1:2), "length")
  expect_error(gapTimes(1, 1, end = 4, maxGap = 0), "maxGap")
  expect_error(gapTimes(1, 1, end = Inf), "finite")
  expect_error(gapTimes(1, Sys.time(), end = Sys.time()), "Date")
  expect_error(gapTimes(1, "2026-01-01", end = "2026-01-02"), "Date")
  expect_error(gapTimes(1, Sys.Date(), end = 5), "same class")
})
