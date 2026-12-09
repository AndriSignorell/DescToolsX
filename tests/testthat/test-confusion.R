# helper: simple 2-class setup
.pred2 <- factor(c("A","A","B","B","A","B","A","B"))
.ref2  <- factor(c("A","B","A","B","A","B","B","A"))

# binary calls pass pos explicitly; the default and its message are tested once
test_that("confusion announces the positive class it picked", {
  expect_message(res <- confusion(.pred2, .ref2), "'pos' not specified")
  expect_s3_class(res, "Confusion")
})

test_that("confusion returns an object of class 'Confusion'", {
  expect_s3_class(confusion(.pred2, .ref2, pos = "A"), "Confusion")
})

test_that("confusion result contains required components", {
  res <- confusion(.pred2, .ref2, pos = "A")
  expect_true(all(c("table","acc","n","kappa","byclass") %in% names(res)))
})

test_that("confusion accuracy is in [0, 1]", {
  res <- confusion(.pred2, .ref2, pos = "A")
  expect_gte(res$acc, 0)
  expect_lte(res$acc, 1)
})

test_that("confusion accuracy CI: lci <= acc <= uci", {
  res <- confusion(.pred2, .ref2, pos = "A")
  expect_lte(res$accLci, res$acc)
  expect_gte(res$accUci, res$acc)
})

test_that("confusion n equals total number of observations", {
  res <- confusion(.pred2, .ref2, pos = "A")
  expect_equal(res$n, length(.pred2))
})

test_that("confusion kappa is in [-1, 1]", {
  res <- confusion(.pred2, .ref2, pos = "A")
  expect_gte(res$kappa, -1)
  expect_lte(res$kappa,  1)
})

test_that("confusion perfect prediction gives accuracy 1", {
  x <- factor(c("A","A","B","B"))
  res <- confusion(x, x, pos = "A")
  expect_equal(res$acc, 1)
})

test_that("confusion byclass contains expected row metrics", {
  res <- confusion(.pred2, .ref2, pos = "A")
  expected_rows <- c("sens","spec","ppv","npv")
  expect_true(all(expected_rows %in% rownames(res$byclass)))
})

test_that("confusion.table accepts a table directly", {
  tab <- table(Pred = .pred2, Ref = .ref2)
  res <- confusion(tab, pos = "A")
  expect_s3_class(res, "Confusion")
})

test_that("confusion multiclass returns byclass with one column per class", {
  pred <- factor(c("A","B","C","A","B","C","A","B","C"))
  ref  <- factor(c("A","A","C","B","B","C","A","C","B"))
  res  <- confusion(pred, ref)
  expect_equal(ncol(res$byclass), 3L)
})

test_that("confusion na.rm = TRUE handles missing values", {
  pred <- factor(c("A","B",NA,"A","B"))
  ref  <- factor(c("A","B","A","B","A"))
  expect_s3_class(confusion(pred, ref, na.rm = TRUE, pos = "A"), "Confusion")
})

test_that("sensitivity() extracts sensitivity from a confusion object", {
  res <- sensitivity(.pred2, .ref2, pos = "A")
  expect_gte(res, 0)
  expect_lte(res, 1)
})

test_that("specificity() extracts specificity from a confusion object", {
  res <- specificity(.pred2, .ref2, pos = "A")
  expect_gte(res, 0)
  expect_lte(res, 1)
})



test_that("confusion() survives class labels that are substrings of each other", {
  
  # "A" is a substring of "AB": grep(pos, ..., fixed = TRUE) matched both
  # and collapsed the 2x2 table to 1x1 without any error
  tab <- as.table(matrix(c(30, 5, 8, 27), nrow = 2,
                         dimnames = list(c("A", "AB"), c("A", "AB"))))
  
  res <- confusion(tab, pos = "A")
  
  expect_equal(dim(res$table), c(2L, 2L))
  expect_equal(res$n, 70)
  expect_equal(res$diag, 57)
  expect_equal(unname(res$acc), 57 / 70)
})


test_that("confusion() rejects an unknown positive class", {
  tab <- as.table(matrix(c(30, 5, 8, 27), nrow = 2,
                         dimnames = list(c("no", "yes"), c("no", "yes"))))
  expect_error(confusion(tab, pos = "maybe"), "class labels")
})


test_that("multiclass one-vs-all collapsing is label-exact", {
  
  lbl <- c("1", "10", "11")
  tab <- as.table(matrix(c(20, 3, 2,
                           4, 18, 5,
                           1, 6, 21), nrow = 3, byrow = TRUE,
                         dimnames = list(lbl, lbl)))
  
  res <- confusion(tab)
  
  # sensitivity of class "1" is 20 / (20 + 4 + 1)
  expect_equal(unname(res$byclass["sens", "1"]), 20 / 25)
  expect_equal(sum(res$byclass["prev", ]), 1)
})

test_that("confusion metrics agree with an asymmetric hand-calculated table", {
  tab <- matrix(c(30, 5, 10, 55), 2, byrow = TRUE,
                dimnames = list(c("yes", "no"), c("yes", "no")))
  res <- confusion(tab, pos = "yes", conf.level = 0.9)
  expected <- c(sens = 30/40, spec = 55/60, ppv = 30/35,
                npv = 55/65, prev = 0.4, detrate = 0.3, detprev = 0.35,
                bacc = (30/40 + 55/60)/2, fval = 60/75,
                mcc = (30*55 - 5*10)/sqrt(35*40*60*65),
                lrPos = (30/40)/(5/60), lrNeg = (10/40)/(55/60))
  expect_equal(res$byclass[, "yes"], expected)
  expect_equal(res$n, 100)
  expect_equal(res$diag, 85)
  expect_equal(res$acc, 0.85)
  expect_equal(res$nir, 0.6)
  expect_equal(unname(res$kappa), (0.85 - 0.53)/(1 - 0.53))
  expect_equal(res$accPValue,
               stats::binom.test(85, 100, p = 0.6, alternative = "greater")$p.value)
  expect_equal(unname(sensitivity(tab, pos = "yes")), 30/40)
  expect_equal(unname(specificity(tab, pos = "yes")), 55/60)
})

test_that("confusion rejects malformed inputs and confidence levels", {
  tab <- matrix(c(30, 5, 10, 55), 2,
                dimnames = list(c("yes", "no"), c("yes", "no")))
  expect_error(confusion(matrix(1:6, 2)), "square numeric matrix")
  expect_error(confusion(matrix("a", 2, 2)), "square numeric matrix")
  bad <- tab
  colnames(bad) <- rev(colnames(bad))
  expect_error(confusion(bad, pos = "yes"), "must be identical")
  for (level in list(NA_real_, 0, 1, Inf, "0.95", c(0.8, 0.9), numeric())) {
    expect_error(confusion(tab, pos = "yes", conf.level = level), "single number")
  }
  expect_error(confusion(c("yes", "no")), "ref.*must be provided")
  expect_error(confusion(c("yes", "no"), "yes"), "same length")
})

test_that("confusion removes pairs with missing predictions or references", {
  pred <- c("yes", "no", NA, "yes", "no", "yes", "no", "yes")
  ref <- c("yes", "yes", "no", NA, "no", "no", "yes", "yes")
  keep <- complete.cases(pred, ref)
  expected <- confusion(pred[keep], ref[keep], pos = "yes", na.rm = FALSE)
  expect_identical(confusion(pred, ref, pos = "yes", na.rm = TRUE), expected)
})

test_that("confusion returns NA statistics for missing values unless na.rm", {
  pred <- c("yes", "no", NA, "yes", "no", "yes", "no", "yes")
  ref <- c("yes", "yes", "no", NA, "no", "no", "yes", "yes")
  keep <- complete.cases(pred, ref)
  full <- confusion(pred[keep], ref[keep], pos = "yes")
  res <- confusion(pred, ref, pos = "yes")

  # the structure and the table of the complete pairs are kept
  expect_s3_class(res, "Confusion")
  expect_named(res, names(full))
  expect_identical(res$table, full$table)
  expect_identical(dim(res$byclass), dim(full$byclass))

  # every statistic is NA, as a double
  for (nm in c("acc", "accLci", "accUci", "nir", "accPValue", "kappa",
               "mcnemarPValue"))
    expect_identical(res[[nm]], NA_real_, info = nm)
  expect_true(all(is.na(res$byclass)))
  expect_true(is.na(sensitivity(pred, ref, pos = "yes")))

  # and the object still prints
  expect_output(print(res), "Confusion")
})

test_that("confusion reports undefined precision and MCC for an empty prediction margin", {
  tab <- matrix(c(0, 0, 10, 20), 2, byrow = TRUE,
                dimnames = list(c("yes", "no"), c("yes", "no")))
  res <- confusion(tab, pos = "yes")
  expect_true(is.na(res$byclass["mcc", "yes"]))
  expect_true(is.na(res$byclass["ppv", "yes"]))
  expect_equal(unname(res$byclass["sens", "yes"]), 0)
  expect_equal(unname(res$byclass["spec", "yes"]), 1)
})

test_that("Confusion printing supports binary, multiclass and legacy objects", {
  binary <- confusion(.pred2, .ref2, pos = "A", conf.level = 0.9)
  out <- capture.output(ret <- withVisible(print(binary)))
  expect_false(ret$visible)
  expect_s3_class(ret$value, "Confusion")
  expect_match(paste(out, collapse = "\n"), "90% CI", fixed = TRUE)
  expect_match(paste(out, collapse = "\n"), "'Positive' Class : A", fixed = TRUE)
  binary$conf.level <- NULL
  expect_output(print(binary), "95% CI")
  tab <- matrix(c(20, 3, 2, 4, 18, 5, 1, 6, 21), 3,
                dimnames = list(LETTERS[1:3], LETTERS[1:3]))
  multi <- confusion(tab, pos = "ignored for multiclass")
  expect_null(multi$pos)
  out <- paste(capture.output(print(multi)), collapse = "\n")
  expect_match(out, "Overall Statistics")
  expect_match(out, "Statistics by Class")
})

test_that("Confusion plotting draws on a file device", {
  path <- tempfile(fileext = ".pdf")
  grDevices::pdf(path)
  on.exit({ grDevices::dev.off(); unlink(path) }, add = TRUE)
  expect_error(plot(confusion(.pred2, .ref2, pos = "A"), main = "Classification"), NA)
})


# -- class-wise intervals and likelihood ratios ------------------------------

test_that("confusion gives intervals for the class-wise proportions", {

  tab <- as.table(matrix(c(80, 20, 15, 185), 2,
                         dimnames = rep(list(c("pos", "neg")), 2)))
  r  <- confusion(tab, pos = "pos", conf.level = 0.9)
  ci <- r$byclassCI[, , "pos"]
  expect_identical(rownames(ci), rownames(r$byclass))
  b  <- function(...) unname(lumen::binomCI(..., conf.level = 0.9)[2:3])
  expect_equal(unname(ci["sens", ]), b(80, 100))
  expect_equal(unname(ci["spec", ]), b(185, 200))
  expect_equal(unname(ci["ppv", ]),  b(80, 95))
  expect_equal(unname(ci["npv", ]),  b(185, 205))
  expect_equal(unname(ci["prev", ]), b(100, 300))
  expect_true(all(is.na(ci[c("bacc", "fval", "mcc"), ])))

  expect_equal(r$byclass["lrPos", 1], 0.8 / 0.075, ignore_attr = TRUE)
  expect_equal(r$byclass["lrNeg", 1], 0.2 / 0.925, ignore_attr = TRUE)
  expect_true(ci["lrPos", "lci"] < r$byclass["lrPos", 1] &&
              ci["lrPos", "uci"] > r$byclass["lrPos", 1])
  expect_output(print(r), "Sensitivity : 0\\.8.*\\(0\\.")
  expect_output(print(r), "Pos Likelihood Ratio")
})

test_that("confusion copes with zero cells and several classes", {

  x <- factor(c("A", "A", "B", "B"))
  r <- confusion(x, x, pos = "A")
  expect_identical(unname(r$byclass["lrPos", ]), Inf)
  expect_identical(unname(r$byclass["lrNeg", ]), 0)
  expect_output(print(r))

  # the positive class never occurs in the reference
  r <- confusion(factor(c("A", "B", "B"), levels = c("A", "B")),
                 factor(c("B", "B", "B"), levels = c("A", "B")), pos = "A")
  expect_true(all(is.na(r$byclassCI["sens", , ])))
  expect_output(print(r))

  z <- factor(rep(letters[1:3], 5))
  y <- factor(rep(letters[c(1, 2, 3, 1, 1)], 3))
  r <- confusion(z, y)
  expect_identical(dim(r$byclassCI), c(12L, 2L, 3L))
  expect_output(print(r), "Pos Likelihood Ratio")

  r <- confusion(factor(c("A", "B", NA)), factor(c("A", "B", "A")), pos = "A")
  expect_true(all(is.na(r$byclassCI)))
  expect_output(print(r))
})
