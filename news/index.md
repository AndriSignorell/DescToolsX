# Changelog

## DescToolsX (development version)

### New functions for epidemiology and claims data

- [`smd()`](../reference/smd.md) gives standardized mean differences for
  numeric and categorical variables, optionally weighted.
  `tOne(smd = TRUE)` adds them to the table.
- [`confusion()`](../reference/confusion.md) reports confidence
  intervals for sensitivity, specificity, predictive values, prevalence
  and detection rates (`byclassCI`), as well as the likelihood ratios
  with their intervals.
- [`scv()`](../reference/scv.md) gives the systematic component of
  variation between regions, [`plotFunnel()`](../reference/scv.md) the
  corresponding funnel plot.
- [`episodes()`](../reference/episodes.md) merges intervals per person
  to episodes, with a permissible gap.

### Bug fixes (review 0.0.0.973)

- [`priceIndex()`](../reference/priceIndex.md) (Sato–Vartia) no longer
  returns wrong weights or `NA` when expenditure shares are unchanged;
  the logarithmic mean uses [`log1p()`](https://rdrr.io/r/base/Log.html)
  for nearby values.
- [`priceIndex()`](../reference/priceIndex.md),
  [`quantityIndex()`](../reference/priceIndex.md) and
  [`chainedIndex()`](../reference/chainedIndex.md) promote integer
  prices and quantities to double before multiplying (no overflow to
  `NA`).
- [`sdX()`](../reference/varX.md) forwards `estimator` for grouped data
  (`Freq`); the ML estimator was ignored.
- [`varX()`](../reference/varX.md) for grouped data sums squared
  deviations instead of subtracting raw moments, so shifted class limits
  no longer lose the variance.
- [`quantileX()`](../reference/quantileX.md)/[`medianX()`](../reference/medianX.md)
  type 2: the tie tolerance is now relative to `p` (8 machine epsilons),
  so a strict majority is no longer taken for a tie; cumulative weights
  and midpoints are computed in double.
- [`lc()`](../reference/Lc.md) checks the length of `weights` before
  removing missing pairs and validates `na.rm`; the generalized Lorenz
  curve of zero income is zero instead of `NaN`.
- [`averagePrecision()`](../reference/averagePrecision.md) compares
  neighbouring scores directly instead of
  [`diff()`](https://rdrr.io/r/base/diff.html), which overflowed for
  large integer scores.
- [`logLoss()`](../reference/logLoss.md) clips on the log scale, so a
  tiny `eps` no longer yields `Inf` or `NaN`.
- [`smd()`](../reference/smd.md) for categorical variables uses the
  closed form D² = Σ d²/m / Σ p₁p₂/m, stable for very small overlap.

### Changes

- The bootstrap intervals of [`gini()`](../reference/gini.md),
  [`huberM()`](../reference/huberM.md),
  [`skew()`](../reference/skew.md), [`kurt()`](../reference/kurt.md) and
  [`hodgesLehmann()`](../reference/hodgesLehmann.md) no longer fail if
  there are more observations than replicates. The default type is then
  `"perc"` instead of `"bca"`.
- [`lc()`](../reference/Lc.md) and [`predict.Lc()`](../reference/Lc.md)
  gain `weightType`. With `"sampling"` the bootstrap interval is
  appropriate for sampling weights. Frequency weights with a large sum
  are no longer slow; intervals for a given seed change.
- The formula interface of [`lc()`](../reference/Lc.md) supports
  `weights`, also for grouped data.
- [`gini()`](../reference/gini.md) gains `weightType`. The interval for
  frequency weights is now that of the expanded data. It used to
  resample rows, as is appropriate for `weightType = "sampling"`.
- [`gini()`](../reference/gini.md) requires whole numbers as frequency
  weights, unless `unbiased = FALSE`, and so does
  [`lc()`](../reference/Lc.md). For other weights both have
  `weightType = "sampling"`.
- [`gini()`](../reference/gini.md) returns `NA` in case of missing
  values or empty data, instead of an error.

### Amount of output

- The amount of output is now requested with `output` throughout,
  replacing a mixture of arguments. The former ones are gone:
  - [`desc()`](../reference/Desc.md) and its print methods:
    `verbose = 1/2/3` is now `output = "reduced"/"default"/"extended"`.
    The default can be set with `setDescToolsXOption(output = )`, the
    options `Desc.verbose`, `DescTools.verbose` and `DescToolsX.verbose`
    are no longer read.
  - `etaSq(anova = TRUE)`, `cronbachAlpha(returnConditional = TRUE)` and
    `polychorCor(returnSE = TRUE)` are now `output = "extended"`.
  - `kendallW(test = TRUE)` is now `output = "test"`, as in
    [`hoeffdingD()`](../reference/hoeffdingD.md).
  - [`findCor()`](../reference/findCor.md) loses `verbose`;
    `output = "report"` contains the log.
- `krippAlpha(output = "extended")` names the estimate `est` instead of
  `alpha`, as [`percAgreement()`](../reference/percAgreement.md) does.
- [`desc()`](../reference/Desc.md) of a table computes everything
  regardless of `output`, so the level can be changed when printing.

### Bug fixes

- [`desc()`](../reference/Desc.md) of a 2 x 2 table printed the
  contingency coefficient in the row labelled Cramer’s V.
- The level of detail had no effect on categorical ~ categorical pairs,
  nor in [`print()`](https://rdrr.io/r/base/print.html) for data frames
  and lists.
- [`desc()`](../reference/Desc.md) of a table stopped when a row or
  column was empty, e.g. because of unused factor levels, and for tables
  with a single row or column. Empty rows and columns are now ignored in
  tests and measures.
- All association measures now treat empty rows and columns alike: they
  are ignored. [`cramerV()`](../reference/cramerV.md),
  [`tschuprowT()`](../reference/tschuprowT.md) and
  [`phiCoef()`](../reference/phiCoef.md) returned `NaN` or stopped;
  [`stuartTauC()`](../reference/ordAssocs.md) and
  [`uncertCoef()`](../reference/uncertCoef.md) were slightly off.
- With fewer than two rows or columns left, all of them return `NA`
  (mutual information 0), where they gave 0, `NaN`, `Inf` or an error
  before.
- [`print()`](https://rdrr.io/r/base/print.html) of a
  [`percTable()`](../reference/percTable.md) stopped for tables with an
  empty row or column.
- `plotit = TRUE` had no effect for dates; they get a
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method.

### Robust estimators (from Wilcox’s WRS functions)

- [`varX()`](../reference/varX.md) and [`sdX()`](../reference/varX.md)
  gain `trim`: winsorized variance / SD, cut at the same positions as
  `meanX(trim =)`. For matrices and data frames the winsorized
  covariance matrix.
- [`meanSE()`](../reference/meanSE.md) gains `trim`: standard error of
  the trimmed mean (Tukey-McLaughlin), as used by
  `lumen::meanCI(trim =)`.
- New [`winsorCor()`](../reference/winsorCor.md) and
  [`percBendCor()`](../reference/winsorCor.md): winsorized and
  percentage bend correlation, with bootstrap confidence intervals
  (percentile by default).
- New [`cliffDelta()`](../reference/cliffDelta.md): Cliff’s delta with
  Cliff’s asymmetric interval, computed in O(n log n).
- [`cohenD()`](../reference/cohenD.md) gains `trim`: with `trim > 0` the
  robust effect size of Algina, Keselman & Penfield (2005), with
  bootstrap interval.
- [`quantileX()`](../reference/quantileX.md) gains `type = "hd"`, the
  Harrell-Davis estimator (also available in
  [`iqrX()`](../reference/iqrX.md)).

## DescToolsX 0.0.0.945

### New features

- Descriptive layer of the DescToolsX package suite and redesigned
  successor to DescTools: frequency and contingency tables, measures of
  location, dispersion, shape and concentration, association and
  agreement coefficients, effect sizes, and classifier metrics.
- [`desc()`](../reference/Desc.md) is a single generic dispatching on
  the type of the input, so vectors, factors, dates, variable pairs,
  tables and whole data frames are described through one entry point.
- Common interfaces [`Association()`](../reference/Association.md) and
  [`Agreement()`](../reference/Agreement.md) collect the respective
  families of coefficients behind one call.
- Performance-critical routines are implemented in C++ via Rcpp,
  RcppArmadillo and RcppParallel.

### Changes from DescTools

- Consistent lowerCamelCase naming throughout; function names, argument
  names and argument order follow the design rules of the suite.
- The classifier and prediction metrics work on vectors and tables only.
  Their methods for fitted models
  ([`confusion()`](../reference/confusion.md) for `glm`, `multinom`,
  `rpart`, `randomForest`, `svm`, `lda` and `qda`;
  [`cStat()`](../reference/cStat.md) for `glm`;
  [`mae()`](../reference/mae.md), [`mse()`](../reference/mse.md),
  [`rmse()`](../reference/rmse.md), [`mape()`](../reference/mape.md) and
  [`smape()`](../reference/smape.md) for `lm`) moved to the modelling
  package alloy, together with the model branches of
  [`brierScore()`](../reference/brierScore.md),
  [`averagePrecision()`](../reference/averagePrecision.md) and
  [`logLoss()`](../reference/logLoss.md). These three are now generics
  with a default method `(x, ref)`; `ref` is required.
- Base utilities, graphics and inferential procedures have moved into
  the separate packages bedrock, pharos and lumen; DescToolsX now
  depends on them instead of carrying its own copies.

### Acknowledgements

Parts of the code and documentation were reviewed with the help of large
language models (OpenAI Codex, Anthropic Claude). Every suggestion was
assessed, edited and verified by the maintainer, who remains solely
responsible for the content of this package.
