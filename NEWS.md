
# DescToolsX (development version)

## New functions for epidemiology and claims data

- `smd()` gives standardized mean differences for numeric and categorical
  variables, optionally weighted. `tOne(smd = TRUE)` adds them to the table.
- `confusion()` reports confidence intervals for sensitivity, specificity,
  predictive values, prevalence and detection rates (`byclassCI`), as well as
  the likelihood ratios with their intervals.
- `scv()` gives the systematic component of variation between regions,
  `plotFunnel()` the corresponding funnel plot.
- `episodes()` merges intervals per person to episodes, with a permissible
  gap.
- `gapTimes()` gives the times between recurrent events per person, with
  censoring at a switch, a long gap or the end of the observation.
- `pooledQuantile()` and `pooledMedian()` estimate the quantiles of pooled
  groups from their sizes and reported quantiles.

## Changes

- The bootstrap intervals of `gini()`, `huberM()`, `skew()`, `kurt()` and
  `hodgesLehmann()` no longer fail if there are more observations than
  replicates. The default type is then `"perc"` instead of `"bca"`.
- `lc()` and `predict.Lc()` gain `weightType`. With `"sampling"` the bootstrap interval
  is appropriate for sampling weights. Frequency weights with a large sum are
  no longer slow; intervals for a given seed change.
- The formula interface of `lc()` supports `weights`, also for grouped data.
- `gini()` gains `weightType`. The interval for frequency weights is now that
  of the expanded data. It used to resample rows, as is appropriate for
  `weightType = "sampling"`.
- `gini()` requires whole numbers as frequency weights, unless
  `unbiased = FALSE`, and so does `lc()`. For other weights both have
  `weightType = "sampling"`.
- `gini()` returns `NA` in case of missing values or empty data, instead of an
  error.

## Amount of output

- The amount of output is now requested with `output` throughout, replacing
  a mixture of arguments. The former ones are gone:
    - `desc()` and its print methods: `verbose = 1/2/3` is now
      `output = "reduced"/"default"/"extended"`. The default can be set with
      `setDescToolsXOption(output = )`, the options `Desc.verbose`,
      `DescTools.verbose` and `DescToolsX.verbose` are no longer read.
    - `etaSq(anova = TRUE)`, `cronbachAlpha(returnConditional = TRUE)` and
      `polychorCor(returnSE = TRUE)` are now `output = "extended"`.
    - `kendallW(test = TRUE)` is now `output = "test"`, as in `hoeffdingD()`.
    - `findCor()` loses `verbose`; `output = "report"` contains the log.
- `krippAlpha(output = "extended")` names the estimate `est` instead of
  `alpha`, as `percAgreement()` does.
- `desc()` of a table computes everything regardless of `output`, so the
  level can be changed when printing.

## Bug fixes

- `desc()` of a 2 x 2 table printed the contingency coefficient in the row
  labelled Cramer's V.
- The level of detail had no effect on categorical ~ categorical pairs, nor
  in `print()` for data frames and lists.
- `desc()` of a table stopped when a row or column was empty, e.g. because of
  unused factor levels, and for tables with a single row or column. Empty
  rows and columns are now ignored in tests and measures.
- All association measures now treat empty rows and columns alike: they are
  ignored. `cramerV()`, `tschuprowT()` and `phiCoef()` returned `NaN` or
  stopped; `stuartTauC()` and `uncertCoef()` were slightly off.
- With fewer than two rows or columns left, all of them return `NA` (mutual
  information 0), where they gave 0, `NaN`, `Inf` or an error before.
- `print()` of a `percTable()` stopped for tables with an empty row or column.
- `plotit = TRUE` had no effect for dates; they get a `plot()` method.
- `priceIndex()` (Sato–Vartia) no longer returns wrong weights or `NA` when
  expenditure shares are unchanged; the logarithmic mean uses `log1p()` for
  nearby values.
- `priceIndex()`, `quantityIndex()` and `chainedIndex()` promote integer
  prices and quantities to double before multiplying (no overflow to `NA`).
- `sdX()` forwards `estimator` for grouped data (`Freq`); the ML estimator
  was ignored.
- `varX()` for grouped data sums squared deviations instead of subtracting
  raw moments, so shifted class limits no longer lose the variance.
- `quantileX()`/`medianX()` type 2: the tie tolerance is now relative to `p`
  (8 machine epsilons), so a strict majority is no longer taken for a tie;
  cumulative weights and midpoints are computed in double.
- `lc()` checks the length of `weights` before removing missing pairs and
  validates `na.rm`; the generalized Lorenz curve of zero income is zero
  instead of `NaN`.
- `averagePrecision()` compares neighbouring scores directly instead of
  `diff()`, which overflowed for large integer scores.
- `logLoss()` clips on the log scale, so a tiny `eps` no longer yields `Inf`
  or `NaN`.
- `smd()` for categorical variables uses the closed form
  D² = Σ d²/m / Σ p₁p₂/m, stable for very small overlap.

## Robust estimators (from Wilcox's WRS functions)

- `varX()` and `sdX()` gain `trim`: winsorized variance / SD, cut at the
  same positions as `meanX(trim =)`. For matrices and data frames the
  winsorized covariance matrix.
- `meanSE()` gains `trim`: standard error of the trimmed mean
  (Tukey-McLaughlin), as used by `lumen::meanCI(trim =)`.
- New `winsorCor()` and `percBendCor()`: winsorized and percentage bend
  correlation, with bootstrap confidence intervals (percentile by default).
- New `cliffDelta()`: Cliff's delta with Cliff's asymmetric interval,
  computed in O(n log n).
- `cohenD()` gains `trim`: with `trim > 0` the robust effect size of
  Algina, Keselman & Penfield (2005), with bootstrap interval.
- `quantileX()` gains `type = "hd"`, the Harrell-Davis estimator
  (also available in `iqrX()`).

# DescToolsX 0.0.0.945

## New features

- Descriptive layer of the DescToolsX package suite and redesigned
  successor to DescTools: frequency and contingency tables, measures of
  location, dispersion, shape and concentration, association and
  agreement coefficients, effect sizes, and classifier metrics.
- `desc()` is a single generic dispatching on the type of the input, so
  vectors, factors, dates, variable pairs, tables and whole data frames
  are described through one entry point.
- Common interfaces `Association()` and `Agreement()` collect the
  respective families of coefficients behind one call.
- Performance-critical routines are implemented in C++ via Rcpp,
  RcppArmadillo and RcppParallel.

## Changes from DescTools

- Consistent lowerCamelCase naming throughout; function names, argument
  names and argument order follow the design rules of the suite.
- The classifier and prediction metrics work on vectors and tables only.
  Their methods for fitted models (`confusion()` for `glm`, `multinom`,
  `rpart`, `randomForest`, `svm`, `lda` and `qda`; `cStat()` for `glm`;
  `mae()`, `mse()`, `rmse()`, `mape()` and `smape()` for `lm`) moved to
  the modelling package alloy, together with the model branches of
  `brierScore()`, `averagePrecision()` and `logLoss()`. These three are
  now generics with a default method `(x, ref)`; `ref` is required.
- Base utilities, graphics and inferential procedures have moved into
  the separate packages bedrock, pharos and lumen; DescToolsX now
  depends on them instead of carrying its own copies.

## Acknowledgements

Parts of the code and documentation were reviewed with the help of large
language models (OpenAI Codex, Anthropic Claude). Every suggestion was
assessed, edited and verified by the maintainer, who remains solely
responsible for the content of this package.
