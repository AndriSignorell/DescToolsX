# 📦 DescToolsX

**Title:** Tools for Descriptive Statistics — New Generation  
**License:** GPL (≥ 2)

## 🧩 Overview

`DescToolsX` is the descriptive-statistics layer of the **DescToolsX
ecosystem** and the redesigned successor to `DescTools`. It collects the
routines needed to describe, summarise and explore data before any model
is fitted: frequency and contingency tables, measures of location,
dispersion, shape and concentration, association and agreement
coefficients, effect sizes, and metrics for evaluating classifiers.

A single
[`desc()`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
generic dispatches on the type of the input, so a numeric vector, a
factor, a pair of variables or a whole data frame are all described
through the same entry point.

📖 **Documentation:** <https://andrisignorell.github.io/DescToolsX/>

## ⚙️ Installation

``` r

install.packages("DescToolsX")
```

Or the development version from GitHub:

``` r

remotes::install_github("AndriSignorell/DescToolsX")
```

## 📚 Core Features

### 🔹 Describing Data

- [`desc()`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
  — one generic, dispatching on vector, factor, date, numeric pair,
  table or data frame
- [`abstract()`](https://andrisignorell.github.io/DescToolsX/reference/abstract.md)
  — compact structure of a data frame including labels
- [`freq()`](https://andrisignorell.github.io/DescToolsX/reference/freq.md),
  [`freq2D()`](https://andrisignorell.github.io/DescToolsX/reference/freq2D.md),
  [`percTable()`](https://andrisignorell.github.io/DescToolsX/reference/percTable.md),
  [`expFreq()`](https://andrisignorell.github.io/DescToolsX/reference/expFreq.md)
  — frequency and contingency tables
- [`tOne()`](https://andrisignorell.github.io/DescToolsX/reference/tOne.md)
  — “table one” style summaries

### 🔹 Location, Dispersion and Shape

- [`meanX()`](https://andrisignorell.github.io/DescToolsX/reference/meanX.md),
  [`medianX()`](https://andrisignorell.github.io/DescToolsX/reference/medianX.md),
  [`modeX()`](https://andrisignorell.github.io/DescToolsX/reference/modeX.md),
  [`quantileX()`](https://andrisignorell.github.io/DescToolsX/reference/quantileX.md),
  [`rangeX()`](https://andrisignorell.github.io/DescToolsX/reference/rangeX.md)
- [`gmean()`](https://andrisignorell.github.io/DescToolsX/reference/gmean.md),
  [`hmean()`](https://andrisignorell.github.io/DescToolsX/reference/hmean.md),
  [`huberM()`](https://andrisignorell.github.io/DescToolsX/reference/huberM.md),
  [`tukeyBiweight()`](https://andrisignorell.github.io/DescToolsX/reference/tukeyBiweight.md),
  [`hodgesLehmann()`](https://andrisignorell.github.io/DescToolsX/reference/hodgesLehmann.md)
- [`varX()`](https://andrisignorell.github.io/DescToolsX/reference/varX.md),
  [`madX()`](https://andrisignorell.github.io/DescToolsX/reference/madX.md),
  [`iqrX()`](https://andrisignorell.github.io/DescToolsX/reference/iqrX.md),
  [`meanAbsDev()`](https://andrisignorell.github.io/DescToolsX/reference/meanAbsDev.md),
  [`meanSE()`](https://andrisignorell.github.io/DescToolsX/reference/meanSE.md),
  [`coefVar()`](https://andrisignorell.github.io/DescToolsX/reference/coefVar.md)
- [`skew()`](https://andrisignorell.github.io/DescToolsX/reference/skew.md),
  [`kurt()`](https://andrisignorell.github.io/DescToolsX/reference/kurt.md)

### 🔹 Association and Correlation

- Nominal:
  [`cramerV()`](https://andrisignorell.github.io/DescToolsX/reference/cramerV.md),
  [`contCoef()`](https://andrisignorell.github.io/DescToolsX/reference/contCoef.md),
  [`phiCoef()`](https://andrisignorell.github.io/DescToolsX/reference/phiCoef.md),
  [`tschuprowT()`](https://andrisignorell.github.io/DescToolsX/reference/tschuprowT.md),
  [`gkLambda()`](https://andrisignorell.github.io/DescToolsX/reference/gkLambda.md),
  [`uncertCoef()`](https://andrisignorell.github.io/DescToolsX/reference/uncertCoef.md),
  [`gkTau()`](https://andrisignorell.github.io/DescToolsX/reference/gkTau.md),
  [`yule()`](https://andrisignorell.github.io/DescToolsX/reference/yule.md)
- Ordinal:
  [`ordAssocs()`](https://andrisignorell.github.io/DescToolsX/reference/ordAssocs.md),
  [`conDisPairs()`](https://andrisignorell.github.io/DescToolsX/reference/conDisPairs.md),
  [`kendallW()`](https://andrisignorell.github.io/DescToolsX/reference/kendallW.md)
- Continuous:
  [`pearsonCor()`](https://andrisignorell.github.io/DescToolsX/reference/pearsonCor.md),
  [`spearmanCor()`](https://andrisignorell.github.io/DescToolsX/reference/spearmanCor.md),
  [`partialCor()`](https://andrisignorell.github.io/DescToolsX/reference/partialCor.md),
  [`polychorCor()`](https://andrisignorell.github.io/DescToolsX/reference/polychorCor.md),
  [`hoeffdingD()`](https://andrisignorell.github.io/DescToolsX/reference/hoeffdingD.md),
  [`findCor()`](https://andrisignorell.github.io/DescToolsX/reference/findCor.md)
- [`Association()`](https://andrisignorell.github.io/DescToolsX/reference/Association.md)
  — common interface across the measures

### 🔹 Agreement and Reliability

- [`cohenKappa()`](https://andrisignorell.github.io/DescToolsX/reference/cohenKappa.md),
  [`kappaM()`](https://andrisignorell.github.io/DescToolsX/reference/kappaM.md),
  [`randolphKappa()`](https://andrisignorell.github.io/DescToolsX/reference/randolphKappa.md),
  [`krippAlpha()`](https://andrisignorell.github.io/DescToolsX/reference/krippAlpha.md)
- [`icc()`](https://andrisignorell.github.io/DescToolsX/reference/icc.md),
  [`ccc()`](https://andrisignorell.github.io/DescToolsX/reference/ccc.md),
  [`percAgreement()`](https://andrisignorell.github.io/DescToolsX/reference/percAgreement.md),
  [`pabak()`](https://andrisignorell.github.io/DescToolsX/reference/pabak.md),
  [`raterFrame()`](https://andrisignorell.github.io/DescToolsX/reference/raterFrame.md)
- [`cronbachAlpha()`](https://andrisignorell.github.io/DescToolsX/reference/cronbachAlpha.md),
  [`blandAltmanData()`](https://andrisignorell.github.io/DescToolsX/reference/blandAltmanData.md)
- [`Agreement()`](https://andrisignorell.github.io/DescToolsX/reference/Agreement.md)
  — common interface across the measures

### 🔹 Effect Sizes

- [`cohenD()`](https://andrisignorell.github.io/DescToolsX/reference/cohenD.md),
  [`cohenH()`](https://andrisignorell.github.io/DescToolsX/reference/cohenH.md),
  [`glassDelta()`](https://andrisignorell.github.io/DescToolsX/reference/glassDelta.md),
  [`etaSq()`](https://andrisignorell.github.io/DescToolsX/reference/etaSq.md)

### 🔹 Model and Classifier Metrics

- [`auc()`](https://andrisignorell.github.io/DescToolsX/reference/auc.md),
  [`cStat()`](https://andrisignorell.github.io/DescToolsX/reference/cStat.md),
  [`brierScore()`](https://andrisignorell.github.io/DescToolsX/reference/brierScore.md)
- [`mae()`](https://andrisignorell.github.io/DescToolsX/reference/mae.md),
  [`mape()`](https://andrisignorell.github.io/DescToolsX/reference/mape.md),
  [`mse()`](https://andrisignorell.github.io/DescToolsX/reference/mse.md),
  [`rmse()`](https://andrisignorell.github.io/DescToolsX/reference/rmse.md),
  [`nmae()`](https://andrisignorell.github.io/DescToolsX/reference/nmae.md),
  [`nmse()`](https://andrisignorell.github.io/DescToolsX/reference/nmse.md),
  [`smape()`](https://andrisignorell.github.io/DescToolsX/reference/smape.md)
- [`isConfusionTable()`](https://andrisignorell.github.io/DescToolsX/reference/isConfusionTable.md),
  [`normalizeToConfusion()`](https://andrisignorell.github.io/DescToolsX/reference/normalizeToConfusion.md)
- [`oddsRatio()`](https://andrisignorell.github.io/DescToolsX/reference/oddsRatio.md),
  [`relRisk()`](https://andrisignorell.github.io/DescToolsX/reference/relRisk.md)

### 🔹 Inequality and Diversity

- [`gini()`](https://andrisignorell.github.io/DescToolsX/reference/gini.md),
  [`atkinson()`](https://andrisignorell.github.io/DescToolsX/reference/atkinson.md),
  [`theil()`](https://andrisignorell.github.io/DescToolsX/reference/theil.md),
  [`lc()`](https://andrisignorell.github.io/DescToolsX/reference/Lc.md)
  (Lorenz curve)
- [`herfindahl()`](https://andrisignorell.github.io/DescToolsX/reference/herfindahl.md),
  [`rosenbluth()`](https://andrisignorell.github.io/DescToolsX/reference/rosenbluth.md),
  [`simpson()`](https://andrisignorell.github.io/DescToolsX/reference/simpson.md),
  [`divCoef()`](https://andrisignorell.github.io/DescToolsX/reference/divCoef.md)
- [`entropy()`](https://andrisignorell.github.io/DescToolsX/reference/entropy.md),
  [`mutInf()`](https://andrisignorell.github.io/DescToolsX/reference/mutInf.md)

### 🔹 Dates and Time

- [`addMonths()`](https://andrisignorell.github.io/DescToolsX/reference/AddMonths.md),
  [`asYm()`](https://andrisignorell.github.io/DescToolsX/reference/asYm.md),
  [`countWorkDays()`](https://andrisignorell.github.io/DescToolsX/reference/countWorkDays.md),
  [`generation()`](https://andrisignorell.github.io/DescToolsX/reference/generation.md),
  [`zodiac()`](https://andrisignorell.github.io/DescToolsX/reference/zodiac.md)
- date predicates and conversions,
  [`cutAge()`](https://andrisignorell.github.io/DescToolsX/reference/cutAge.md)

### 🔹 Transformation, Binning and Missing Values

- [`boxCox()`](https://andrisignorell.github.io/DescToolsX/reference/boxCox.md),
  [`boxCoxLambda()`](https://andrisignorell.github.io/DescToolsX/reference/boxCoxLambda.md),
  [`yeoJohnson()`](https://andrisignorell.github.io/DescToolsX/reference/yeoJohnson.md),
  [`logSt()`](https://andrisignorell.github.io/DescToolsX/reference/logSt.md),
  [`scaleX()`](https://andrisignorell.github.io/DescToolsX/reference/scaleX.md)
- [`cutQ()`](https://andrisignorell.github.io/DescToolsX/reference/cutQ.md),
  [`cut.integer()`](https://andrisignorell.github.io/DescToolsX/reference/cut.integer.md)
- [`impute()`](https://andrisignorell.github.io/DescToolsX/reference/impute.md),
  [`imputeKnn()`](https://andrisignorell.github.io/DescToolsX/reference/imputeKnn.md)
- [`outlier()`](https://andrisignorell.github.io/DescToolsX/reference/outlier.md),
  [`extremes()`](https://andrisignorell.github.io/DescToolsX/reference/extremes.md),
  [`lof()`](https://andrisignorell.github.io/DescToolsX/reference/lof.md)

## 🚀 Design Principles

- **Consistent** — lowerCamelCase API and uniform argument conventions
  across the whole DescToolsX suite
- **Fast** — performance-critical routines implemented in Rcpp and
  RcppArmadillo
- **Generic** — S3 generics with methods for vectors, factors, matrices,
  tables, and data frames
- **Robust** — validated inputs, informative errors, extensive testthat
  coverage

## 🧪 Example

``` r

library(DescToolsX)

# one generic for very different inputs
desc(iris$Sepal.Length)
desc(iris$Species)
desc(iris)

# frequency table with cumulative columns
freq(iris$Species)

# association between two factors
cramerV(table(mtcars$cyl, mtcars$gear))

# effect size and confidence interval
cohenD(mpg ~ am, data = mtcars)
```

## 🧱 The Suite

`DescToolsX` builds on `bedrock` (base utilities), `pharos` (graphics)
and `lumen` (tests, confidence intervals, distributions). `alloy`
(modelling), `pons` (MS-Office) and `swissValet` (RStudio addins)
complete the family.

## 🙏 Acknowledgements

Parts of the code and documentation were reviewed with the help of large
language models (OpenAI Codex, Anthropic Claude). Every suggestion was
assessed, edited and verified by the maintainer, who remains solely
responsible for the content of this package.

## 📜 License

GPL (≥ 2)
