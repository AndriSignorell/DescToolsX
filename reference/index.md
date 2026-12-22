# Package index

## Package Overview & Interfaces

Package overview, shared interfaces, constants, options, and
documentation tools.

- [`DescToolsX`](https://andrisignorell.github.io/DescToolsX/reference/DescToolsX.md)
  [`DescToolsX-package`](https://andrisignorell.github.io/DescToolsX/reference/DescToolsX.md)
  : DescToolsX: Descriptive Statistics and Exploratory Data Analysis
- [`attachAliases()`](https://andrisignorell.github.io/DescToolsX/reference/attach-detach-aliases.md)
  [`detachAliases()`](https://andrisignorell.github.io/DescToolsX/reference/attach-detach-aliases.md)
  : Attach and Remove Short Aliases for Selected DescToolsX Functions
- [`Agreement`](https://andrisignorell.github.io/DescToolsX/reference/Agreement.md)
  : Agreement Measures - Common Interface
- [`Association`](https://andrisignorell.github.io/DescToolsX/reference/Association.md)
  : Association Measures - Common Interface
- [`ConfidenceIntervals`](https://andrisignorell.github.io/DescToolsX/reference/ConfidenceIntervals.md)
  : Confidence Interval Interface - Common Arguments
- [`Formulas`](https://andrisignorell.github.io/DescToolsX/reference/Formulas.md)
  : Formula Interfaces - Common Arguments
- [`day.abb`](https://andrisignorell.github.io/DescToolsX/reference/constants.md)
  [`day.name`](https://andrisignorell.github.io/DescToolsX/reference/constants.md)
  : DescToolsX Constants
- [`setDescToolsXOption()`](https://andrisignorell.github.io/DescToolsX/reference/setDescToolsXOption.md)
  : Set DescToolsX Options

## Describing Data & Tables

Compact inspection, descriptive summaries, and one- and two-dimensional
tables.

- [`abstract()`](https://andrisignorell.github.io/DescToolsX/reference/abstract.md)
  [`print(`*`<Abstract>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/abstract.md)
  : Display Compact Abstract of a Data Frame

- [`desc()`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
  [`print(`*`<Desc.list>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
  [`print(`*`<Desc>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
  [`plot(`*`<Desc>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
  [`print(`*`<Desc.AllNA>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
  [`plot(`*`<Desc.AllNA>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
  [`plot(`*`<Desc.factor>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
  [`print(`*`<Desc.logical>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
  [`plot(`*`<Desc.logical>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
  [`print(`*`<Desc.numeric>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
  [`plot(`*`<Desc.numeric>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.md)
  : Describe Data

- [`desc(`*`<Date>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.Date.md)
  : Descriptive statistics for calendar date variables

- [`desc(`*`<factor>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.factor.md)
  [`desc(`*`<character>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.factor.md)
  [`print(`*`<Desc.factor>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.factor.md)
  : Describe a Factor

- [`.descNN()`](https://andrisignorell.github.io/DescToolsX/reference/Desc.nn.md)
  [`print(`*`<Desc.nn>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.nn.md)
  [`plot(`*`<Desc.nn>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Desc.nn.md)
  : Describe a Numeric-Numeric Relationship

- [`.descNQ()`](https://andrisignorell.github.io/DescToolsX/reference/desc.nq.md)
  [`print(`*`<Desc.nq>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.nq.md)
  [`plot(`*`<Desc.nq>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.nq.md)
  : Describe Relationship: Numeric x by Categorical g

- [`desc(`*`<numeric>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.numeric.md)
  : Describe a Numeric Variable

- [`.descQN()`](https://andrisignorell.github.io/DescToolsX/reference/desc.qn.md)
  [`print(`*`<Desc.qn>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.qn.md)
  : Describe Relationship: Categorical y vs Numeric x

- [`.descQQ()`](https://andrisignorell.github.io/DescToolsX/reference/desc.qq.md)
  [`print(`*`<Desc.qq>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.qq.md)
  [`plot(`*`<Desc.qq>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.qq.md)
  : Describe Relationship: Categorical x by Categorical y

- [`desc(`*`<ts>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.ts.md)
  [`print(`*`<Desc.ts>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.ts.md)
  [`plot(`*`<Desc.ts>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.ts.md)
  : Diagnostic Summary for Time Series Objects

- [`desc(`*`<table>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.table.md)
  [`desc(`*`<matrix>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.table.md)
  [`desc(`*`<array>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.table.md)
  [`print(`*`<Desc.table>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/desc.table.md)
  : Describe a Contingency Table

- [`print(`*`<Desc.Date>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/print.Desc.Date.md)
  :

  Print method for `"Desc.Date"` objects

- [`plot(`*`<Desc.Date>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/plot.Desc.Date.md)
  : Plot Method for Desc.Date Objects

- [`expFreq()`](https://andrisignorell.github.io/DescToolsX/reference/expFreq.md)
  : Expected Frequencies

- [`freq()`](https://andrisignorell.github.io/DescToolsX/reference/freq.md)
  [`print(`*`<Freq>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/freq.md)
  : Frequency Table for a Single Variable

- [`freq2D()`](https://andrisignorell.github.io/DescToolsX/reference/freq2D.md)
  : Bivariate (Two-Dimensional) Frequency Distribution

- [`percTable()`](https://andrisignorell.github.io/DescToolsX/reference/percTable.md)
  [`print(`*`<PercTable>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/percTable.md)
  : Percentage Table

- [`tOne()`](https://andrisignorell.github.io/DescToolsX/reference/tOne.md)
  [`print(`*`<TOne>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/tOne.md)
  [`` `[`( ``*`<TOne>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/tOne.md)
  : Create Table One Describing Baseline Characteristics

## Location, Dispersion & Shape

Classical, weighted, robust, and nonlinear descriptive statistics.

- [`gmean()`](https://andrisignorell.github.io/DescToolsX/reference/gmean.md)
  [`gsd()`](https://andrisignorell.github.io/DescToolsX/reference/gmean.md)
  : Geometric Mean and Standard Deviation
- [`hmean()`](https://andrisignorell.github.io/DescToolsX/reference/hmean.md)
  : Harmonic Mean and Its Confidence Interval
- [`hodgesLehmann()`](https://andrisignorell.github.io/DescToolsX/reference/hodgesLehmann.md)
  : Hodges-Lehmann Estimator of Location
- [`huberM()`](https://andrisignorell.github.io/DescToolsX/reference/huberM.md)
  : Safe (Generalized) Huber M-Estimator of Location
- [`meanX()`](https://andrisignorell.github.io/DescToolsX/reference/meanX.md)
  : (Weighted) Arithmetic Mean
- [`medianX()`](https://andrisignorell.github.io/DescToolsX/reference/medianX.md)
  : (Weighted) Median Value
- [`pooledMedian()`](https://andrisignorell.github.io/DescToolsX/reference/pooledMedian.md)
  : Pooled Median from Group-Specific Quantiles
- [`modeX()`](https://andrisignorell.github.io/DescToolsX/reference/modeX.md)
  : Mode (most Frequent Value(s))
- [`tukeyBiweight()`](https://andrisignorell.github.io/DescToolsX/reference/tukeyBiweight.md)
  : Tukey's Biweight Mean
- [`coefVar()`](https://andrisignorell.github.io/DescToolsX/reference/coefVar.md)
  [`coefVarCI()`](https://andrisignorell.github.io/DescToolsX/reference/coefVar.md)
  : Coefficient of Variation
- [`scv()`](https://andrisignorell.github.io/DescToolsX/reference/scv.md)
  [`plotFunnel()`](https://andrisignorell.github.io/DescToolsX/reference/scv.md)
  : Systematic Component of Variation
- [`iqrX()`](https://andrisignorell.github.io/DescToolsX/reference/iqrX.md)
  : The (Weighted) Interquartile Range
- [`madX()`](https://andrisignorell.github.io/DescToolsX/reference/madX.md)
  : Median Absolute Deviation
- [`meanAbsDev()`](https://andrisignorell.github.io/DescToolsX/reference/meanAbsDev.md)
  : Mean Absolute Deviation From a Center Point
- [`meanSE()`](https://andrisignorell.github.io/DescToolsX/reference/meanSE.md)
  : Standard Error of Mean
- [`rangeX()`](https://andrisignorell.github.io/DescToolsX/reference/rangeX.md)
  : (Robust) Range
- [`sdX()`](https://andrisignorell.github.io/DescToolsX/reference/varX.md)
  [`varX()`](https://andrisignorell.github.io/DescToolsX/reference/varX.md)
  : (Weighted) Variance and Standard Deviation
- [`large()`](https://andrisignorell.github.io/DescToolsX/reference/extremes.md)
  [`small()`](https://andrisignorell.github.io/DescToolsX/reference/extremes.md)
  [`highLow()`](https://andrisignorell.github.io/DescToolsX/reference/extremes.md)
  : Kth Smallest/Largest Values
- [`kurt()`](https://andrisignorell.github.io/DescToolsX/reference/kurt.md)
  : Kurtosis
- [`quantileX()`](https://andrisignorell.github.io/DescToolsX/reference/quantileX.md)
  : (Weighted) Sample Quantiles
- [`pooledQuantile()`](https://andrisignorell.github.io/DescToolsX/reference/pooledQuantile.md)
  : Pooled Quantiles from Group-Specific Quantiles
- [`skew()`](https://andrisignorell.github.io/DescToolsX/reference/skew.md)
  : Skewness

## Association & Correlation

Nominal, ordinal, and continuous association measures and supporting
tools.

- [`contCoef()`](https://andrisignorell.github.io/DescToolsX/reference/contCoef.md)
  : Pearson's Contingency Coefficient
- [`cramerV()`](https://andrisignorell.github.io/DescToolsX/reference/cramerV.md)
  : Cramer's V
- [`gkTau()`](https://andrisignorell.github.io/DescToolsX/reference/gkTau.md)
  : Goodman Kruskal's Tau
- [`gkLambda()`](https://andrisignorell.github.io/DescToolsX/reference/gkLambda.md)
  : Goodman Kruskal Lambda
- [`mutInf()`](https://andrisignorell.github.io/DescToolsX/reference/mutInf.md)
  : Mutual Information
- [`phiCoef()`](https://andrisignorell.github.io/DescToolsX/reference/phiCoef.md)
  : Phi Coefficient
- [`tschuprowT()`](https://andrisignorell.github.io/DescToolsX/reference/tschuprowT.md)
  : Tschuprow's T
- [`uncertCoef()`](https://andrisignorell.github.io/DescToolsX/reference/uncertCoef.md)
  : Uncertainty Coefficient
- [`yuleQ()`](https://andrisignorell.github.io/DescToolsX/reference/yule.md)
  [`yuleY()`](https://andrisignorell.github.io/DescToolsX/reference/yule.md)
  : Yule's Coefficients of Association (Q and Y)
- [`conDisPairs()`](https://andrisignorell.github.io/DescToolsX/reference/conDisPairs.md)
  : Concordant and Discordant Pairs
- [`kendallW()`](https://andrisignorell.github.io/DescToolsX/reference/kendallW.md)
  : Kendall's Coefficient of Concordance W
- [`ordAssocs()`](https://andrisignorell.github.io/DescToolsX/reference/ordAssocs.md)
  [`gkGamma()`](https://andrisignorell.github.io/DescToolsX/reference/ordAssocs.md)
  [`kendallTauA()`](https://andrisignorell.github.io/DescToolsX/reference/ordAssocs.md)
  [`kendallTauB()`](https://andrisignorell.github.io/DescToolsX/reference/ordAssocs.md)
  [`stuartTauC()`](https://andrisignorell.github.io/DescToolsX/reference/ordAssocs.md)
  [`somersDelta()`](https://andrisignorell.github.io/DescToolsX/reference/ordAssocs.md)
  : Ordinal Association Measures
- [`partialCor()`](https://andrisignorell.github.io/DescToolsX/reference/partialCor.md)
  : Partial Correlation Matrix
- [`polychorCor()`](https://andrisignorell.github.io/DescToolsX/reference/polychorCor.md)
  : Polychoric Correlation
- [`findCor()`](https://andrisignorell.github.io/DescToolsX/reference/findCor.md)
  : Identify Highly Correlated Variables
- [`hoeffdingD()`](https://andrisignorell.github.io/DescToolsX/reference/hoeffdingD.md)
  : Hoeffding's D Statistic
- [`keepSig()`](https://andrisignorell.github.io/DescToolsX/reference/keepSig.md)
  : Keep Only Significant Values in a Symmetric Matrix
- [`pearsonCor()`](https://andrisignorell.github.io/DescToolsX/reference/pearsonCor.md)
  : Confidence Intervals for Pearson Correlation
- [`spearmanCor()`](https://andrisignorell.github.io/DescToolsX/reference/spearmanCor.md)
  : Spearman Rank Correlation
- [`winsorCor()`](https://andrisignorell.github.io/DescToolsX/reference/winsorCor.md)
  [`percBendCor()`](https://andrisignorell.github.io/DescToolsX/reference/winsorCor.md)
  : Winsorized and Percentage Bend Correlation

## Agreement & Reliability

Agreement measures, reliability coefficients, rater data, and supporting
tools.

- [`blandAltmanData()`](https://andrisignorell.github.io/DescToolsX/reference/blandAltmanData.md)
  : Bland-Altman Agreement Data
- [`ccc()`](https://andrisignorell.github.io/DescToolsX/reference/ccc.md)
  : Lin's Concordance Correlation Coefficient
- [`print(`*`<BlandAltman>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/print.BlandAltman.md)
  : Print a Bland-Altman Analysis
- [`cohenKappa()`](https://andrisignorell.github.io/DescToolsX/reference/cohenKappa.md)
  : Cohen's Kappa and Weighted Kappa
- [`kappaM()`](https://andrisignorell.github.io/DescToolsX/reference/kappaM.md)
  : Kappa for m Raters
- [`krippAlpha()`](https://andrisignorell.github.io/DescToolsX/reference/krippAlpha.md)
  : Krippendorff's Alpha for Wide Data
- [`pabak()`](https://andrisignorell.github.io/DescToolsX/reference/pabak.md)
  : Prevalence-Adjusted and Bias-Adjusted Kappa (PABAK)
- [`percAgreement()`](https://andrisignorell.github.io/DescToolsX/reference/percAgreement.md)
  : Percent Agreement with Design-Based SE and CI
- [`randolphKappa()`](https://andrisignorell.github.io/DescToolsX/reference/randolphKappa.md)
  : Randolph's Free-Marginal Multirater Kappa
- [`cronbachAlpha()`](https://andrisignorell.github.io/DescToolsX/reference/cronbachAlpha.md)
  : Cronbach's Coefficient Alpha
- [`icc()`](https://andrisignorell.github.io/DescToolsX/reference/icc.md)
  : Intraclass Correlation Coefficient (ICC)
- [`isConfusionTable()`](https://andrisignorell.github.io/DescToolsX/reference/isConfusionTable.md)
  : Detect Whether an Object Looks Like a Confusion/Coincidence Matrix
- [`normalizeToConfusion()`](https://andrisignorell.github.io/DescToolsX/reference/normalizeToConfusion.md)
  : Normalize Input to a Contingency or Agreement Table
- [`raterFrame()`](https://andrisignorell.github.io/DescToolsX/reference/raterFrame.md)
  : Create a Data.frame for Interrater Agreement

## Effect Sizes & Binary Outcomes

Standardized effects, ANOVA effects, odds ratios, and relative risks.

- [`cohenD()`](https://andrisignorell.github.io/DescToolsX/reference/cohenD.md)
  : Cohen's and Hedges' Effect Size
- [`etaSq()`](https://andrisignorell.github.io/DescToolsX/reference/etaSq.md)
  [`aovlDetails()`](https://andrisignorell.github.io/DescToolsX/reference/etaSq.md)
  [`aovlErrorTerms()`](https://andrisignorell.github.io/DescToolsX/reference/etaSq.md)
  : Effect Size Calculations for ANOVAs
- [`glassDelta()`](https://andrisignorell.github.io/DescToolsX/reference/glassDelta.md)
  : Glass' Delta Effect Size
- [`cliffDelta()`](https://andrisignorell.github.io/DescToolsX/reference/cliffDelta.md)
  : Cliff's Delta
- [`smd()`](https://andrisignorell.github.io/DescToolsX/reference/smd.md)
  : Standardized Mean Difference
- [`cohenH()`](https://andrisignorell.github.io/DescToolsX/reference/cohenH.md)
  : Cohen's h for a 2x2 Table
- [`oddsRatio()`](https://andrisignorell.github.io/DescToolsX/reference/oddsRatio.md)
  [`print(`*`<OddsRatio>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/oddsRatio.md)
  : Compute Odds Ratios
- [`relRisk()`](https://andrisignorell.github.io/DescToolsX/reference/relRisk.md)
  : Relative Risk

## Inequality, Diversity & Concentration

Inequality curves and indices, diversity, entropy, and concentration
measures.

- [`atkinson()`](https://andrisignorell.github.io/DescToolsX/reference/atkinson.md)
  : Atkinson Index
- [`gini()`](https://andrisignorell.github.io/DescToolsX/reference/gini.md)
  : Gini Coefficient
- [`herfindahl()`](https://andrisignorell.github.io/DescToolsX/reference/herfindahl.md)
  : Herfindahl Index
- [`lc(`*`<formula>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Lc.md)
  [`lc(`*`<default>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Lc.md)
  [`predict(`*`<Lc>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/Lc.md)
  : Lorenz Curve
- [`rosenbluth()`](https://andrisignorell.github.io/DescToolsX/reference/rosenbluth.md)
  : Rosenbluth Index
- [`theil()`](https://andrisignorell.github.io/DescToolsX/reference/theil.md)
  : Theil Index
- [`divCoef()`](https://andrisignorell.github.io/DescToolsX/reference/divCoef.md)
  : Compute a diversity coefficient
- [`entropy()`](https://andrisignorell.github.io/DescToolsX/reference/entropy.md)
  : Shannon Entropy
- [`simpson()`](https://andrisignorell.github.io/DescToolsX/reference/simpson.md)
  : Simpson Diversity Indices
- [`chainedIndex()`](https://andrisignorell.github.io/DescToolsX/reference/chainedIndex.md)
  : Chained Price Index
- [`priceIndex()`](https://andrisignorell.github.io/DescToolsX/reference/priceIndex.md)
  [`quantityIndex()`](https://andrisignorell.github.io/DescToolsX/reference/priceIndex.md)
  : Price and Quantity Indices

## Classification & Model Evaluation

Classification metrics, calibration, discrimination, and
prediction-error measures.

- [`auc()`](https://andrisignorell.github.io/DescToolsX/reference/auc.md)
  : Compute Area Under the Curve
- [`confusion()`](https://andrisignorell.github.io/DescToolsX/reference/confusion.md)
  [`print(`*`<Confusion>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/confusion.md)
  [`plot(`*`<Confusion>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/confusion.md)
  [`sensitivity()`](https://andrisignorell.github.io/DescToolsX/reference/confusion.md)
  [`specificity()`](https://andrisignorell.github.io/DescToolsX/reference/confusion.md)
  : Confusion Matrix and Classification Metrics
- [`cStat()`](https://andrisignorell.github.io/DescToolsX/reference/cStat.md)
  : Concordance Statistic (C-Statistic / AUC)
- [`averagePrecision()`](https://andrisignorell.github.io/DescToolsX/reference/averagePrecision.md)
  : Average Precision Score
- [`logLoss()`](https://andrisignorell.github.io/DescToolsX/reference/logLoss.md)
  : Log Loss
- [`brierScore()`](https://andrisignorell.github.io/DescToolsX/reference/brierScore.md)
  : Brier Score
- [`mae()`](https://andrisignorell.github.io/DescToolsX/reference/mae.md)
  : Mean Absolute Error
- [`mape()`](https://andrisignorell.github.io/DescToolsX/reference/mape.md)
  : Mean Absolute Percentage Error
- [`mse()`](https://andrisignorell.github.io/DescToolsX/reference/mse.md)
  : Mean Squared Error
- [`nmae()`](https://andrisignorell.github.io/DescToolsX/reference/nmae.md)
  : Normalized Mean Absolute Error
- [`nmse()`](https://andrisignorell.github.io/DescToolsX/reference/nmse.md)
  : Normalized Mean Squared Error
- [`rmse()`](https://andrisignorell.github.io/DescToolsX/reference/rmse.md)
  : Root Mean Squared Error
- [`smape()`](https://andrisignorell.github.io/DescToolsX/reference/smape.md)
  : Symmetric Mean Absolute Percentage Error

## Transformations, Missing Data & Outliers

Binning, transformations, imputation, scaling, and outlier detection.

- [`cut(`*`<integer>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/cut.integer.md)
  : Cut an Integer Variable into Intervals
- [`cutAge()`](https://andrisignorell.github.io/DescToolsX/reference/cutAge.md)
  : Create a Factor Variable by Cutting an Age Variable
- [`cutQ()`](https://andrisignorell.github.io/DescToolsX/reference/cutQ.md)
  : Create a Factor Variable Using the Quantiles of a Continuous
  Variable
- [`boxCox()`](https://andrisignorell.github.io/DescToolsX/reference/boxCox.md)
  [`boxCoxInv()`](https://andrisignorell.github.io/DescToolsX/reference/boxCox.md)
  : Box-Cox Transformation
- [`boxCoxLambda()`](https://andrisignorell.github.io/DescToolsX/reference/boxCoxLambda.md)
  : Automatic Selection of Box-Cox Transformation Parameter
- [`logSt()`](https://andrisignorell.github.io/DescToolsX/reference/logSt.md)
  [`logStInv()`](https://andrisignorell.github.io/DescToolsX/reference/logSt.md)
  : Started Logarithmic Transformation and Its Inverse
- [`scaleX()`](https://andrisignorell.github.io/DescToolsX/reference/scaleX.md)
  : (Robust) Scaling and Centering
- [`yeoJohnson()`](https://andrisignorell.github.io/DescToolsX/reference/yeoJohnson.md)
  [`yeoJohnsonInv()`](https://andrisignorell.github.io/DescToolsX/reference/yeoJohnson.md)
  : Yeo-Johnson Transformation
- [`impute()`](https://andrisignorell.github.io/DescToolsX/reference/impute.md)
  : Impute Missing Values in a Vector
- [`imputeKnn()`](https://andrisignorell.github.io/DescToolsX/reference/imputeKnn.md)
  : K-Nearest Neighbors Imputation
- [`lof()`](https://andrisignorell.github.io/DescToolsX/reference/lof.md)
  : Local Outlier Factor
- [`outlier()`](https://andrisignorell.github.io/DescToolsX/reference/outlier.md)
  : Outlier

## Dates & Time

Date classes, calendar arithmetic, extraction, conversion, and
categorization.

- [`asYm()`](https://andrisignorell.github.io/DescToolsX/reference/asYm.md)
  [`as.Date(`*`<ym>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/asYm.md)
  [`print(`*`<ym>`*`)`](https://andrisignorell.github.io/DescToolsX/reference/asYm.md)
  : A Class for Dealing with the Yearmonth Format
- [`isDate()`](https://andrisignorell.github.io/DescToolsX/reference/date-time-predicates.md)
  [`isTime()`](https://andrisignorell.github.io/DescToolsX/reference/date-time-predicates.md)
  [`isDateTime()`](https://andrisignorell.github.io/DescToolsX/reference/date-time-predicates.md)
  [`hasVaryingTime()`](https://andrisignorell.github.io/DescToolsX/reference/date-time-predicates.md)
  : Date and Time Class Predicates
- [`addMonths()`](https://andrisignorell.github.io/DescToolsX/reference/AddMonths.md)
  : Add Months to a Date
- [`episodes()`](https://andrisignorell.github.io/DescToolsX/reference/episodes.md)
  : Merge Intervals to Episodes
- [`gapTimes()`](https://andrisignorell.github.io/DescToolsX/reference/gapTimes.md)
  : Gap Times Between Recurrent Events
- [`countWorkDays()`](https://andrisignorell.github.io/DescToolsX/reference/countWorkDays.md)
  : Count Work Days Between Two Dates
- [`year()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`month()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`week()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`day()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`` `day<-`() ``](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`weekday()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`quarter()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`today()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`now()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`hour()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`minute()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`second()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`timezone()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`yearMonth()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`yearWeek()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`isoYear()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`dayOfYear()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`diffDays360()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`lastDayOfMonth()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`daysInYear()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`daysInMonth()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`isWeekend()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  [`isLeapYear()`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md)
  : Basic Date Functions
- [`hmsToMin()`](https://andrisignorell.github.io/DescToolsX/reference/time-conversions.md)
  [`hmsToSec()`](https://andrisignorell.github.io/DescToolsX/reference/time-conversions.md)
  [`secToHms()`](https://andrisignorell.github.io/DescToolsX/reference/time-conversions.md)
  : Convert h:m:s To/From seconds
- [`generation()`](https://andrisignorell.github.io/DescToolsX/reference/generation.md)
  : Generation by Birth Year
- [`zodiac()`](https://andrisignorell.github.io/DescToolsX/reference/zodiac.md)
  : Calculate the Zodiac of a Date
