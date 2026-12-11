# Confusion Matrix and Classification Metrics

Computes confusion matrices and a wide range of performance metrics for
predicted vs. observed labels.

## Usage

``` r
confusion(x, ...)

# S3 method for class 'table'
confusion(x, pos = NULL, conf.level = 0.95, ...)

# Default S3 method
confusion(x, ref, pos = NULL, na.rm = FALSE, ...)

# S3 method for class 'matrix'
confusion(x, pos = NULL, ...)

# S3 method for class 'Confusion'
print(x, digits = max(3L, getOption("digits") - 3L), ...)

# S3 method for class 'Confusion'
plot(x, main = "Confusion Matrix", ...)

sensitivity(x, ...)

specificity(x, ...)
```

## Arguments

- x:

  object containing predictions; one of:

  - a factor or character vector of predicted classes

  - a confusion matrix (`table` or `matrix`) with **predictions in the
    rows and references in the columns**

- ...:

  further arguments passed to specific methods.

- pos:

  optional character specifying the positive class (binary
  classification only). If `NULL`, the second level is used and a
  message is issued.

- conf.level:

  confidence level for the intervals of the accuracy and of the
  class-wise statistics; defaults to 0.95.

- ref:

  optional reference (true labels). Required for the default method.

- na.rm:

  logical; if `TRUE`, pairs with a missing prediction or reference are
  removed before computation. With the default `FALSE` such pairs make
  all statistics `NA`; the table of the complete pairs is still
  returned.

- digits:

  integer; number of decimal places for printing.

- main:

  character string specifying the plot title.

## Value

`confusion()` returns an object of class `"Confusion"` containing:

- `table`:

  confusion matrix.

- `pos`:

  positive class (binary only, else `NULL`).

- `diag`:

  number of correct predictions.

- `n`:

  total number of observations.

- `acc`, `accLci`, `accUci`:

  accuracy and CI.

- `conf.level`:

  confidence level used for the accuracy CI.

- `nir`:

  no-information rate.

- `accPValue`:

  p-value for accuracy greater than the no-information rate.

- `kappa`:

  Cohen's kappa.

- `mcnemarPValue`:

  McNemar test p-value.

- `byclass`:

  matrix of class-wise metrics.

- `byclassCI`:

  array of their confidence bounds, with the dimensions metric, bound
  (`"lci"`, `"uci"`) and class.

`sensitivity()` and `specificity()` return a named numeric vector
containing the sensitivity or specificity, respectively, for each
reported class.

## Details

This is a generic function with methods for vectors and tables. Methods
for fitted models are provided by the package alloy.

`sensitivity()` and `specificity()` are convenience extractors for the
sensitivity and specificity values computed by `confusion()`.

The orientation of the table matters: rows are read as predictions and
columns as references, so the no-information rate is taken from the
column margin. `confusion.default()` builds the table accordingly.

**Overall statistics:**

- Accuracy with confidence interval

- No Information Rate (NIR) and p-value (Accuracy \> NIR)

- Cohen's Kappa

- McNemar test p-value

**Class-wise statistics** (computed one-vs-all for multiclass):

- Sensitivity (Recall)

- Specificity

- Positive Predictive Value (Precision)

- Negative Predictive Value

- Prevalence

- Detection Rate and Detection Prevalence

- Balanced Accuracy

- F-value (harmonic mean of Precision and Recall)

- Matthews Correlation Coefficient (MCC)

- Positive and negative likelihood ratio

The proportions are given with the Wilson interval of
[`lumen::binomCI()`](https://andrisignorell.github.io/lumen/reference/binomCI.html),
the likelihood ratios with the Koopman interval of
[`lumen::binomRatioCI()`](https://andrisignorell.github.io/lumen/reference/binomRatioCI.html).
There is no interval for balanced accuracy, F-value and MCC. Note that
predictive values, prevalence and detection rates refer to the share of
positives in the data at hand. If this was set by the design, as in a
case-control study, neither they nor their intervals apply to the
population.

## Examples

``` r
# vectors
pred <- factor(c("A", "B", "A", "A", "B"))
ref  <- factor(c("A", "A", "A", "B", "B"))
confusion(pred, ref)
#> 'pos' not specified, using 'B' as positive class
#> 
#> Confusion Matrix and Statistics
#> 
#>           Reference
#> Prediction B A
#>          B 1 1
#>          A 1 2
#> 
#>                 Total n : 5
#>                Accuracy : 0.6000
#>                 95% CI : (0.2307, 0.8824)
#>     No Information Rate : 0.6000
#>     P-Value [Acc > NIR] : 0.683
#>                   Kappa : 0.1667
#>  McNemar's Test P-Value : 1
#> 
#>             Sensitivity : 0.5000  (0.0945, 0.9055)
#>             Specificity : 0.6667  (0.2077, 0.9385)
#>          Pos Pred Value : 0.5000  (0.0945, 0.9055)
#>          Neg Pred Value : 0.6667  (0.2077, 0.9385)
#>              Prevalence : 0.4000  (0.1176, 0.7693)
#>          Detection Rate : 0.2000  (0.0362, 0.6245)
#>    Detection Prevalence : 0.4000  (0.1176, 0.7693)
#>       Balanced Accuracy : 0.5833
#>                 F-Value : 0.5000
#>     Matthews Cor.-Coef. : 0.1667
#>    Pos Likelihood Ratio : 1.5000  (0.2056, 10.1857)
#>    Neg Likelihood Ratio : 0.7500  (0.1295, 3.2159)
#> 
#>        'Positive' Class : B
#> 

# table
confusion(table(pred, ref))
#> 'pos' not specified, using 'B' as positive class
#> 
#> Confusion Matrix and Statistics
#> 
#>     ref
#> pred B A
#>    B 1 1
#>    A 1 2
#> 
#>                 Total n : 5
#>                Accuracy : 0.6000
#>                 95% CI : (0.2307, 0.8824)
#>     No Information Rate : 0.6000
#>     P-Value [Acc > NIR] : 0.683
#>                   Kappa : 0.1667
#>  McNemar's Test P-Value : 1
#> 
#>             Sensitivity : 0.5000  (0.0945, 0.9055)
#>             Specificity : 0.6667  (0.2077, 0.9385)
#>          Pos Pred Value : 0.5000  (0.0945, 0.9055)
#>          Neg Pred Value : 0.6667  (0.2077, 0.9385)
#>              Prevalence : 0.4000  (0.1176, 0.7693)
#>          Detection Rate : 0.2000  (0.0362, 0.6245)
#>    Detection Prevalence : 0.4000  (0.1176, 0.7693)
#>       Balanced Accuracy : 0.5833
#>                 F-Value : 0.5000
#>     Matthews Cor.-Coef. : 0.1667
#>    Pos Likelihood Ratio : 1.5000  (0.2056, 10.1857)
#>    Neg Likelihood Ratio : 0.7500  (0.1295, 3.2159)
#> 
#>        'Positive' Class : B
#> 
```
