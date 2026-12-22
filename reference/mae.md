# Mean Absolute Error

Computes the mean absolute error (MAE) between predicted and reference
values.

## Usage

``` r
mae(x, ...)

# Default S3 method
mae(x, ref, na.rm = FALSE, ...)
```

## Arguments

- x:

  a numeric vector of predicted values. Methods for fitted models are
  provided by the package alloy.

- ...:

  additional arguments passed to methods.

- ref:

  numeric vector of reference (true) values.

- na.rm:

  logical; whether to remove missing values.

## Value

a numeric scalar containing the MAE

## Details

The mean absolute error is defined as: \$\$ \frac{1}{n} \sum \|ref - x\|
\$\$

## See also

[`mean()`](https://rdrr.io/r/base/mean.html),
[`abs()`](https://rdrr.io/r/base/MathFun.html)

Other model.metrics:
[`auc()`](https://andrisignorell.github.io/DescToolsX/reference/auc.md),
[`averagePrecision()`](https://andrisignorell.github.io/DescToolsX/reference/averagePrecision.md),
[`brierScore()`](https://andrisignorell.github.io/DescToolsX/reference/brierScore.md),
[`logLoss()`](https://andrisignorell.github.io/DescToolsX/reference/logLoss.md),
[`mape()`](https://andrisignorell.github.io/DescToolsX/reference/mape.md),
[`mse()`](https://andrisignorell.github.io/DescToolsX/reference/mse.md),
[`nmae()`](https://andrisignorell.github.io/DescToolsX/reference/nmae.md),
[`nmse()`](https://andrisignorell.github.io/DescToolsX/reference/nmse.md),
[`rmse()`](https://andrisignorell.github.io/DescToolsX/reference/rmse.md),
[`smape()`](https://andrisignorell.github.io/DescToolsX/reference/smape.md)

## Examples

``` r
x <- c(2.5, 3.0, 2.8)
ref <- c(3.0, 2.5, 3.0)

mae(x, ref)
#> [1] 0.4
```
