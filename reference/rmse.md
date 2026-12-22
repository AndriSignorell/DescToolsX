# Root Mean Squared Error

Computes the root mean squared error (RMSE) between predicted and
reference values.

## Usage

``` r
rmse(x, ...)

# Default S3 method
rmse(x, ref, na.rm = FALSE, ...)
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

a numeric scalar containing the RMSE

## Details

The RMSE is defined as: \$\$ \sqrt{\frac{1}{n} \sum (ref - x)^2} \$\$

## See also

[`mse()`](https://andrisignorell.github.io/DescToolsX/reference/mse.md),
[`mae()`](https://andrisignorell.github.io/DescToolsX/reference/mae.md)

Other model.metrics:
[`auc()`](https://andrisignorell.github.io/DescToolsX/reference/auc.md),
[`averagePrecision()`](https://andrisignorell.github.io/DescToolsX/reference/averagePrecision.md),
[`brierScore()`](https://andrisignorell.github.io/DescToolsX/reference/brierScore.md),
[`logLoss()`](https://andrisignorell.github.io/DescToolsX/reference/logLoss.md),
[`mae()`](https://andrisignorell.github.io/DescToolsX/reference/mae.md),
[`mape()`](https://andrisignorell.github.io/DescToolsX/reference/mape.md),
[`mse()`](https://andrisignorell.github.io/DescToolsX/reference/mse.md),
[`nmae()`](https://andrisignorell.github.io/DescToolsX/reference/nmae.md),
[`nmse()`](https://andrisignorell.github.io/DescToolsX/reference/nmse.md),
[`smape()`](https://andrisignorell.github.io/DescToolsX/reference/smape.md)

## Examples

``` r
x <- c(2.5, 3.0, 2.8)
ref <- c(3.0, 2.5, 3.0)

rmse(x, ref)
#> [1] 0.4242641
```
