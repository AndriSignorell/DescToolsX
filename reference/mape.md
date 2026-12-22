# Mean Absolute Percentage Error

Computes the mean absolute percentage error (MAPE) between predicted and
reference values.

## Usage

``` r
mape(x, ...)

# Default S3 method
mape(x, ref, na.rm = FALSE, ...)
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

a numeric scalar containing the MAPE, as a **fraction**, not a
percentage: a mean absolute relative error of six percent is returned as
`0.06`. Multiply by 100 for the percentage form. The name is
conventional; the definition below is the one implemented.

## Details

The MAPE is defined as: \$\$ \frac{1}{n} \sum \left\| \frac{ref -
x}{ref} \right\| \$\$

Note that values where `ref = 0` lead to division by zero and result in
`NA`.

## See also

Other model.metrics:
[`auc()`](https://andrisignorell.github.io/DescToolsX/reference/auc.md),
[`averagePrecision()`](https://andrisignorell.github.io/DescToolsX/reference/averagePrecision.md),
[`brierScore()`](https://andrisignorell.github.io/DescToolsX/reference/brierScore.md),
[`logLoss()`](https://andrisignorell.github.io/DescToolsX/reference/logLoss.md),
[`mae()`](https://andrisignorell.github.io/DescToolsX/reference/mae.md),
[`mse()`](https://andrisignorell.github.io/DescToolsX/reference/mse.md),
[`nmae()`](https://andrisignorell.github.io/DescToolsX/reference/nmae.md),
[`nmse()`](https://andrisignorell.github.io/DescToolsX/reference/nmse.md),
[`rmse()`](https://andrisignorell.github.io/DescToolsX/reference/rmse.md),
[`smape()`](https://andrisignorell.github.io/DescToolsX/reference/smape.md)

## Examples

``` r
x <- c(2.5, 3.0, 2.8)
ref <- c(3.0, 2.5, 3.0)

mape(x, ref)
#> [1] 0.1444444

```
