# Symmetric Mean Absolute Percentage Error

Computes the symmetric mean absolute percentage error (SMAPE) between
predicted and reference values.

## Usage

``` r
smape(x, ...)

# Default S3 method
smape(x, ref, na.rm = FALSE, ...)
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

  logical; whether to remove missing and undefined terms.

## Value

a numeric scalar containing the SMAPE

## Details

The SMAPE is defined as: \$\$ \frac{1}{n} \sum \frac{2 \|ref -
x\|}{\|x\| + \|ref\|} \$\$

Values are bounded between 0 and 2. Note that this is a ratio, not a
percentage: the factor 100 of the original definition is not applied,
which is the form for which the bound of 2 holds.

A term is undefined when `x` and `ref` are both zero, and is set to
`NA`. With the default `na.rm = FALSE` a single such pair therefore
makes the whole result `NA`; with `na.rm = TRUE` those terms are dropped
along with genuinely missing ones, so the mean is taken over fewer than
`length(x)` terms.

## See also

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
[`rmse()`](https://andrisignorell.github.io/DescToolsX/reference/rmse.md)

## Examples

``` r
x <- c(2.5, 3.0, 2.8)
ref <- c(3.0, 2.5, 3.0)

smape(x, ref)
#> [1] 0.1442006

```
