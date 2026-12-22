# Pooled Median from Group-Specific Quantiles

Convenience wrapper for
[`pooledQuantile`](https://andrisignorell.github.io/DescToolsX/reference/pooledQuantile.md)
with `probs = 0.5`.

## Usage

``` r
pooledMedian(n, q, p = c(0, 0.25, 0.5, 0.75, 1))
```

## Arguments

- n:

  numeric vector of positive sample sizes, one per group.

- q:

  numeric matrix with one row per group and one column per element of
  `p`; each row non-decreasing. A vector is taken as a single group.

- p:

  strictly increasing probabilities of the columns of `q`, starting at 0
  and ending at 1. Default: minimum, quartiles, maximum.

## Value

numeric scalar, the estimated pooled median.

## Examples

``` r
pooledMedian(n = c(1000, 2000),
             q = rbind(c(0, 10, 20, 35,  90),
                       c(2, 15, 30, 50, 120)))
#> [1] 26.66667
```
