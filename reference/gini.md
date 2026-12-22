# Gini Coefficient

Computes the Gini coefficient, a widely used measure of inequality,
optionally with bootstrap confidence intervals.

## Usage

``` r
gini(
  x,
  conf.level = NA,
  sides = c("two.sided", "left", "right"),
  unbiased = TRUE,
  weights = NULL,
  na.rm = FALSE,
  ...,
  weightType = c("frequency", "sampling")
)
```

## Arguments

- x:

  numeric vector of non-negative values.

- conf.level:

  confidence level of the interval. If set to `NA` (the default), only
  the point estimate is returned.

- sides:

  character string specifying the sidedness of the confidence interval
  (one of `"two.sided"` (default), `"left"` or `"right"`). See
  [`ConfidenceIntervals()`](https://andrisignorell.github.io/DescToolsX/reference/ConfidenceIntervals.md).

- unbiased:

  logical; whether to apply the small-sample bias correction factor
  \\n/(n-1)\\, with \\n\\ the sum of the frequency weights, or the
  effective sample size \\(\sum w)^2/\sum w^2\\ for sampling weights.
  For unweighted data this is the usual \\1/(1 - \sum w_i^2)\\.

- weights:

  optional non-negative numeric vector with the same length as `x`.

- na.rm:

  logical; whether to remove missing values before computation. Defaults
  to `FALSE`, in which case a missing value gives `NA`.

- ...:

  additional arguments passed to the bootstrap procedure:

  `type`

  :   confidence interval type, see Details

  `R`

  :   number of bootstrap replications (default 999)

  `parallel`

  :   parallelization mode (`"no"`, `"multicore"`, or `"snow"`)

  `ncpus`

  :   number of CPUs

- weightType:

  the meaning of the weights, one of `"frequency"` (default) or
  `"sampling"`. Without weights it is irrelevant. Frequencies must be
  whole numbers, unless `unbiased = FALSE`; the interval is then of type
  `"perc"` by default, and `"bca"` is not available.

## Value

if `conf.level = NA`, a numeric scalar. Otherwise a named numeric vector
with elements:

- `est`:

  point estimate of the Gini coefficient.

- `lci`:

  lower confidence interval bound.

- `uci`:

  upper confidence interval bound.

## Details

The Gini coefficient ranges from 0 (perfect equality) to 1 (maximal
inequality). For finite samples, the uncorrected estimator is biased;
setting `unbiased = TRUE` applies a standard correction factor.

Weights are interpreted as frequency weights by default: a weight of 3
stands for three observations of the same value, and estimate and
interval are those of the expanded data. With `weightType = "sampling"`
they are sampling weights, as in an extrapolation: the observation
represents three units of the population. Then only the proportions of
the weights matter. For the interval the observations are resampled
together with their weights, and the sample size in the bias correction
is Kish's effective one. Taking sampling weights for frequencies yields
far too narrow intervals.

Confidence intervals are obtained via bootstrap resampling using the
boot package. The default interval type is bias-corrected and
accelerated ("bca"), or the percentile interval ("perc") if there are
more observations than replicates.

The implementation uses a numerically stable formulation based on the
Lorenz curve:

\$\$ G = \frac{1}{\mu} \sum_i w_i x_i (2F_i - 1) \$\$

where \\F_i\\ are midpoints of cumulative weights and \\\mu\\ is the
weighted mean.

`sides` names the side on which the finite bound lies: `"left"` yields
an interval bounded below, `"right"` one bounded above. The coefficient
is bounded, so the open side is reported at the range boundary (0 or 1)
rather than as \\\pm\infty\\ (design_rules.md 4.1).

## Random number generation

A confidence level triggers a bootstrap and therefore advances R's
global random number generator. Call
[`base::set.seed()`](https://rdrr.io/r/base/Random.html) beforehand for
reproducible intervals.

## See also

Other inequality:
[`atkinson()`](https://andrisignorell.github.io/DescToolsX/reference/atkinson.md),
[`divCoef()`](https://andrisignorell.github.io/DescToolsX/reference/divCoef.md),
[`lc()`](https://andrisignorell.github.io/DescToolsX/reference/Lc.md),
[`rosenbluth()`](https://andrisignorell.github.io/DescToolsX/reference/rosenbluth.md),
[`theil()`](https://andrisignorell.github.io/DescToolsX/reference/theil.md)

## Examples

``` r
x <- c(10, 20, 30, 40)
gini(x)
#> [1] 0.3333333

# weighted example
gini(c(10, 0), weights = c(2, 3))
#> [1] 0.75

# with confidence interval
gini(x, conf.level = 0.95, R = 499)
#>       est       lci       uci 
#> 0.3333333 0.1111111 0.4285714 
```
