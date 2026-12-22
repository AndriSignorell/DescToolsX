# Pooled Quantiles from Group-Specific Quantiles

Estimates quantiles of a mixture distribution from group-specific
quantiles and sample sizes, assuming a piecewise uniform distribution
between consecutive quantiles and allowing for point masses at repeated
quantiles.

## Usage

``` r
pooledQuantile(n, q, p = c(0, 0.25, 0.5, 0.75, 1), probs = 0.5)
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

- probs:

  probabilities in \\\[0, 1\]\\ of the pooled quantiles.

## Value

numeric vector of the same length as `probs`.

## Details

For each group \\i\\, a distribution function \\\hat F_i\\ is
reconstructed from the reported quantiles: the probability mass
\\p\_{j+1} - p_j\\ is spread uniformly over \\\[q\_{ij}, q\_{i,j+1}\]\\,
or placed as a point mass if \\q\_{ij} = q\_{i,j+1}\\. The pooled
distribution is the mixture \$\$\hat F(x) = \sum_i \frac{n_i}{\sum_j
n_j} \hat F_i(x),\$\$ and the pooled quantile is its generalised inverse
\\\hat Q(\alpha) = \inf\\x : \hat F(x) \ge \alpha\\\\. Since \\\hat F\\
is piecewise linear between the union of all knots, the inversion is
analytical; no root finding or simulation is involved.

The first and last element of `p` must be 0 and 1, i.e. minimum and
maximum of each group are required: the model needs a bounded support.
Reports giving only median and IQR cannot be used without an additional
(hidden) assumption about the tails, which is deliberately not offered.

The result is an estimator. The actual pooled sample quantile is in
general not identifiable from the summary statistics alone. Accuracy is
best for similar groups and dense quantile grids (e.g. deciles); it may
be poor for well separated groups or heavy right tails (e.g. health care
costs), where a single extreme value stretches the interval between the
last inner quantile and the maximum.

By convention, `probs = 0` returns the smallest and `probs = 1` the
largest knot. If \\\hat F\\ is flat at level `probs` (gap between
non-overlapping groups), the lower end of the gap is returned, according
to the generalised inverse.

## See also

[`pooledMedian`](https://andrisignorell.github.io/DescToolsX/reference/pooledMedian.md)

## Examples

``` r
q <- rbind(c(0, 10, 20, 35,  90),
           c(2, 15, 30, 50, 120))
pooledQuantile(n = c(1000, 2000), q = q, probs = c(.25, .5, .75))
#> [1] 13.03030 26.66667 47.69231

# point mass at 10 (ties in the reported quantiles)
pooledQuantile(n = c(50, 80), q = rbind(c(0, 10, 10, 20, 30),
                                        c(5, 12, 18, 25, 40)))
#> [1] 15.81818
```
