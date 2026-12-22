# Standardized Mean Difference

The standardized mean difference (SMD) between groups, for numeric and
categorical variables, optionally weighted. It is the common measure for
the balance of covariates, e.g. after propensity score matching or
weighting.

## Usage

``` r
smd(x, groups, weights = NULL, na.rm = FALSE)
```

## Arguments

- x:

  a vector or factor, or a data frame of such.

- groups:

  vector or factor defining the groups, as long as `x`.

- weights:

  optional numeric vector of non-negative weights, e.g. inverse
  probabilities of treatment. Only the proportions within a group
  matter.

- na.rm:

  logical. Should missing values be removed, separately for each
  variable? Defaults to `FALSE`, in which case a missing value gives
  `NA`.

## Value

a numeric value; for a data frame a named vector with one value per
variable. If there is a difference but no variation within the groups,
the result is infinite.

## Details

For a **numeric** variable \$\$d = \frac{\bar{x}\_2 -
\bar{x}\_1}{\sqrt{(s_1^2 + s_2^2)/2}}\$\$ where 1 is the first level of
`groups`, taken as the reference. Other than in
[`cohenD()`](https://andrisignorell.github.io/DescToolsX/reference/cohenD.md)
the variances are averaged without regard to the group sizes, so that
the result does not depend on how many controls there are.

For a **dichotomous** variable (numeric, logical or factor) the mean is
the proportion \\p\\ of the higher value, or of the second level, and
the variance \\p(1-p)\\.

For a **categorical** variable with more than two levels the SMD is the
Mahalanobis distance between the vectors of proportions (Yang and
Dalton, 2012). It has no sign. The order of ordered factors is not
considered.

With more than two groups the largest absolute value of all pairwise
comparisons is returned.

An absolute value below 0.1 is usually considered as balanced (Austin,
2009). In contrast to a p-value the SMD does not depend on the sample
size, which makes it suitable for comparing the balance before and after
matching.

## References

Austin, P. C. (2009) Balance diagnostics for comparing the distribution
of baseline covariates between treatment groups in propensity-score
matched samples. *Statistics in Medicine*, 28(25), 3083-3107.

Austin, P. C., Stuart, E. A. (2015) Moving towards best practice when
using inverse probability of treatment weighting (IPTW) using the
propensity score. *Statistics in Medicine*, 34(28), 3661-3679.

Yang, D., Dalton, J. E. (2012) A unified approach to measuring the
effect size between two groups using SAS. *SAS Global Forum 2012*, Paper
335.

## See also

[`cohenD()`](https://andrisignorell.github.io/DescToolsX/reference/cohenD.md),
[`tOne()`](https://andrisignorell.github.io/DescToolsX/reference/tOne.md)
with the argument `smd`

Other effect.size:
[`cliffDelta()`](https://andrisignorell.github.io/DescToolsX/reference/cliffDelta.md),
[`cohenD()`](https://andrisignorell.github.io/DescToolsX/reference/cohenD.md),
[`cohenH()`](https://andrisignorell.github.io/DescToolsX/reference/cohenH.md),
[`etaSq()`](https://andrisignorell.github.io/DescToolsX/reference/etaSq.md),
[`glassDelta()`](https://andrisignorell.github.io/DescToolsX/reference/glassDelta.md),
[`oddsRatio()`](https://andrisignorell.github.io/DescToolsX/reference/oddsRatio.md),
[`relRisk()`](https://andrisignorell.github.io/DescToolsX/reference/relRisk.md)

## Examples

``` r
smd(mtcars$mpg, mtcars$am)
#> [1] 1.411046

# the variables of a data frame
smd(mtcars[, c("mpg", "hp", "vs")], mtcars$am)
#>        mpg         hp         vs 
#>  1.4110460 -0.4732373  0.3466579 

# a factor with several levels
smd(factor(mtcars$cyl), mtcars$am)
#> [1] 1.250576

# balance achieved by inverse probability weighting
p <- fitted(glm(am ~ hp, mtcars, family = binomial))
w <- ifelse(mtcars$am == 1, 1 / p, 1 / (1 - p))
smd(mtcars$hp, mtcars$am)
#> [1] -0.4732373
smd(mtcars$hp, mtcars$am, weights = w)
#> [1] 0.2787473
```
