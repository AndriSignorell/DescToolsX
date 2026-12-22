# Atkinson Index

Computes the Atkinson inequality index.

## Usage

``` r
atkinson(x, weights = NULL, epsilon = 0.5, tol = 0.00000001, na.rm = FALSE)
```

## Arguments

- x:

  numeric vector of non-negative values, such as incomes.

- weights:

  optional frequency weights; either a single non-negative whole number
  or a vector having the same length as `x`.

- epsilon:

  single non-negative numeric value specifying the inequality aversion
  parameter.

- tol:

  single non-negative numeric value specifying the tolerance for
  treating `epsilon` as equal to one.

- na.rm:

  logical; whether missing values in `x` are removed.

## Value

a numeric value in the interval `[0, 1]`, or `NA_real_` if the index is
undefined

## Details

With frequency weights \\n_i\\, the weighted arithmetic mean is

\$\$ \bar{x}\_n = \frac{\sum_i n_i x_i}{\sum_i n_i}. \$\$

For \\\varepsilon \ne 1\\, the Atkinson index is

\$\$ A(\varepsilon) = 1 - \frac{ \left( \frac{\sum_i n_i
x_i^{1-\varepsilon}} {\sum_i n_i} \right)^{1/(1-\varepsilon)}
}{\bar{x}\_n}. \$\$

For \\\varepsilon = 1\\,

\$\$ A(1) = 1 - \frac{ \exp\left( \frac{\sum_i n_i \log(x_i)} {\sum_i
n_i} \right) }{\bar{x}\_n}. \$\$

The calculation uses normalized frequency weights and logarithmic power
means. It therefore does not construct the potentially very large vector
that would result from `rep(x, weights)`.

Observations with zero frequency are ignored. If all frequencies are
zero or no observations remain after removing missing values, `NA_real_`
is returned.

If all values are zero, the index is defined as zero. If at least one
value is zero and `epsilon >= 1`, the equally distributed equivalent
value is zero and the index is one.

Negative values, non-finite values, and missing values when
`na.rm = FALSE` produce `NA_real_`. A negative `epsilon` also produces
`NA_real_`.

## References

Atkinson, A. B. (1970). On the measurement of inequality. *Journal of
Economic Theory*, 2(3), 244–263.

## See also

Other inequality:
[`divCoef()`](https://andrisignorell.github.io/DescToolsX/reference/divCoef.md),
[`gini()`](https://andrisignorell.github.io/DescToolsX/reference/gini.md),
[`lc()`](https://andrisignorell.github.io/DescToolsX/reference/Lc.md),
[`rosenbluth()`](https://andrisignorell.github.io/DescToolsX/reference/rosenbluth.md),
[`theil()`](https://andrisignorell.github.io/DescToolsX/reference/theil.md)

## Examples

``` r
x <- c(541, 1463, 2445, 3438, 4437,
       5401, 6392, 8304, 11904, 22261)

atkinson(x)
#> [1] 0.1796591
atkinson(x, epsilon = 1)
#> [1] 0.3518251
atkinson(x, epsilon = 2)
#> [1] 0.6290111

# frequency weights
atkinson(c(10, 20, 30), weights = c(3, 1, 1))
#> [1] 0.05558586

# zero incomes
atkinson(c(0, 10, 20), epsilon = 1)
#> [1] 1
```
