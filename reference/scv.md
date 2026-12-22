# Systematic Component of Variation

`scv()` measures how much the rates of an event, e.g. of an operation,
vary between regions beyond chance. `plotFunnel()` shows which regions
stand out.

## Usage

``` r
scv(x, expected, output = c("default", "extended"), na.rm = FALSE)

plotFunnel(
  x,
  expected,
  main = NULL,
  xlab = "expected",
  ylab = "observed / expected",
  xlim = NULL,
  ylim = NULL,
  conf.level = c(0.95, 0.998),
  col = "grey40",
  colOut = "red3",
  pch = 16,
  cex = 1,
  grid = .useTheme,
  box = .useTheme,
  labels = NULL,
  na.rm = FALSE,
  stamp = .useTheme,
  ...
)
```

## Arguments

- x:

  observed number of events per region, non-negative integers. Can be
  named, for the labels of the funnel plot.

- expected:

  expected number of events per region, positive numbers.

- output:

  one of `"default"`, for the SCV only, or `"extended"`.

- na.rm:

  logical. Should regions with missing values be removed? Defaults to
  `FALSE`, in which case a missing value gives `NA`.

- main, xlab, ylab:

  main title and axis labels.

- xlim, ylim:

  axis limits.

- conf.level:

  numeric vector, one or two probabilities for the control limits. The
  default shows 95% and 99.8%.

- col, pch, cex:

  color, symbol and size of the points within the limits.

- colOut:

  color of the points outside of the widest limits.

- grid, box:

  background grid and plot box, see
  [`pharos::plotXY()`](https://andrisignorell.github.io/pharos/reference/plotXY.html).

- labels:

  labels for the points outside of the widest limits. By default the
  names of `x`. `FALSE` suppresses them.

- stamp:

  corner stamp, see
  [`pharos::stamp()`](https://andrisignorell.github.io/pharos/reference/stamp.html).

- ...:

  further graphical parameters.

## Value

`scv()` returns a numeric value. With `output = "extended"` it is a
named vector with the elements:

- `scv`:

  systematic component of variation.

- `eq`:

  extremal quotient, the largest ratio divided by the smallest.

- `eq90`:

  the same for the 95% and the 5% quantile of the ratios.

- `cv`:

  coefficient of variation of the ratios, weighted by `expected`.

- `statistic`, `parameter`, `p.value`:

  chi-square test for equal rates, its degrees of freedom and p-value.
  The common ratio is estimated, hence the degrees of freedom are the
  number of regions minus one.

`plotFunnel()` invisibly returns a data frame with the columns `x`,
`expected`, `ratio`, the limits `lci` and `uci` of the widest interval
and `out`, whether the region is outside of them.

## Details

Let \\O_i\\ be the observed and \\E_i\\ the expected number of events in
region \\i\\. The expected number is usually obtained by indirect
standardization, i.e. by applying the age and sex specific rates of the
whole country to the population of the region. The systematic component
of variation (McPherson et al., 1982) is the variance of the ratios
\\O_i/E_i\\, reduced by the part that is due to the Poisson variation of
the counts, and multiplied by 100: \$\$SCV = \frac{100}{k}\left\[\sum_i
\frac{(O_i - E_i)^2}{E_i^2} - \sum_i \frac{1}{E_i}\right\]\$\$ A value
around 0 or below says that the regions do not differ more than expected
by chance. Values above 5 are often considered as high, above 10 as very
high (Appleby et al., 2011). Regions with a very small \\E_i\\ have a
large influence and should be merged beforehand.

The **funnel plot** (Spiegelhalter, 2005) displays \\O_i/E_i\\ against
\\E_i\\, together with the limits within which a ratio of 1 would lie
with at least the probabilities `conf.level`. The limits are exact: a
region is outside, if the Poisson probability of its count or a more
extreme one is below `(1 - conf.level)/2`. With few expected events the
actual probability of being inside is hence larger than `conf.level`.
The limits allow for chance only. If many regions fall outside, the
general variation is larger than that, and a single region outside is
not remarkable.

## References

Appleby, J., Raleigh, V., Frosini, F., Bevan, G., Gao, H., Lyscom, T.
(2011) *Variations in Health Care: The Good, the Bad and the
Inexplicable*. The King's Fund, London.

McPherson, K., Wennberg, J. E., Hovind, O. B., Clifford, P. (1982)
Small-area variations in the use of common surgical procedures. *New
England Journal of Medicine*, 307(21), 1310-1314.

Spiegelhalter, D. J. (2005) Funnel plots for comparing institutional
performance. *Statistics in Medicine*, 24(8), 1185-1202.

## See also

[`lumen::poissonCI()`](https://andrisignorell.github.io/lumen/reference/poissonCI.html)
for the interval of a single ratio,
[`lumen::stdRateCI()`](https://andrisignorell.github.io/lumen/reference/stdRateCI.html),
[`coefVar()`](https://andrisignorell.github.io/DescToolsX/reference/coefVar.md)

Other dispersion:
[`coefVar()`](https://andrisignorell.github.io/DescToolsX/reference/coefVar.md),
[`iqrX()`](https://andrisignorell.github.io/DescToolsX/reference/iqrX.md),
[`madX()`](https://andrisignorell.github.io/DescToolsX/reference/madX.md),
[`meanAbsDev()`](https://andrisignorell.github.io/DescToolsX/reference/meanAbsDev.md),
[`meanSE()`](https://andrisignorell.github.io/DescToolsX/reference/meanSE.md),
[`rangeX()`](https://andrisignorell.github.io/DescToolsX/reference/rangeX.md),
[`varX()`](https://andrisignorell.github.io/DescToolsX/reference/varX.md)

## Examples

``` r
set.seed(5)
expected <- c(A = 12, B = 25, C = 38, D = 60, E = 85, F = 120, G = 210)
x <- setNames(rpois(7, expected * c(1, 1.1, 0.5, 1.4, 1, 0.9, 1)),
              names(expected))

scv(x, expected)
#> [1] 8.037742
scv(x, expected, output = "extended")
#>          scv           eq         eq90           cv    statistic    parameter 
#> 8.037742e+00 3.300000e+00 2.509565e+00 2.680091e-01 3.850027e+01 6.000000e+00 
#>      p.value 
#> 8.967196e-07 

plotFunnel(x, expected)

```
