# Describe Data

Produce summaries of various types of variables. Descriptive statistics
and plots are chosen automatically depending on the class of `x`. The
intention is to provide a fast but rich summary with minimal typing.

Compute descriptive statistics for a dichotomous variable. The plot
method displays absolute and relative frequencies in horizontal bar
plots.

## Usage

``` r
desc(x, ...)

# S3 method for class 'list'
desc(x, ...)

# S3 method for class 'Desc.list'
print(x, ...)

# S3 method for class 'data.frame'
desc(x, ...)

# S3 method for class 'Desc'
print(x, ...)

# S3 method for class 'Desc'
plot(x, ...)

# S3 method for class 'Desc.AllNA'
print(x, ...)

# S3 method for class 'Desc.AllNA'
plot(x, ...)

# S3 method for class 'Desc.factor'
plot(x, ...)

# S3 method for class 'formula'
desc(
  formula,
  data,
  subset,
  na.action = na.pass,
  main = NULL,
  output = NULL,
  plotit = NULL,
  ...
)

# S3 method for class 'logical'
desc(
  x,
  order = "level",
  conf.level = 0.95,
  includeX = TRUE,
  main = NULL,
  output = NULL,
  plotit = NULL,
  digits = NULL,
  ...
)

# S3 method for class 'Desc.logical'
print(x, digits = NULL, ...)

# S3 method for class 'Desc.logical'
plot(x, ...)

# S3 method for class 'Desc.numeric'
print(x, digits = NULL, ...)

# S3 method for class 'Desc.numeric'
plot(x, main = x$meta$main, ...)
```

## Arguments

- x:

  a dichotomous numeric, integer, factor, character, or logical vector.

- ...:

  further arguments passed to methods.

- formula:

  formula describing the design, see section **Supported forms**. Which
  forms a function accepts is documented on its own help page.

- data:

  optional matrix or data frame (or similar; see
  [`stats::model.frame()`](https://rdrr.io/r/stats/model.frame.html))
  containing the variables in the formula. A matrix is converted to a
  data frame. If omitted or `NULL`, variables are taken from
  `environment(formula)`.

- subset:

  optional expression specifying a subset of observations to be used in
  the analysis. It is evaluated in `data` first, then in
  `environment(formula)`, and applied before missing values are handled.

- na.action:

  function specifying how missing values are handled, passed to
  [`bedrock::resolveFormula()`](https://andrisignorell.github.io/pharos/reference/resolveFormula.html).
  The resolver's default
  [`stats::na.pass()`](https://rdrr.io/r/stats/na.fail.html) keeps
  incomplete cases in the model frame, so the function itself can count
  and report them (as `desc()` does) before removing them.
  [`stats::na.omit()`](https://rdrr.io/r/stats/na.fail.html) drops them
  beforehand.

- main:

  character string, `NULL`, or `NA`, defining the main title. By default
  (`main = NULL`) the title will be composed as: (\<class(es)\>). If
  `NA`, no title is printed.

- output:

  character string controlling the amount of printed output, one of
  `"default"`, `"reduced"` or `"extended"`. `NULL` (default) uses the
  option `output` (see
  [`setDescToolsXOption()`](https://andrisignorell.github.io/DescToolsX/reference/setDescToolsXOption.md)),
  and `"default"` if that is not set. Everything is computed in any
  case, so the level can also be chosen when printing:
  `print(x, output = "extended")`. The levels differ for dates, tables
  and the variable pairs numeric ~ numeric, categorical ~ numeric and
  categorical ~ categorical; the other descriptions accept the argument
  but have a single level.

- plotit:

  logical. Should a plot be created? The plot type depends on the
  classes of the variables. Default can be defined by the option
  `plotit`, if it does not exist then it's set to `FALSE`.

- order:

  order of the levels.

- conf.level:

  confidence level of the interval (default 0.95). If set to `NA`, no
  confidence interval is calculated.

- includeX:

  logical; if `TRUE`, the original vector is retained in the result.

- digits:

  number of digits used to format relative frequencies; the default can
  be set with `setDescToolsXOption(digits = x)`.

## Value

an object of class `"Desc"` with a subclass determined by the input,
such as `"Desc.numeric"` or `"Desc.qn"`

an object of class `c("Desc.logical", "Desc")` with components:

- `afrq`:

  absolute frequencies.

- `rfrq`:

  matrix of binomial estimates with columns:

  `est`

  :   point estimate of the binomial proportion.

  `lci`

  :   lower confidence interval bound.

  `uci`

  :   upper confidence interval bound.

## Details

`desc()` is an S3 generic that computes basic descriptive statistics
depending on the class of its input. The result is an object of class
`"desc"` with a more specific subclass such as `"desc.numeric"`,
`"desc.factor"` or `"desc.data.frame"`.

For numeric vectors, summary statistics such as mean and standard
deviation are computed. For factors, frequency tables are returned. For
data frames, `desc()` is applied column-wise.

`desc` is a **generic function**. It dispatches to the method of the
class of its first argument.

Typing `?desc` + TAB at the prompt lists all available methods. You
usually call `desc(x)`, but direct calls like `desc.numeric(x)` are also
possible.

**Univariate descriptions**

- Numeric variables:
  [`desc.numeric()`](https://andrisignorell.github.io/DescToolsX/reference/desc.numeric.md)

- Factors and character vectors:
  [`desc.factor()`](https://andrisignorell.github.io/DescToolsX/reference/Desc.factor.md)

- Boolean variables: `desc.logical()`

- Contingency tables:
  [`desc.table()`](https://andrisignorell.github.io/DescToolsX/reference/desc.table.md)

- Dates:
  [`desc.Date()`](https://andrisignorell.github.io/DescToolsX/reference/Desc.Date.md)

- Time series:
  [`desc.ts()`](https://andrisignorell.github.io/DescToolsX/reference/desc.ts.md)

**Bivariate descriptions**

- numeric ~ numeric:
  [`desc.nn()`](https://andrisignorell.github.io/DescToolsX/reference/Desc.nn.md)

- numeric ~ qualitative:
  [`desc.nq()`](https://andrisignorell.github.io/DescToolsX/reference/desc.nq.md)

- qualitative ~ numeric:
  [`desc.qn()`](https://andrisignorell.github.io/DescToolsX/reference/desc.qn.md)

- qualitative ~ qualitative:
  [`desc.qq()`](https://andrisignorell.github.io/DescToolsX/reference/desc.qq.md)
  (wrapper around
  [`desc.table()`](https://andrisignorell.github.io/DescToolsX/reference/desc.table.md))

**Design** The `desc` system separates:

- computation (internal `.desc_*` functions)

- printing (`print.Desc.*`)

- visualization (`plot.Desc.*`)

Description of a **dichotomous variable**. This can either be a logical
vector, a factor with two levels or a numeric variable with only two
unique values. The confidence levels for the relative frequencies are
calculated by
[`lumen::binomCI()`](https://andrisignorell.github.io/lumen/reference/binomCI.html),
method `"Wilson"` on a confidence level defined by `conf.level`.

Dichotomous variables can be condensed into a compact graphical
representation. The method calculates frequencies and binomial
confidence intervals and can display them as a dot plot with error bars.

## See also

[`summary()`](https://rdrr.io/r/base/summary.html),
[`plot()`](https://rdrr.io/r/graphics/plot.default.html)

[`pharos::plotPropCI()`](https://andrisignorell.github.io/pharos/reference/plotPropCI.html)
for graphical display

Other desc:
[`desc.Date()`](https://andrisignorell.github.io/DescToolsX/reference/Desc.Date.md),
[`desc.factor()`](https://andrisignorell.github.io/DescToolsX/reference/Desc.factor.md),
[`desc.nn`](https://andrisignorell.github.io/DescToolsX/reference/Desc.nn.md),
[`desc.nq`](https://andrisignorell.github.io/DescToolsX/reference/desc.nq.md),
[`desc.numeric()`](https://andrisignorell.github.io/DescToolsX/reference/desc.numeric.md),
[`desc.qn`](https://andrisignorell.github.io/DescToolsX/reference/desc.qn.md),
[`desc.qq`](https://andrisignorell.github.io/DescToolsX/reference/desc.qq.md),
[`desc.table()`](https://andrisignorell.github.io/DescToolsX/reference/desc.table.md),
[`desc.ts()`](https://andrisignorell.github.io/DescToolsX/reference/desc.ts.md)
