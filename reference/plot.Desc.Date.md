# Plot Method for Desc.Date Objects

Bar plots of the weekday or month distribution of a date variable.

## Usage

``` r
# S3 method for class 'Desc.Date'
plot(x, main = x$meta$main, which = 1, ...)
```

## Arguments

- x:

  an object of class `"Desc.Date"`.

- main:

  main title for the plot; defaults to the title stored in
  `x$meta$main`.

- which:

  integer vector selecting the plots to draw: `1` (default) for the
  weekdays, `2` for the months.

- ...:

  further arguments passed to
  [`pharos::plotBar()`](https://andrisignorell.github.io/pharos/reference/plotBar.html).

## Value

`x`, invisibly

## See also

[`desc.Date()`](https://andrisignorell.github.io/DescToolsX/reference/Desc.Date.md),
[`pharos::plotBar()`](https://andrisignorell.github.io/pharos/reference/plotBar.html)

## Examples

``` r
d <- desc(Pizza$date, plotit = FALSE)
plot(d)

plot(d, which = 2)

```
