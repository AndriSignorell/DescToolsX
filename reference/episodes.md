# Merge Intervals to Episodes

Combines the intervals of a person (or of any other unit) to episodes,
if they overlap, adjoin or are separated by no more than a permissible
gap. Typical uses are treatment episodes from prescriptions, hospital
stays with transfers and periods of insurance coverage.

## Usage

``` r
episodes(
  id,
  start,
  end,
  gap = 0,
  output = c("default", "index"),
  na.rm = FALSE
)
```

## Arguments

- id:

  vector identifying the unit, e.g. the person.

- start, end:

  vectors of the first and last day of the intervals, of class `Date` or
  whole numbers.

- gap:

  the largest number of days without coverage that does not end an
  episode. Default is 0, `Inf` yields one episode per `id`.

- output:

  one of `"default"`, for a data frame of the episodes, or `"index"`,
  for the number of the episode of each interval.

- na.rm:

  logical. Intervals with a missing value belong to no episode. If
  `FALSE` (default), a warning is issued for them.

## Value

With `output = "default"` a data frame, sorted by `id` and `start`, with
one row per episode and the columns:

- `id`:

  the unit.

- `episode`:

  number of the episode within the unit.

- `start`, `end`:

  first and last day.

- `n`:

  number of intervals.

- `days`:

  number of days from start to end.

- `covered`:

  number of days covered by at least one interval. `covered/days` is the
  proportion of days covered in the episode.

With `output = "index"` an integer vector as long as `id`, the number of
the episode within the unit.

## Details

The intervals include both their start and their end: an interval from 1
to 5 March covers 5 days. One that starts on 6 March adjoins, the gap is
0. One that starts on 8 March leaves a gap of 2 days. An interval is
always compared with the latest end of all earlier ones, so that a short
interval within a long one does not end the episode.

Overlapping days count once. A supply is hence not carried forward if a
prescription is refilled early.

The calculation is vectorized and suitable for millions of intervals.

## See also

[`bedrock::overlaps()`](https://andrisignorell.github.io/pharos/reference/intervals.html)

Other date.time:
[`addMonths()`](https://andrisignorell.github.io/DescToolsX/reference/AddMonths.md),
[`countWorkDays()`](https://andrisignorell.github.io/DescToolsX/reference/countWorkDays.md),
[`date-time-predicates`](https://andrisignorell.github.io/DescToolsX/reference/date-time-predicates.md),
[`date_functions`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md),
[`gapTimes()`](https://andrisignorell.github.io/DescToolsX/reference/gapTimes.md),
[`generation()`](https://andrisignorell.github.io/DescToolsX/reference/generation.md),
[`time-conversions`](https://andrisignorell.github.io/DescToolsX/reference/time-conversions.md),
[`zodiac()`](https://andrisignorell.github.io/DescToolsX/reference/zodiac.md)

## Examples

``` r
d <- data.frame(
  id    = c(1, 1, 1, 2, 2),
  start = as.Date(c("2026-01-01", "2026-02-10", "2026-06-01",
                    "2026-03-01", "2026-03-05")),
  end   = as.Date(c("2026-01-30", "2026-03-11", "2026-06-30",
                    "2026-03-31", "2026-03-10"))
)

with(d, episodes(id, start, end))
#>   id episode      start        end n days covered
#> 1  1       1 2026-01-01 2026-01-30 1   30      30
#> 2  1       2 2026-02-10 2026-03-11 1   30      30
#> 3  1       3 2026-06-01 2026-06-30 1   30      30
#> 4  2       1 2026-03-01 2026-03-31 2   31      31

# tolerate interruptions of up to 30 days
with(d, episodes(id, start, end, gap = 30))
#>   id episode      start        end n days covered
#> 1  1       1 2026-01-01 2026-03-11 2   70      60
#> 2  1       2 2026-06-01 2026-06-30 1   30      30
#> 3  2       1 2026-03-01 2026-03-31 2   31      31

# keep the single intervals, with the number of their episode
d$episode <- with(d, episodes(id, start, end, gap = 30, output = "index"))
d
#>   id      start        end episode
#> 1  1 2026-01-01 2026-01-30       1
#> 2  1 2026-02-10 2026-03-11       1
#> 3  1 2026-06-01 2026-06-30       2
#> 4  2 2026-03-01 2026-03-31       1
#> 5  2 2026-03-05 2026-03-10       1
```
