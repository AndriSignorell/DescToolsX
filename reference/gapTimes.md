# Gap Times Between Recurrent Events

Turns the dates of recurrent events, e.g. the dispensing dates of a
drug, into the times to the next event, per person (or any other unit).
Times that do not end with a next event are censored, and the reason is
given.

## Usage

``` r
gapTimes(id, date, end, state = NULL, maxGap = Inf, na.rm = FALSE)
```

## Arguments

- id:

  vector identifying the unit, e.g. the person.

- date:

  vector of the dates of the events, of class `Date` or numeric.

- end:

  the last day of the observation, of the same class as `date`. Either a
  single value or one per event. Must not precede the event.

- state:

  optional vector with the state of each event, e.g. the drug.

- maxGap:

  the longest time to the next event that does not end an episode.
  Default is `Inf`.

- na.rm:

  logical. Events with a missing `id` or `date` are ignored, their
  neighbours are then considered as consecutive. If `FALSE` (default), a
  warning is issued for them. Missing values in `state` and `end` are an
  error.

## Value

A data frame, sorted by `id` and `date`, with one row per event and the
columns:

- `id`:

  the unit.

- `date`:

  date of the event, where the gap time starts.

- `state`:

  the state, if supplied.

- `episode`:

  number of the episode within the unit.

- `segment`:

  number of the segment within the unit, continued over the episodes.

- `n`:

  number of the event within the segment.

- `time`:

  the gap time in days. It is 0 for an event on the last day of the
  observation.

- `status`:

  factor with the levels `event`, `switch`, `gap` and `end`, how the gap
  time ended.

As `id` and `date` are unique, further variables can be added with
[`merge()`](https://rdrr.io/r/base/merge.html).

## Details

Every event starts one gap time. It ends with whatever comes first:

- `event`:

  the next event, in the same `state`.

- `switch`:

  the next event, in another `state`.

- `gap`:

  more than `maxGap` days without an event, the treatment is considered
  as interrupted. The time is censored at `maxGap`.

- `end`:

  the end of the observation, the time is censored at `end`.

A next event after exactly `maxGap` days is still an `event`.

An episode ends with a `gap` or an `end`, a segment additionally with a
`switch`. An event after `end` of its predecessor hence starts a new
episode, however close it is: what happened in between has not been
observed. If the observation is interrupted, as with periods of
insurance coverage, supply for each event the end of its own period.
[`episodes()`](https://andrisignorell.github.io/DescToolsX/reference/episodes.md)
yields these periods.

Several events of a unit on the same day are an error, as there is no
general rule for merging them.

## See also

[`episodes()`](https://andrisignorell.github.io/DescToolsX/reference/episodes.md)

Other date.time:
[`addMonths()`](https://andrisignorell.github.io/DescToolsX/reference/AddMonths.md),
[`countWorkDays()`](https://andrisignorell.github.io/DescToolsX/reference/countWorkDays.md),
[`date-time-predicates`](https://andrisignorell.github.io/DescToolsX/reference/date-time-predicates.md),
[`date_functions`](https://andrisignorell.github.io/DescToolsX/reference/date_functions.md),
[`episodes()`](https://andrisignorell.github.io/DescToolsX/reference/episodes.md),
[`generation()`](https://andrisignorell.github.io/DescToolsX/reference/generation.md),
[`time-conversions`](https://andrisignorell.github.io/DescToolsX/reference/time-conversions.md),
[`zodiac()`](https://andrisignorell.github.io/DescToolsX/reference/zodiac.md)

## Examples

``` r
d <- data.frame(
  id   = c(1, 1, 1, 1, 1, 2, 2),
  date = as.Date(c("2025-01-06", "2025-02-03", "2025-03-31", "2025-05-26",
                   "2025-06-23", "2025-10-01", "2025-11-12")),
  drug = c("A", "A", "A", "B", "B", "A", "A")
)

(g <- with(d, gapTimes(id, date, end = as.Date("2025-12-31"), state = drug,
                       maxGap = 180)))
#>   id       date state episode segment n time status
#> 1  1 2025-01-06     A       1       1 1   28  event
#> 2  1 2025-02-03     A       1       1 2   56  event
#> 3  1 2025-03-31     A       1       1 3   56 switch
#> 4  1 2025-05-26     B       1       2 1   28  event
#> 5  1 2025-06-23     B       1       2 2  180    gap
#> 6  2 2025-10-01     A       1       1 1   42  event
#> 7  2 2025-11-12     A       1       1 2   49    end

# completed gap times, without the first one of each segment
subset(g, status == "event" & n > 1)
#>   id       date state episode segment n time status
#> 2  1 2025-02-03     A       1       1 2   56  event

# input for a survival analysis, where a switch is censored
with(g, data.frame(time, event = status == "event"))
#>   time event
#> 1   28  TRUE
#> 2   56  TRUE
#> 3   56 FALSE
#> 4   28  TRUE
#> 5  180 FALSE
#> 6   42  TRUE
#> 7   49 FALSE

# not insured from 1 to 15 May: the end differs between the events
d$end <- as.Date(c("2025-04-30", "2025-12-31"))[1 + (d$date > "2025-04-30")]
with(d, gapTimes(id, date, end = end, state = drug, maxGap = 180))
#>   id       date state episode segment n time status
#> 1  1 2025-01-06     A       1       1 1   28  event
#> 2  1 2025-02-03     A       1       1 2   56  event
#> 3  1 2025-03-31     A       1       1 3   30    end
#> 4  1 2025-05-26     B       2       2 1   28  event
#> 5  1 2025-06-23     B       2       2 2  180    gap
#> 6  2 2025-10-01     A       1       1 1   42  event
#> 7  2 2025-11-12     A       1       1 2   49    end
```
