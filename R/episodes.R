
#' Merge Intervals to Episodes
#'
#' Combines the intervals of a person (or of any other unit) to episodes, if
#' they overlap, adjoin or are separated by no more than a permissible gap.
#' Typical uses are treatment episodes from prescriptions, hospital stays with
#' transfers and periods of insurance coverage.
#'
#' The intervals include both their start and their end: an interval from
#' 1 to 5 March covers 5 days. One that starts on 6 March adjoins, the gap is 0.
#' One that starts on 8 March leaves a gap of 2 days. An interval is always
#' compared with the latest end of all earlier ones, so that a short interval
#' within a long one does not end the episode.
#'
#' Overlapping days count once. A supply is hence not carried forward if a
#' prescription is refilled early.
#'
#' The calculation is vectorized and suitable for millions of intervals.
#'
#' @param id vector identifying the unit, e.g. the person.
#' @param start,end vectors of the first and last day of the intervals, of
#' class `Date` or whole numbers.
#' @param gap the largest number of days without coverage that does not end an
#' episode. Default is 0, `Inf` yields one episode per `id`.
#' @param output one of `"default"`, for a data frame of the episodes, or
#' `"index"`, for the number of the episode of each interval.
#' @param na.rm logical. Intervals with a missing value belong to no episode.
#' If `FALSE` (default), a warning is issued for them.
#'
#' @return With `output = "default"` a data frame, sorted by `id` and `start`,
#' with one row per episode and the columns:
#' \describe{
#'   \item{`id`}{the unit.}
#'   \item{`episode`}{number of the episode within the unit.}
#'   \item{`start`, `end`}{first and last day.}
#'   \item{`n`}{number of intervals.}
#'   \item{`days`}{number of days from start to end.}
#'   \item{`covered`}{number of days covered by at least one interval.
#'     `covered/days` is the proportion of days covered in the episode.}
#' }
#' With `output = "index"` an integer vector as long as `id`, the number of
#' the episode within the unit.
#'
#' @seealso [bedrock::overlaps()]
#'
#' @examples
#' d <- data.frame(
#'   id    = c(1, 1, 1, 2, 2),
#'   start = as.Date(c("2026-01-01", "2026-02-10", "2026-06-01",
#'                     "2026-03-01", "2026-03-05")),
#'   end   = as.Date(c("2026-01-30", "2026-03-11", "2026-06-30",
#'                     "2026-03-31", "2026-03-10"))
#' )
#'
#' with(d, episodes(id, start, end))
#'
#' # tolerate interruptions of up to 30 days
#' with(d, episodes(id, start, end, gap = 30))
#'
#' # keep the single intervals, with the number of their episode
#' d$episode <- with(d, episodes(id, start, end, gap = 30, output = "index"))
#' d
#'
#' @family date.time
#' @concept date-time
#' @concept merge
#' @export
episodes <- function(id, start, end, gap = 0,
                     output = c("default", "index"), na.rm = FALSE) {

  output <- match.arg(output)
  checkFlag(na.rm)

  n <- length(id)
  if (length(start) != n || length(end) != n)
    stop("'id', 'start' and 'end' must have the same length")

  if (!is.numeric(gap) || length(gap) != 1L || is.na(gap) || gap < 0)
    stop("'gap' must be a single non-negative number")

  isDay <- function(v) inherits(v, "Date") || is.numeric(v) ||
    (is.logical(v) && all(is.na(v)))
  if (is.factor(start) || is.factor(end) ||
      inherits(start, c("POSIXt", "difftime")) ||
      inherits(end, c("POSIXt", "difftime")) ||
      !isDay(start) || !isDay(end))
    stop("'start' and 'end' must be of class Date or whole numbers")
  if (inherits(start, "Date") != inherits(end, "Date"))
    stop("'start' and 'end' must be of the same class")

  isDate <- inherits(start, "Date")
  s <- as.numeric(start)
  e <- as.numeric(end)

  # a Date may carry a fraction of a day, which is not displayed
  if (isDate) {
    s <- floor(s)
    e <- floor(e)
  } else if (any(s != round(s) | e != round(e), na.rm = TRUE)) {
    stop("'start' and 'end' must be of class Date or whole numbers")
  }

  ok <- !is.na(id) & !is.na(s) & !is.na(e)
  if (any(is.infinite(s[ok])) || any(is.infinite(e[ok])))
    stop("'start' and 'end' must be finite")
  if (any(e[ok] < s[ok]))
    stop(gettextf("%d interval(s) end before they start", sum(e[ok] < s[ok])),
         domain = NA)
  if (!all(ok) && !na.rm)
    warning(gettextf("%d interval(s) with missing values ignored", sum(!ok)),
            domain = NA)

  rows <- which(ok)

  # sort() of the ids, not their first appearance, rules the result
  uid <- sort(unique(id[rows]))
  key <- match(id[rows], uid)

  o    <- order(key, s[rows], e[rows])
  rows <- rows[o]
  key  <- key[o]
  s    <- s[rows]
  e    <- e[rows]
  m    <- length(rows)

  if (m > 0L) {

    newId <- c(TRUE, key[-1L] != key[-m])

    # Latest end so far, per id. A single cummax() over all does it, if every
    # id is shifted beyond the range of its predecessor.
    e0    <- e - min(s)
    shift <- (key - 1) * (max(e0) + 1)
    reach <- cummax(e0 + shift) - shift + min(s)

    prev  <- c(NA, reach[-m])          # reach before the current interval
    prev[newId] <- -Inf

    newEp <- newId | s - prev - 1 > gap
    run   <- cumsum(newEp)             # running number over all ids
    ep    <- run - run[newId][cumsum(newId)] + 1L

    # days that the current interval adds
    add <- pmax(0, e - pmax(s - 1, prev))

  } else {
    newEp <- logical(0)
    run <- ep <- integer(0)
    add <- reach <- numeric(0)
  }

  if (output == "index") {
    res <- rep(NA_integer_, n)
    res[rows] <- as.integer(ep)
    return(res)
  }

  first <- which(newEp)
  last  <- c(first[-1L] - 1L, if (m > 0L) m)
  asDay <- function(v) if (isDate) as.Date(v, origin = "1970-01-01") else v

  data.frame(
    id      = id[rows[first]],
    episode = as.integer(ep[first]),
    start   = asDay(s[first]),
    end     = asDay(reach[last]),
    n       = tabulate(run, length(first)),
    days    = reach[last] - s[first] + 1,
    covered = if (m > 0L) as.vector(rowsum(add, run)) else numeric(0),
    stringsAsFactors = FALSE
  )
}
