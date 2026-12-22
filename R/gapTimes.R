
#' Gap Times Between Recurrent Events
#'
#' Turns the dates of recurrent events, e.g. the dispensing dates of a drug,
#' into the times to the next event, per person (or any other unit). Times that
#' do not end with a next event are censored, and the reason is given.
#'
#' Every event starts one gap time. It ends with whatever comes first:
#' \describe{
#'   \item{`event`}{the next event, in the same `state`.}
#'   \item{`switch`}{the next event, in another `state`.}
#'   \item{`gap`}{more than `maxGap` days without an event, the treatment is
#'     considered as interrupted. The time is censored at `maxGap`.}
#'   \item{`end`}{the end of the observation, the time is censored at `end`.}
#' }
#' A next event after exactly `maxGap` days is still an `event`.
#'
#' An episode ends with a `gap` or an `end`, a segment additionally with a
#' `switch`. An event after `end` of its predecessor hence starts a new episode,
#' however close it is: what happened in between has not been observed. If the
#' observation is interrupted, as with periods of insurance coverage, supply for
#' each event the end of its own period. [episodes()] yields these periods.
#'
#' Several events of a unit on the same day are an error, as there is no general
#' rule for merging them.
#'
#' @param id vector identifying the unit, e.g. the person.
#' @param date vector of the dates of the events, of class `Date` or numeric.
#' @param end the last day of the observation, of the same class as `date`.
#' Either a single value or one per event. Must not precede the event.
#' @param state optional vector with the state of each event, e.g. the drug.
#' @param maxGap the longest time to the next event that does not end an
#' episode. Default is `Inf`.
#' @param na.rm logical. Events with a missing `id` or `date` are ignored, their
#' neighbours are then considered as consecutive. If `FALSE` (default), a
#' warning is issued for them. Missing values in `state` and `end` are an error.
#'
#' @return A data frame, sorted by `id` and `date`, with one row per event and
#' the columns:
#' \describe{
#'   \item{`id`}{the unit.}
#'   \item{`date`}{date of the event, where the gap time starts.}
#'   \item{`state`}{the state, if supplied.}
#'   \item{`episode`}{number of the episode within the unit.}
#'   \item{`segment`}{number of the segment within the unit, continued over the
#'     episodes.}
#'   \item{`n`}{number of the event within the segment.}
#'   \item{`time`}{the gap time in days. It is 0 for an event on the last day
#'     of the observation.}
#'   \item{`status`}{factor with the levels `event`, `switch`, `gap` and `end`,
#'     how the gap time ended.}
#' }
#' As `id` and `date` are unique, further variables can be added with [merge()].
#'
#' @seealso [episodes()]
#'
#' @examples
#' d <- data.frame(
#'   id   = c(1, 1, 1, 1, 1, 2, 2),
#'   date = as.Date(c("2025-01-06", "2025-02-03", "2025-03-31", "2025-05-26",
#'                    "2025-06-23", "2025-10-01", "2025-11-12")),
#'   drug = c("A", "A", "A", "B", "B", "A", "A")
#' )
#'
#' (g <- with(d, gapTimes(id, date, end = as.Date("2025-12-31"), state = drug,
#'                        maxGap = 180)))
#'
#' # completed gap times, without the first one of each segment
#' subset(g, status == "event" & n > 1)
#'
#' # input for a survival analysis, where a switch is censored
#' with(g, data.frame(time, event = status == "event"))
#'
#' # not insured from 1 to 15 May: the end differs between the events
#' d$end <- as.Date(c("2025-04-30", "2025-12-31"))[1 + (d$date > "2025-04-30")]
#' with(d, gapTimes(id, date, end = end, state = drug, maxGap = 180))
#'
#' @family date.time
#' @concept date-time
#' @concept survival
#' @export
gapTimes <- function(id, date, end, state = NULL, maxGap = Inf,
                     na.rm = FALSE) {

  checkFlag(na.rm)

  n <- length(id)
  if (length(date) != n)
    stop("'id' and 'date' must have the same length")
  if (!length(end) %in% c(1L, n))
    stop("'end' must have length 1 or the same length as 'date'")
  if (!is.null(state) && length(state) != n)
    stop("'state' must have the same length as 'date'")

  if (!is.numeric(maxGap) || length(maxGap) != 1L || is.na(maxGap) ||
      maxGap <= 0)
    stop("'maxGap' must be a single positive number")

  isDay <- function(v) inherits(v, "Date") ||
    (is.numeric(v) && !inherits(v, "difftime")) ||
    (is.logical(v) && all(is.na(v)))
  if (!isDay(date) || !isDay(end))
    stop("'date' and 'end' must be of class Date or numeric")
  if (inherits(date, "Date") != inherits(end, "Date"))
    stop("'date' and 'end' must be of the same class")

  isDate <- inherits(date, "Date")
  d <- as.numeric(date)
  e <- rep_len(as.numeric(end), n)

  # a Date may carry a fraction of a day, which is not displayed
  if (isDate) {
    d <- floor(d)
    e <- floor(e)
  }

  ok <- !is.na(id) & !is.na(d)
  if (anyNA(e[ok]))
    stop("'end' must not contain missing values")
  if (!is.null(state) && anyNA(state[ok]))
    stop("'state' must not contain missing values")
  if (any(is.infinite(d[ok])) || any(is.infinite(e[ok])))
    stop("'date' and 'end' must be finite")
  if (any(d[ok] > e[ok]))
    stop(gettextf("%d event(s) after the end of the observation",
                  sum(d[ok] > e[ok])), domain = NA)
  if (!all(ok) && !na.rm)
    warning(gettextf("%d event(s) with missing values ignored", sum(!ok)),
            domain = NA)

  rows <- which(ok)
  key  <- match(id[rows], sort(unique(id[rows])))
  o    <- order(key, d[rows])
  rows <- rows[o]
  key  <- key[o]
  d    <- d[rows]
  e    <- e[rows]
  st   <- if (is.null(state)) rep(1L, length(rows)) else
    match(state[rows], unique(state[rows]))
  m    <- length(rows)

  # comparison with the next event, FALSE for the last one of a unit
  i      <- seq_len(max(m - 1L, 0L))
  last   <- rep(TRUE, m)
  last[i] <- key[i] != key[i + 1L]
  nxt    <- rep(Inf, m)
  nxt[i] <- ifelse(last[i], Inf, d[i + 1L])
  differ <- rep(FALSE, m)
  differ[i] <- st[i] != st[i + 1L]

  if (any(nxt == d))
    stop(gettextf(paste("%d event(s) on the same day as another one of the",
                        "same 'id', merge them first"), sum(nxt == d)),
         domain = NA)

  time   <- pmin(nxt, e) - d
  status <- ifelse(time > maxGap, 3L,
                   ifelse(nxt > e, 4L, ifelse(differ, 2L, 1L)))
  time   <- pmin(time, maxGap)

  # an event starts something new, depending on how its predecessor ended
  before <- c(0L, status)[seq_len(m)]
  newId  <- c(TRUE, last)[seq_len(m)]
  newEp  <- newId | before >= 3L
  newSeg <- newId | before >= 2L
  within <- function(new) {
    run <- cumsum(new)
    run - run[newId][cumsum(newId)] + 1L
  }

  res <- list(
    id      = id[rows],
    date    = if (isDate) as.Date(d, origin = "1970-01-01") else d,
    state   = if (!is.null(state)) state[rows],
    episode = within(newEp),
    segment = within(newSeg),
    n       = seq_len(m) - which(newSeg)[cumsum(newSeg)] + 1L,
    time    = time,
    status  = factor(status, levels = 1:4,
                     labels = c("event", "switch", "gap", "end"))
  )
  data.frame(res[!vapply(res, is.null, NA)], stringsAsFactors = FALSE)
}
