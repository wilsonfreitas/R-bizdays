#' Computes business days between two dates.
#'
#' Returns the amount of business days between 2 dates taking into account the
#' provided \code{Calendar} (or \code{bizdays.options$get("default.calendar")}).
#'
#' @param from the initial dates
#' @param to the final dates
#' @param cal the calendar's name
#'
#' @section Date types accepted:
#'
#' The arguments \code{from} and \code{to} accept \code{Date} objects and any
#' object that returns a valid \code{Date} object when passed through
#' \code{as.Date}, which include all \code{POSIX*} classes and \code{character}
#' objects with ISO formatted dates.
#'
#' @section Recycle rule:
#'
#' These arguments handle the recycle rule so vectors of dates can be provided
#' and once those vectors differs in length the recycle rule is applied.
#'
#' @section Date adjustment:
#'
#' \code{from} and \code{to} are adjusted when nonworking dates are
#' provided. Since \code{bizdays} function returns the amount of business days
#' between 2 dates, it must start and end in business days.
#' How they are adjusted is defined by the calendar's \code{adjust.from} and
#' \code{adjust.to} arguments (see \code{\link{create.calendar}}).
#' A common and useful setting is \code{adjust.to=adjust.next} which moves
#' expiring maturities to the next business day, once it is not.
#' If there is no business day between \code{from} and \code{to}, the result
#' is 0.
#'
#' @return
#' \code{integer} objects representing the amount of business days.
#'
#' @examples
#' bizdays("2013-01-02", "2013-01-31", "Brazil/ANBIMA")
#'
#' # Once you have a default calendar set, cal does not need to be provided
#' bizdays.options$set(default.calendar = "Brazil/ANBIMA")
#' bizdays("2013-01-02", "2013-01-31")
#'
#' dates <- bizseq("2013-01-01", "2013-01-10")
#' bizdays(dates, "2014-01-31")
#' @export
bizdays <- function(from, to, cal) UseMethod("bizdays")

#' @export
bizdays.default <- function(from, to,
                            cal = bizdays.options$get("default.calendar")) {
  from <- to_date(from)
  bizdays(from, to, cal)
}

#' @export
bizdays.Date <- function(from, to,
                         cal = bizdays.options$get("default.calendar")) {
  to <- to_date(to)
  # like R arithmetic, an empty operand gives an empty result (#131)
  if (length(from) == 0L || length(to) == 0L) {
    check_calendar(cal)
    return(numeric(0))
  }
  # ---
  if (all(is.na(to))) {
    return(rep(NA, max(length(to), length(from))))
  }
  cal <- check_calendar(cal)
  if (!any(from >= cal$start.date & from <= cal$end.date)) {
    stop("Given date out of range.")
  }
  if (!any(to >= cal$start.date & to <= cal$end.date)) {
    stop("Given date out of range.")
  }
  lengths <- c(length(from), length(to))
  if (max(lengths) %% min(lengths) != 0) {
    stop("from's length must be multiple of to's length and vice-versa.")
  }
  if (length(from) > length(to)) {
    to <- as.Date(rep_len(to, length(from)), origin = "1970-01-01")
  } else if (length(from) < length(to)) {
    from <- as.Date(rep_len(from, length(to)), origin = "1970-01-01")
  }
  idx <- from > to
  idx[is.na(idx)] <- FALSE
  new.from <- from
  new.to <- to
  new.from[idx] <- to[idx]
  new.to[idx] <- from[idx]
  new.from <- cal$adjust.from(new.from, cal)
  new.to <- cal$adjust.to(new.to, cal)
  # adjusted dates cross when no business day is in the range (#114)
  empty <- new.from > new.to
  empty[is.na(empty)] <- FALSE
  bdays <- cal$bizdays(as.integer(new.from), as.integer(new.to))
  bdays[idx] <- -bdays[idx]
  adj_vec <- as.integer(!(cal$is.bizday(as.integer(new.from)) |
    cal$is.bizday(as.integer(new.to))))
  adj_vec[idx] <- -adj_vec[idx]
  bdays <- bdays - adj_vec
  if (cal$financial) {
    w <- (!cal$is.bizday(as.integer(new.from))) &
      (!cal$is.bizday(as.integer(new.to))) &
      abs(bdays) == 1
    bdays[w] <- 0
  } else {
    bdays[!idx] <- bdays[!idx] + 1
    bdays[idx] <- bdays[idx] - 1
  }
  bdays[empty] <- 0
  bdays
}

#' Business days and current days equivalence
#'
#' \code{bizdayse} stands for business days equivalent, it returns the amount
#' of business days equivalent to a given number of current days.
#'
#' @param dates the reference dates
#' @param curd the amount of current days
#' @param cal the calendar's name
#'
#' @return
#' An \code{integer} representing an amount of business days.
#'
#' @details
#' Let us suppose I have a reference date \code{dates} and I offset that date
#' by \code{curd} current days. \code{bizdayse} returns the business days
#' between the reference date and the new date offset by \code{curd} current
#' days.
#'
#' This is equivalent to
#' \preformatted{
#' refdate <- Sys.Date()
#' curd <- 10
#' newdate <- refdate + 10 # offset refdate by 10 days
#' # this is equals to bizdayse(refdate, 10)
#' bizdays(refdate, newdate)
#' }
#'
#' @section Date types accepted:
#'
#' The argument \code{dates} accepts \code{Date} objects and any
#' object that returns a valid \code{Date} object when passed through
#' \code{as.Date}, which include all \code{POSIX*} classes and \code{character}
#' objects with ISO formatted dates.
#'
#' @section Recycle rule:
#'
#' These arguments handle the recycle rule so a vector of dates and a vector of
#' numbers can be provided and once those vectors differs in length the recycle
#' rule is applied.
#'
#' @examples
#' bizdayse("2013-01-02", 3, "Brazil/ANBIMA")
#' @export
bizdayse <- function(dates, curd, cal) UseMethod("bizdayse")

#' @export
bizdayse.default <- function(dates, curd,
                             cal = bizdays.options$get("default.calendar")) {
  dates <- to_date(dates)
  bizdayse(dates, curd, cal)
}

#' @export
bizdayse.Date <- function(dates, curd,
                          cal = bizdays.options$get("default.calendar")) {
  bizdays(dates, dates + curd, cal)
}
# as.Date() converts POSIXct in UTC, ignoring its time zone (#109, #111);
# format() uses the object's own time zone.
to_date <- function(x) {
  if (inherits(x, "POSIXt")) as.Date(format(x, "%Y-%m-%d")) else as.Date(x)
}
