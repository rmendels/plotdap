#' Extract a single time period from a rerddap::griddap() object
#'
#' \code{griddap_select_time} returns a copy of a \link[rerddap]{griddap}
#' object that contains only the requested time period, so it can be
#' mapped with \code{\link{add_griddap}} without having to reduce several
#' time periods to one (for example with the pixel-by-pixel mean).
#'
#' The \code{time} value is matched against the times in \code{grid$data$time}.
#' A character value is first matched exactly (for example
#' \code{"2016-12-16T00:00:00Z"}); otherwise it is read as a date-time in UTC
#' and compared with the times in \code{grid}. A value given as a date only
#' (a \code{Date}, or a string such as \code{"2016-12-16"}) matches the time
#' period that falls on that day.
#'
#' If \code{time} does not match any time period in \code{grid}, or matches
#' more than one, a message lists the times in \code{grid} and where to find
#' them, and \code{NULL} is returned invisibly; no error is raised.
#'
#' Only \code{grid$data} and the time dimension in \code{grid$summary} are
#' changed. The file named in \code{grid$summary$filename} still holds every
#' time period of the original request.
#' @param grid a \link[rerddap]{griddap} object.
#' @param time the time period to keep: a character string, a \code{Date},
#' or a \code{POSIXct} date-time. Must be of length 1.
#' @return A \link[rerddap]{griddap} object with only the time period
#' \code{time}, or (invisibly) \code{NULL} if \code{time} does not identify
#' exactly one time period in \code{grid}.
#' @seealso \code{\link{add_griddap}}
#' @export
#' @examples
#' # QMwind has three monthly time periods
#' unique(QMwind$data$time)
#' wind_dec <- griddap_select_time(QMwind, "2016-12-16T00:00:00Z")
#' unique(wind_dec$data$time)
#' # a date alone also works
#' wind_dec <- griddap_select_time(QMwind, "2016-12-16")
#' # a time that is not in the object gives a message and NULL
#' wind_none <- griddap_select_time(QMwind, "2018-01-01")
#' is.null(wind_none)
#' \donttest{
#' p <- plotdap("base", mapTitle = "Wind, December 2016")
#' p <- add_griddap(p, wind_dec, ~x_wind, maxpixels = 5000)
#' print(p)
#' }
griddap_select_time <- function(grid, time) {
  if (!is.grid(grid))
    stop("The `grid` argument must be a `griddap()` object", call. = FALSE)
  if (length(time) != 1 || is.na(time) ||
      !(is.character(time) || inherits(time, c("Date", "POSIXt"))))
    stop("The `time` argument must be a single character string, Date or POSIXct value",
         call. = FALSE)
  if (!"time" %in% names(grid$data)) {
    message("The griddap object has no time dimension; nothing to select.")
    return(invisible(NULL))
  }

  grid_times <- unique(as.character(grid$data$time))
  keep <- .match_grid_time(time, grid_times)

  if (length(keep) != 1) {
    msg <- if (length(keep) == 0) {
      sprintf("The time '%s' is not in the griddap object.", format(time))
    } else {
      sprintf("The time '%s' matches %d time periods in the griddap object; give the full time.",
              format(time), length(keep))
    }
    message(
      msg, "\n",
      "The times it contains are in `grid$data$time` ",
      "(see `unique(grid$data$time)`):\n  ",
      paste(grid_times, collapse = "\n  ")
    )
    return(invisible(NULL))
  }

  # `$<-` on a data.frame-classed griddap object checks row counts,
  # so work on the bare list and put the attributes back afterwards
  atts <- attributes(grid)
  out <- unclass(grid)
  out$data <- out$data[as.character(out$data$time) == keep, , drop = FALSE]
  rownames(out$data) <- NULL
  time_dim <- out$summary$dim$time
  if (!is.null(time_dim)) {
    time_dim$vals <- time_dim$vals[match(keep, grid_times)]
    time_dim$len <- 1
    out$summary$dim$time <- time_dim
  }
  attributes(out) <- atts
  out
}

# the values of `grid_times` that match `time`
.match_grid_time <- function(time, grid_times) {
  if (is.character(time) && time %in% grid_times) return(time)
  parsed <- .parse_utc(grid_times)
  date_only <- inherits(time, "Date") ||
    (is.character(time) && grepl("^\\s*\\d{4}-\\d{2}-\\d{2}\\s*$", time))
  if (date_only) {
    day <- tryCatch(as.Date(time), error = function(e) NA)
    if (is.na(day)) return(character(0))
    return(grid_times[!is.na(parsed) & as.Date(parsed, tz = "UTC") == day])
  }
  target <- if (inherits(time, "POSIXt")) as.POSIXct(time) else .parse_utc(time)
  if (is.na(target)) return(character(0))
  grid_times[!is.na(parsed) & abs(as.numeric(parsed) - as.numeric(target)) < 1]
}

.parse_utc <- function(x) {
  x <- sub("Z$", "", x)
  as.POSIXct(x, tz = "UTC", tryFormats = c("%Y-%m-%dT%H:%M:%OS",
                                         "%Y-%m-%d %H:%M:%OS",
                                         "%Y-%m-%dT%H:%M",
                                         "%Y-%m-%d %H:%M",
                                         "%Y-%m-%d"),
             optional = TRUE)
}
