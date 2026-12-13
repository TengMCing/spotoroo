#' Prepare a time index for fast interval lookups
#'
#' Pre-compute the information `define_interval()` needs to return the
#' hot spots of a time interval without scanning the whole `timeID` vector
#' at every call. Since `timeID` is a vector of integers, the hot spots of
#' an interval `[max(1, t - activeTime), t]` form a contiguous slice of the
#' sorted order of `timeID`.
#'
#' @param timeID integer; a vector of the time indexes.
#' @return A list with the sorted order of `timeID` (`ord`) and the cumulative
#'   number of hot spots observed up to each time index (`cs`), or `NULL` if
#'   `timeID` contains no non-missing values.
#' @noRd
prepare_time_index <- function(timeID) {

  n_bins <- suppressWarnings(max(timeID, na.rm = TRUE))

  if (!is.finite(n_bins)) return(NULL)

  list(ord = order(timeID),
       cs = c(0L, cumsum(tabulate(timeID, nbins = n_bins))))

}

#' Define the interval for the current timestamp
#'
#' Define the interval for the current timestamp.
#' The interval is defined as \deqn{[max(1, t - activeTime),t]}
#'
#' @param timeID integer; a vector of the time indexes.
#' @param t integer; the current timestamp
#' @param activeTime numeric; a time parameter.
#' @param time_index list; a structure returned by `prepare_time_index()`.
#'   Providing it avoids sorting `timeID` again, which keeps the repeated
#'   call made for every timestamp inexpensive.
#' @return The indexes of the time index which is in the defined interval. An integer vector.
#' @examples
#' timeID <- c(4, 4, 5, 9, 12, 22)
#'
#' define_interval(timeID, 30, 24)
#'
#' @noRd
define_interval <- function(timeID, t, activeTime, time_index = NULL) {

  if (is.null(time_index)) time_index <- prepare_time_index(timeID)

  if (is.null(time_index)) return(NULL)

  if (t < 1) return(NULL)

  left <- max(1, t - activeTime)
  last <- length(time_index$cs)

  from <- time_index$cs[min(left, last)]
  to   <- time_index$cs[min(t + 1, last)]

  if (to == from) return(NULL)

  # the slice is not in input order, so sort to match `which()`
  sort.int(time_index$ord[(from + 1L):to])

}
