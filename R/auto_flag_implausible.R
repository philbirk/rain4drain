#' Reflaggs implausible time-series (only 5 minutes time_step)
#'
#' @description
#' Re-flags 5 minutes time_step data when precip_cumsum_mm exceeds a threshold
#' and event consists of only two data-entries (10 minutes)
#'
#' @import data.table
#'
#' @param x rain4drain.read_X() data object
#' @param replace replacees precip_mm = 0 when data is flaged as 'I'
#'
#' @return Returns a continous time-series with re-flagged rainfall-data
#' @export
#'
#' @examples
#' \dontrun{
#' pi_data <- read_pi(station = '0101',
#'                    start_time = '2000-01-01 00:00:00',
#'                    end_time = '2025-01-01 00:00:00',
#'                    time_step = 5,
#'                    time_zone = 'CET')
#'
#' pi_data_reflagged <- auto_flag_implausible(pi_data)
#' pi_data_replaced <- auto_flag_implausible(pi_data, replace = 're-flag-A')
#' }
auto_flag_implausible <- function(x,
                                  replace = NULL
) {
  # ckecks ---------------------------------------------------------------------
  stopifnot(data.table::is.data.table(x))
  stopifnot(is.finite.POSIXlt(timestamp))
  stopifnot(is.numeric(precip_mm))
  stopifnot(is.character(flag))
  # ____________________________________________________________________________
  # debug ----------------------------------------------------------------------
  debug <- F
  if (debug == T) {
    x <- data.table::copy(pi_data)
    semi_ts <- to_semi_ts(data.table::copy(x))
  }
  # ____________________________________________________________________________
  # fun_body -------------------------------------------------------------------
  semi_ts <- rain4drain::to_semi_ts(data.table::copy(x))
  # ............................................................................
  # get time_step
  time_step <- as.numeric(difftime(x$timestamp[2],
                                   x$timestamp[1],
                                   units = 'mins'))
  # ............................................................................

  # ............................................................................
  # stop if time_step is too large
  stopifnot(time_step == 5)
  # ............................................................................

  # ............................................................................
  # flag implausible-data
  # implausible = data consists of 1 entry
  dt_ts <- semi_ts[
    flag %chin% c('V', 'M')
    ][, precip_cumsum_mm := cumsum(precip_mm), by = .(station, event_id)
    ][,
      count_event_ids := .N,
      by = .(station, event_id)
    ][,
      temp_flag := data.table::fcase(
        count_event_ids == 1 & precip_cumsum_mm > 5, 'I',
        count_event_ids == 2 & precip_cumsum_mm > 10, 'I',
        default = flag
      )
    ][temp_flag == 'I'
    ][, .(station, timestamp, temp_flag)]
  # ............................................................................

  # ............................................................................
  # join
  data.table::setkey(dt_ts, station, timestamp)
  data.table::setkey(x, station, timestamp)
  x_out <-
    dt_ts[
      x, on = .(station, timestamp)
    ][!is.na(temp_flag),
      flag := temp_flag
    ][, temp_flag := NULL]
  # ............................................................................

  # ............................................................................
  # re-flag
  if(!is.null(replace) & replace == 're-flag-A') {
    x_out <-
      x_out[flag == I,
            let(precip_mm = 0,
                flag = 'A'
            )
      ]
  }
  # ............................................................................
  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  writeLines('returned a data.table')
  x_out
  # ____________________________________________________________________________
}
