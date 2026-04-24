#' Converts a rain4drain.data.table into a fully constant time-series
#'
#' @description
#' Function returns a data.table with rainfall-data. Missing time-steps
#' are imputed with 0 precip_mm and are flagged as 'A'
#' flag = ('M' = measured, V' = validated, 'A' = no-record, 'R' = removed)
#'
#' @param x a data.table read by rain4drain
#' @param start_time character string of datetime ('2000-01-01 00:00:00')
#' @param end_time character string of datetime (2026-01-01 00:00:00')
#'
#' @return Returns a data.table as a full-sequence of timestamps
#' @export
#'
#' @examples
#' \dontrun{
#' semi_ts <- to_semi_ts(read_pi('0101',
#'                               start_time = '2000-01-01 00:00:00',
#'                               end_time = '2025-01-01 00:00:00'))
#'
#' full_ts <- to_full_ts(semi_ts,
#'                       start_time = '2000-01-01 00:00:00',
#'                       end_time = '2026-01-01 00:00:00')
#' }
to_full_ts <- function(x,
                       start_time,
                       end_time
) {
  # ckecks ---------------------------------------------------------------------
  stopifnot(data.table::is.data.table(x))
  # ____________________________________________________________________________
  # debug ----------------------------------------------------------------------
  debug <- F
  if (debug == T) {
    x <- semi_ts
    start_time <- '2006-01-01 00:00:00'
    end_time <- '2026-01-01 00:00:00'
  }
  # ____________________________________________________________________________
  # fun_body -------------------------------------------------------------------
  # ............................................................................
  # def data.table
  dt_ts <- x[, .(station, timestamp, precip_mm, flag)]
  # ............................................................................

  # ............................................................................
  # get time_step
  time_step <- as.numeric(difftime(dt_ts$timestamp[2],
                                   dt_ts$timestamp[1],
                                   units = 'mins'))
  # ............................................................................

  # ............................................................................
  # full-sequence
  dt_ts_zeros <- dt_ts[, {
    full_times <- seq(lubridate::ymd_hms(start_time),
                      lubridate::ymd_hms(end_time),
                      as.numeric(lubridate::minutes(time_step)))
    data.table::data.table(timestamp =  full_times)
  },
  by = station
  ][, let(
    precip_mm = 0,
    flag = 'A')
  ]
  # key auf zeit setzen
  data.table::setkey(dt_ts_zeros, station, timestamp)
  # ............................................................................

  # ............................................................................
  # filtern auf alle, die nicht schon in den Regendaten sind
  dt_ts_zeros <- dt_ts_zeros[!timestamp %chin% dt_ts$timestamp]
  # ............................................................................

  # ............................................................................
  # Zusammenführen der Regendaten und nicht-Regendaten
  dt_ts <- rbind(dt_ts, dt_ts_zeros)
  data.table::setkey(dt_ts, station, timestamp)
  # ............................................................................

  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  writeLines('returned a data.table')
  dt_ts
  # ____________________________________________________________________________
}
