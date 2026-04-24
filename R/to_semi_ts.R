#' Returns a data.table with rainfall-events separated by a time-period
#'
#' @description
#' Function returns a data.table with rainfall-data separated in events by a
#' time period event_sep_time in minutes.
#' A column event_id is created and trailing zeros of precip_mm are added.
#'
#'
#' @import data.table
#' @import lubridate
#'
#'
#' @param x a data.table read by rain4drain (format is needed)
#' @param event_sep_time time period to separate events in minutes
#'
#' @return Returns a continous time-series for each event split by a time-period
#' @export
#'
#' @examples
#' \dontrun{
#' semi_ts <- to_semi_ts(read_pi('0101'))
#'
#' semi_ts <- to_semi_ts(read_pi('0101'), event_sep_time = 12 * 60)
#'
#' semi_ts <- to_semi_ts(read_pi('0101'),
#'                       event_sep_time = 12 * 60)
#' }
to_semi_ts <- function(x,
                       event_sep_time = 360

) {
  # ckecks ---------------------------------------------------------------------
  stopifnot(data.table::is.data.table(x))
  # ____________________________________________________________________________
  # debug ----------------------------------------------------------------------
  debug <- F
  if (debug == T) {
    x <- pi_data
    event_sep_time = 24*60
  }
  # ____________________________________________________________________________
  # fun_body -------------------------------------------------------------------
  # ............................................................................
  # get time_step
  time_step <- as.numeric(difftime(x$timestamp[2],
                                   x$timestamp[1],
                                   units = 'mins'))
  # ............................................................................

  # ............................................................................
  # keep only rainfall data
  dt_ts <- x[!flag %chin% c('A', 'I') & precip_mm > 0]
  # ............................................................................

  # ............................................................................
  # loop over stations
  dt_ts_semi <- data.table::data.table()
  for (s in seq_along(unique(dt_ts$station))) {
    # filter station in loop, every station separate in loop
    dt_ts <- dt_ts[station == unique(dt_ts$station)[s],]

    # create the event_id based on time differences
    dt_ts <-
      dt_ts[, event_id := timestamp - data.table::shift(timestamp,
                                                        n = 1,
                                                        type = "lag")
      ][is.na(event_id), event_id := event_sep_time + time_step + 1
      ][, event_id := as.numeric(event_id)
      ][event_id <= event_sep_time + time_step, event_id := NA]
    # ..........................................................................

    # ..........................................................................
    # get all events (no na-event_id)
    non_na_idx <- which(!is.na(dt_ts$event_id))
    # ..........................................................................

    # ..........................................................................
    # number for events
    # fill-down event_id
    # add event-time (min, max) per group
    dt_ts <-
      dt_ts[!is.na(event_id), event_id := seq_len(length(non_na_idx))
      ][,event_id := data.table::nafill(event_id, type = "locf")
      ][, let(
        event_start = min(timestamp),
        event_end = max(timestamp),
        event_lead = min(timestamp),
        event_trail = max(timestamp) + (60 * event_sep_time)
      ),
      by = event_id
      ]
    # ..........................................................................

    # ..........................................................................
    # Semi-Komplette Zeitreihe erstellen
    dt_ts_zeros <- dt_ts[, {
      full_times <- seq(min(event_lead),
                        max(event_trail),
                        as.numeric(lubridate::minutes(time_step)))
      data.table::data.table(timestamp =  full_times)
    },
    by = event_id
    ][, let(
      precip_mm = 0,
      station = sort(unique(dt_ts$station)),
      flag = NA_character_,
      event_start = NA_integer_,
      event_end = NA_integer_,
      event_lead = NA_integer_,
      event_trail = NA_integer_)
    ]
    # key auf zeit setzen
    data.table::setkey(dt_ts_zeros, timestamp)
    # ..........................................................................

    # ..........................................................................
    # filtern auf alle, die nicht schon in den Regendaten sind
    dt_ts_zeros <- dt_ts_zeros[!timestamp %chin% dt_ts$timestamp]
    # ..........................................................................

    # ..........................................................................
    # Zusammenführen der Regendaten und nicht-Regendaten
    semi_ts <- rbind(dt_ts, dt_ts_zeros)
    data.table::setkey(semi_ts, timestamp)
    # ..........................................................................

    # ..........................................................................
    # Handle flags: lead, trail, fill-down
    semi_ts <-
      semi_ts[,
              flag := data.table::fifelse(
                timestamp < max(event_start, na.rm = T),
                'lead',
                flag),
              by = event_id
      ][,
        flag := data.table::fifelse(
          timestamp > max(event_end, na.rm = T),
          'trail',
          flag),
        by = event_id
      ]

    # fill-down flag (not lead or trail)
    semi_ts <-
      semi_ts[,
              flag := flag[data.table::nafill(
                replace(.I, is.na(flag), NA), "locf")
              ]]
    # ..........................................................................

    # ..........................................................................
    # Select ts-columns
    semi_ts <- semi_ts[, .(station, event_id, timestamp, precip_mm, flag)]
    # ..........................................................................
  # ............................................................................
  } # end loop over stations
  # ............................................................................
  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  if(s == max(seq_along(unique(dt_ts$station)))){
    writeLines("returned a data.table")
  }
  dt_ts_semi <- rbind(dt_ts_semi, semi_ts)
  dt_ts_semi
  # ____________________________________________________________________________
}
