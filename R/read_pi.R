#' Reads rainfall-data from bwb pi-server
#'
#' @description
#' Reads rainfall-data from bwb pi-server and flags data
#' ('M' = measured, V' = validated, 'A' = no-record, 'I' = implausible).
#' Invalid or no-record-data are handled as 0 mm rainfall values.
#'
#'
#' @import data.table
#' @import lubridate
#' @import BWBpiwebapi2
#'
#' @param station name (abbreviation) of pi-signal ('0101')
#' @param start_time first value of timestamp
#' @param end_time last value of timestamp
#' @param time_step interval of timestamps
#' @param time_zone character of timezone, default 'CET'
#'
#' @return Returns a continous time-series with flagged rainfall-data
#' @export
#'
#' @examples
#' \dontrun{
#' pi_data <- read_pi(station = '0101')
#'
#' pi_data <- read_pi('0101', '2026-01-01 00:00:00',
#'                    '2026-01-02 00:00:00', 5, 'CET')
#' }
read_pi <- function(station,
                    start_time = '2026-01-01 00:00:00',
                    end_time = '2026-01-02 00:00:00',
                    time_step = 5,
                    time_zone = 'CET'
) {
  # ckecks ---------------------------------------------------------------------

  # ____________________________________________________________________________
  # debug ----------------------------------------------------------------------
  debug <- F
  if (debug == T) {
    station <- '0101'
    start_time <- '2000-01-01 00:00:00'
    end_time <- '2025-01-01 00:00:00'
    time_step <- 5
    time_zone <- 'CET'
  }
  # ____________________________________________________________________________
  # defs -----------------------------------------------------------------------
  pi_server = 'LZLPI01.BWB.DE'
  max_precip_allowed <- 3 * time_step
  # ............................................................................
  # ____________________________________________________________________________

  # fun_body -------------------------------------------------------------------
  # ............................................................................
  # get signal as data.frame
  pi_sig_df <-
    as.data.frame(BWBpiwebapi2::getListPIPointbySearch(
        SearchType = "Descriptor",
        SearchString = paste0("*", gsub("\\.", "", "Regenmesser"), "*")
        ))
  pi_sig_df <- pi_sig_df[!grepl("*Wartung*", pi_sig_df$Description),]
  pi_sig_df <- pi_sig_df[!grepl("*pro Tag*", pi_sig_df$Description),]
  pi_sig_df <- pi_sig_df[substr(pi_sig_df$PIPoint,1,4) %in% station,]

  # signal name for api-request
  pi_sig_name <- paste0(
    "\\\\", PIDataServerList[PIDataServerList$Server == pi_server,],
    "\\", pi_sig_df$PIPoint)
  # ............................................................................

  # ............................................................................
  # loop over stations (signals)
  pi_data_out <- data.table::data.table()
  for (sig in seq_along(pi_sig_df$PIPoint)) {
    # ..........................................................................
    # create full sequence for imputation
    full_seq <- data.table::data.table(
      station = substr(pi_sig_df$PIPoint[sig], 1, 4),
      timestamp = lubridate::as_datetime(
        seq(lubridate::ymd_hms(start_time, tz = time_zone) +
              lubridate::minutes(time_step),
            lubridate::ymd_hms(end_time, tz = time_zone),
            paste0(time_step, ' min')))
    )
    # add decade to full sequence in order to split request in parts of decades
    full_seq$decade <- 10 * (as.POSIXlt(full_seq$timestamp)$year + 1900) %/% 10
    decades <- sort(unique(full_seq$decade))
    data.table::setkey(full_seq, station, timestamp)
    # ..........................................................................

    # ..........................................................................
    # loop over decades to split to avoid maxrequest limitations
    pi_data <- data.table::data.table()
    for (dec in decades) {
      startTime <-
        min(full_seq[full_seq$decade == dec]$timestamp) -
        lubridate::minutes(time_step)
      endTime <-
        max(full_seq[full_seq$decade == dec]$timestamp) +
        lubridate::minutes(time_step)

      # biuld data-request object
      pi_req <- BWBpiwebapi2::build_data_request(
        request_type = "interpolated",
        signals = pi_sig_name[sig],
        startTime = startTime,
        endTime = endTime,
        timestep = paste0(time_step, " m"),
        selectedFields = 'Items.Value.Timestamp;Items.Value.Value'
      )

      # try reading data with error handling
      tryCatch({
        pi_query <<- BWBpiwebapi2::PI_readData(pi_req)
        #return(pi_query)
      }, error = function(e) {
        pi_query <<- 'error-string'
        #return(pi_query)
      })

      if(is.character(pi_query)) {
        next # in case of no data returned vom pi server
      } else{
        #pi_read <- PI_readData(pi_req)
        pi_dat <- data.table::as.data.table(
          pi_query[["response"]][[paste0(
            substr(pi_server,1,8), toupper(pi_sig_df$PIPoint[sig]))]][["data"]])

        pi_dat <- pi_dat[, .(Timestamp, Value)]
        pi_data <- rbind(pi_data, pi_dat)
      } # end if else
    }# end for loop over decades
    # ..........................................................................
    # in case of no data returned vom pi server
    if(nrow(pi_data) == 0) {
      pi_data_out
      next
    }
    # ..........................................................................

    # ..........................................................................
    # clean up pi_data
    pi_data <- pi_data[, .(timestamp = Timestamp, precip_mm = Value)]
    data.table::setkey(pi_data, timestamp)
    pi_data <- pi_data[full_seq, on = "timestamp"]
    pi_data <- pi_data[is.na(precip_mm), flag := 'A'] # set flag to downtime
    pi_data <- pi_data[precip_mm < 0, flag := 'A'] # set flag to downtime
    pi_data$precip_mm <- data.table::nafill(pi_data$precip_mm, "locf") # fill

    pi_data <- pi_data[,
                       lag_value :=
                         data.table::shift(.(precip_mm),
                                           type = "lag",
                                           n = 1,
                                           fill = 0), # 0 fill
                       by = station
    ][,
      precip_mm := round(precip_mm - lag_value, 1)
    ][precip_mm < 0 | is.na(precip_mm) | abs(precip_mm) > max_precip_allowed,
      let(
        precip_mm = 0, # 0 not plausible
        flag = 'A' # set to downtime
      )
    ][is.na(flag),
      flag := 'M'
    ][, .(station, timestamp, precip_mm, flag)]

    pi_data <- pi_data[1,flag := pi_data$flag[2]]
    # ..........................................................................


    # ..........................................................................
    # loop over decades to split to avoid maxrequest limitations
    pi_halt_data <- data.table::data.table()
    for (dec in decades) {
      if (dec < 2020) {next} # no signal before 2020
      # biuld data-request object
      pi_halt_req <- BWBpiwebapi2::build_data_request(
        request_type = "interpolated",
        signals = paste0(substr(pi_sig_name[sig],1,32),".Halt"),
        startTime = startTime,
        endTime = endTime,
        timestep = paste0(time_step, " m"),
        selectedFields = 'Items.Value.Timestamp;Items.Value.Value'
      )

      # try reading data with error handling
      tryCatch({
        pi_halt_query <<- BWBpiwebapi2::PI_readData(pi_halt_req)
        #return(pi_halt_query)
      }, error = function(e) {
        pi_halt_query <<- 'error-string'
        #return(pi_halt_query)
      })

      if(is.character(pi_halt_query)) {
        # in case of no data returned vom pi server
        next
      } else{
        #pi_read <- PI_readData(pi_halt_req)
        pi_halt_dat <- data.table::as.data.table(
          pi_halt_query[["response"]][[paste0(
            substr(pi_server,1,8),
            toupper(substr(pi_sig_df$PIPoint[sig],1,15)), ".HALT")]][["data"]])

        pi_halt_dat <- pi_halt_dat[, .(Timestamp, Value)]
        pi_halt_data <- rbind(pi_halt_data, pi_halt_dat)
      }
    }
    # ..........................................................................
    # in case of no data returned vom pi server
    if(nrow(pi_halt_data) == 0) {
      pi_data_out <- rbind(pi_data_out, pi_data)
    } else{
      pi_halt_data[Value > 0,
                   .(timestamp = Timestamp, halt_value = Value)
      ] -> pi_halt_data

      pi_halt_data[pi_data, on = "timestamp"] -> pi_data

      pi_data[halt_value == 1,
              let(
                precip_mm = 0,
                flag = 'A' # wenn halt -> ausfallzeit = -1
              )
      ] -> pi_data

      pi_data <- pi_data[, .(station, timestamp, precip_mm, flag)]

      pi_data_out <- rbind(pi_data_out, pi_data)
    }
  }
  # ............................................................................
  # rm(pi_query)
  # rm(pi_halt_query)
  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  writeLines('returned a data.table')
  pi_data_out
  # ____________________________________________________________________________
}
