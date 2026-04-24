#' Read time-series from md-format
#'
#' @description
#' Function reads vector of md-files to a data.table
#' Headers are removed but no filtering is applied.
#' flags indicate measured, validated (better as measuered) and no-record data.
#' Timezones different drom UTC are not advised.
#'
#' @import data.table
#' @import lubridate
#' @importFrom vroom vroom_fwf
#'
#'
#' @param files vector of files
#' @param flag character of flag for measurement
#'                   ('M' = measured or 'V' = validated)
#' @param timezone character of timezone, default 'UTC'
#'
#'
#' @return Returns a data.table with rainfall-data from (multiple) md-files.
#' @export
#'
#' @examples
#' \dontrun{
#' files <- list.files(path='path_to_folder')
#' read_md(files)
#' }
read_md <- function(files,
                    flag = 'V',
                    timezone = 'UTC'
) {
  # ckecks ---------------------------------------------------------------------
  if(!is.vector(files)) stop('files is no vector')
  else if(!is.character(files)) stop('files is not a string')
  else if(unique(file.exists(files)) != TRUE) {
    stop('could not find files. Check file path')
  }else writeLines('read md-data')
  # ____________________________________________________________________________
  # debug ----------------------------------------------------------------------
  debug <- F
  if (debug == T) {
    files <- list.files(path='data-raw/md-files',
                        pattern = '.md',
                        full.names = T)
  }
  # ____________________________________________________________________________
  # fun_body -------------------------------------------------------------------
  # ............................................................................
  # read md-files to list
  md <- lapply(files, function(x) {
    vroom::vroom_fwf(
      x,
      #col_types = c('ccccdddddddddddd'),
      col_types = c('cccccccccccccccc'),
      #col_types = c('c', 'c', 'c', 'c', 'd', 'd', 'd', 'd', 'd', 'd', 'd', 'd', 'd', 'd', 'd', 'd', 'd'),
      vroom::fwf_cols(
        station = c(1,5),
        datum = c(6,13),
        uhrzeit = c(14,19),
        kennzeichnung = c(20,20),
        minute_00 = c(21,25),
        minute_05 = c(26,30),
        minute_10 = c(31,35),
        minute_15 = c(36,40),
        minute_20 = c(41,45),
        minute_25 = c(46,50),
        minute_30 = c(51,55),
        minute_35 = c(56,60),
        minute_40 = c(61,65),
        minute_45 = c(66,70),
        minute_50 = c(71,75),
        minute_55 = c(77,80)
      ))
  })
  # ............................................................................

  # ............................................................................
  # assign dimension of md to data
  md_dim <- unlist(lapply(md, function(x) x[[6]][[2]]))
  dt_md <- data.table::rbindlist(Map(cbind, md, dim = md_dim))
  # ............................................................................

  # ............................................................................
  # remove headers and foot
  dt_md <- dt_md[!is.na(station)]
  dt_md <- dt_md[!is.na(datum)]
  dt_md <- dt_md[!datum %chin% c('0 0   0')]
  dt_md <- dt_md[!kennzeichnung %chin% c('E')]
  # ............................................................................

  # ............................................................................
  # fix col-types
  minute_cols <- grep('minute_', names(dt_md), value=T)
  dim_col <- 'dim'
  numeric_cols <- c(minute_cols, dim_col)
  dt_md[, (numeric_cols) := lapply(.SD, as.numeric), .SDcols = numeric_cols]
  # ............................................................................

  # ............................................................................
  # apply dimension to ma-data
  dt_md <-
    dt_md[,
          (minute_cols) := lapply(.SD, function(x) round(x*10^dt_md$dim, 2)),
          .SDcols = minute_cols
          ][,
            dim := NULL
          ]
  # ............................................................................

  # ............................................................................
  # create datetime-format
  dt_md <-
    dt_md[,
          data.table::let(
            datum = data.table::fifelse(nchar(datum) == 7,
                                        paste0('0', gsub(' ', '0', datum)),
                                        gsub(' ', '0', datum)),
            uhrzeit = data.table::fifelse(nchar(uhrzeit) == 5,
                                          substr(paste0('0', uhrzeit), 1, 2),
                                          substr(uhrzeit, 1, 2))
          )
    ][,
      timestamp := lubridate::ymd_hms(
        paste0(substr(datum, 5, 8), '-',
               substr(datum, 3, 4), '-',
               substr(datum, 1, 2), ' ',
               substr(uhrzeit, 1, 2), ':00:00'),
        tz = timezone)
    ][kennzeichnung == 'N',
      kennzeichnung := flag
    ][, c('station', 'timestamp', 'kennzeichnung', ..minute_cols)]
  # ............................................................................

  # ............................................................................
  # transform to long-format
  dt_md <-
    data.table::melt(dt_md,
                     id.vars = c('station', 'timestamp', 'kennzeichnung'),
                     measure.vars = data.table::patterns('minute_'),
                     variable.name = 'min_of',
                     value.name = 'precip_mm')

  dt_md <-
    dt_md[,
          timestamp :=
            timestamp +
            lubridate::minutes(as.numeric(substr(min_of, 8, 9)))
    ][, c('station', 'timestamp', 'precip_mm', 'kennzeichnung')]
  data.table::setkey(dt_md, 'station', 'timestamp')
  # ............................................................................

  # ............................................................................
  # impute missing datetimes
  full_seq <- data.table::data.table()
  for (s in unique(dt_md$station)) {
    f_seq <- data.table::data.table(
      station = s,
      timestamp = seq(
        min(lubridate::floor_date(dt_md$timestamp, unit = 'day')),
        max(lubridate::floor_date(dt_md$timestamp, unit = 'day')),
        by = '5 min'),
      kennzeichnung = NA_character_,
      precip_mm = 0
    )
    full_seq <- rbind(full_seq, f_seq)
  }
  data.table::setkey(full_seq, 'station', 'timestamp')

  # imputation of missing datetimes
  dt_md <-
    dt_md[
      full_seq, on = c('station', 'timestamp')
    ][is.na(precip_mm),
      precip_mm := i.precip_mm
    ][is.na(kennzeichnung),
      kennzeichnung := i.kennzeichnung
    ][, c('station', 'timestamp', 'precip_mm', 'kennzeichnung')]
  # ............................................................................

  # ............................................................................
  # fill flags down
  dt_md <-
    dt_md[1,
          kennzeichnung := data.table::fifelse(is.na(kennzeichnung),
                                               flag,
                                               kennzeichnung)
    ][,
      kennzeichnung :=
        kennzeichnung[data.table::nafill(
          replace(.I, is.na(kennzeichnung), NA), "locf")
        ]
    ]
  # ............................................................................

  # ............................................................................
  # flag A with downtime recorded as -9999 or preci < 0
  dt_md <-
    dt_md[kennzeichnung == 'A',
          precip_mm := 0
    ][precip_mm < 0,
      data.table::let(
        precip_mm = 0,
        kennzeichnung = 'A'
      )
    ]
  data.table::setnames(dt_md, c('kennzeichnung'), c('flag'))
  # ............................................................................

  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  writeLines('returned a data.table')
  data.table::setkey(dt_md, 'station', 'timestamp')
  dt_md
  # ____________________________________________________________________________
}
