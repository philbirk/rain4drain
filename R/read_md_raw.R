#' Read time-series from md-format
#'
#' @description
#' Function reads vector of md-files to a wide format.
#' Headers are removed but no filtering is applied.
#'
#'
#'
#' @param files vector of files
#'
#' @return Returns a data.table with rainfall-data from (multiple) md-files.
#' @export
#'
#' @examples
#' files <- list.files(path='C:/Projekte/0_interna/Regenprojekte/BWB_Regen/Regenreihen/Spa_64-19_unkorrigiert', full.names = T)
#' read_md_raw(files)
read_md_raw <- function(files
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
    files <- list.files(path='C:/Projekte/0_interna/Regenprojekte/BWB_Regen/Regenreihen/Spa_64-19_unkorrigiert', full.names = T)
  }
  # ____________________________________________________________________________
  # fun_body -------------------------------------------------------------------
  # ............................................................................
  # read md-files to list
  md <- lapply(files, function(x) {
    vroom::vroom_fwf(
      x,
      col_types = c('ccccdddddddddddd'),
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
  # remove headers
  dt_md <- dt_md[!datum %like% '0 0   0']
  # ............................................................................

  # ............................................................................
  # apply dimension to ma-data
  minute_cols <- grep('minute_', names(dt_md), value=T)
  dt_md <-
    dt_md[,
          (minute_cols) := lapply(.SD, function(x) round(x*10^dt_md$dim, 2)),
          .SDcols = minute_cols
          ][
            ,dim := NULL
          ]
  # ............................................................................

  # ............................................................................
  # create datetime-format
  dt_md_test <-
    dt_md[,
          let(
            datum = fifelse(nchar(datum) == 7,
                           paste0('0', gsub(' ', '0', datum)),
                           gsub(' ', '0', datum)),
            uhrzeit = fifelse(nchar(uhrzeit) == 5,
                             substr(paste0('0', uhrzeit), 1, 2),
                             substr(uhrzeit, 1, 2))
          )
    ][,
      timestamp := lubridate::ymd_hms(
        paste0(substr(datum, 5, 8), '-',
               substr(datum, 3, 4), '-',
               substr(datum, 1, 2), ' ',
               substr(uhrzeit, 1, 2), ':00:00'))
    ][, c("station", "timestamp", ..minute_cols)]
  # ............................................................................

  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  writeLines('returned a data.table')
  data.table::setkey(dt_md, c('station', 'timestamp'))
  dt_md
  # ____________________________________________________________________________
}
