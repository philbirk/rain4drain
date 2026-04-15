# Funktion: read_ts()
# ------------------------------------------------------------------------------
#' Read time-series from vector-data
#'
#' @description
#' Function reads vector of timestamp of class POSIXlt and
#' precip_mm of class numeric and flag of class character for a single station.
#' The function creates a data.table from the vectors.
#'
#'
#' @import data.table
#' @import lubridate
#'
#' @param station        abbreviation of the station with four characters
#' @param timestamp      datetime of rainfall
#' @param precip_mm      precipitation values in mm
#' @param flag           flag of data
#'                       ('M' = measured, V' = validated, 'A' = no-record)
#'
#' @return Returns a data.table with valid and plausible rainfall-data
#' @export
#'
#' @examples
#' station = '0101'
#' timestamp = seq(lubridate::ymd_hms("2000-01-01 00:00:00"),
#'                 lubridate::ymd_hms("2000-01-02 00:00:00"), "
#'                 5 min")
#' precip_mm <- sample(0.1:9.1, size = length(timestamp), replace = T)
#'
#' read_ts(
#' timestamp = timestamp,
#' station = station,
#' precip_mm = precip_mm
#' )
#'
#'
#' flag <- rep('M', times = length(timestamp))
#'
#' read_ts(
#' timestamp = timestamp,
#' station = station,
#' precip_mm = precip_mm,
#' flag = flag
#' )
read_ts <- function(station,
                    timestamp,
                    precip_mm,
                    flag = 'M'
) {
  # ckecks ---------------------------------------------------------------------
  stopifnot(is.character(station))
  stopifnot(is.finite.POSIXlt(timestamp))
  stopifnot(is.numeric(precip_mm))
  stopifnot(is.character(flag))
  # ____________________________________________________________________________
  # debug ----------------------------------------------------------------------
  debug <- F
  if (debug == T) {
    station <- '0101_Station'
    timestamp <- seq(lubridate::ymd_hms('2000-01-01 00:00:00'),
                     lubridate::ymd_hms('2000-01-02 00:00:00'),
                     '5 min')
    precip_mm <- sample(0.1:9.1, size = length(timestamp), replace = T)
    flag <- rep('M', times = length(timestamp))
  }
  # ____________________________________________________________________________
  # fun_body -------------------------------------------------------------------
  # ............................................................................
  # def data.table
  dt_ts <- data.table::data.table(station = substr(station, 1, 4),
                                  timestamp = timestamp,
                                  precip_mm = precip_mm,
                                  flag = flag)
  # ............................................................................
  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  writeLines('returned a data.table')
  dt_ts
  # ____________________________________________________________________________
}
