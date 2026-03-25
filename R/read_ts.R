# Funktion: read_ts()
# ------------------------------------------------------------------------------
#' Read time-series from vector-data
#'
#' @description
#' Function reads vector of timestamp of class POSIXlt and
#' rain_depth_mm of class numeric and a single station as character value.
#' The function creates a data.table from the vectors.
#'
#'
#' @param timestamp      datetime of rainfall
#' @param station        abbreviation of the station with four characters
#' @param rain_depth_mm  rainfall depth values in mm
#' @param rain_depth_min minimum amount of rainfall-values in mm
#' @param rain_depth_max maximum amount of plausible rainfall-values in mm
#'
#' @return Returns a data.table with valid and plausible rainfall-data
#' @export
#'
#' @examples
#' timestamp = seq(lubridate::ymd_hms("2000-01-01 00:00:00"),
#'                 lubridate::ymd_hms("2000-01-02 00:00:00"), "
#'                 5 min")
#' station = '0101'
#' rain_depth_mm <- sample(0.1:9.1, size = length(timestamp), replace = T)
#'
#' read_ts(
#' timestamp = timestamp,
#' station = station,
#' rain_depth_mm = rain_depth_mm
#' )
read_ts <- function(timestamp,
                    station,
                    rain_depth_mm
) {
  # ckecks ---------------------------------------------------------------------
  stopifnot(is.finite.POSIXlt(timestamp))
  stopifnot(is.character(station))
  stopifnot(is.numeric(rain_depth_mm))
  # ____________________________________________________________________________
  # debug ----------------------------------------------------------------------
  debug <- F
  if (debug == T) {
    timestamp <- seq(lubridate::ymd_hms('2000-01-01 00:00:00'),
                     lubridate::ymd_hms('2000-01-02 00:00:00'),
                     '5 min')
    station <- '0101_Station'
    rain_depth_mm <- sample(0.1:9.1,
                            size = length(timestamp),
                            replace = T)
  }
  # ____________________________________________________________________________
  # fun_body -------------------------------------------------------------------
  # ............................................................................
  # def data.table
  dt_ts <- data.table::data.table(timestamp = timestamp,
                                  station = substr(station, 1, 4),
                                  rain_depth_mm = rain_depth_mm)
  # ............................................................................
  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  writeLines('returned a data.table')
  dt_ts
  # ____________________________________________________________________________
}
