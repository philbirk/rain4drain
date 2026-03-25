# Funktion: read_ts()
# ------------------------------------------------------------------------------
#' Read time-series from vector-data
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
#' read_ts(
#' timestamp = seq(lubridate::ymd_hms("2000-01-01 00:00:00"),
#'                 lubridate::ymd_hms("2000-01-02 00:00:00"), "
#'                 5 min"),
#' station = "0101",
#' rain_depth_mm = sample(0.1:9.1, size = 289, replace = T),
#' rain_depth_min = 0.1
#' rain_depth_max = 20
#' )
read_ts <- function(timestamp = NULL,
                    station = NULL,
                    rain_depth_mm = NULL,
                    rain_depth_min = NULL,
                    rain_depth_max = NULL) {
  # ckecks ---------------------------------------------------------------------
  stopifnot(is.finite.POSIXlt(timestamp))
  stopifnot(is.character(station))
  stopifnot(is.numeric(rain_depth_mm))
  # ____________________________________________________________________________
  # debug ----------------------------------------------------------------------
  debug <- F
  if (debug == T) {
    timestamp <- seq(lubridate::ymd_hms("2000-01-01 00:00:00"),
                     lubridate::ymd_hms("2000-01-02 00:00:00"),
                     "5 min")
    station <- "0101_Station"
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

  # valid data
  dt_ts[!is.na(rain_depth_mm) & !is.na(timestamp)]
  # plausible data
  dt_ts[rain_depth_mm >= rain_depth_min & rh <= rain_depth_max]
  # exclude data without rain
  dt_ts[rain_depth_mm > 0]
  # ............................................................................
  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  writeLines("returned a data.table")
  dt_ts
  # ____________________________________________________________________________
}
