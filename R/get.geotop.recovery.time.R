NULL
#' Get recovery date/time.
#'
#' @param wpath,tz,date,...  working directory containing GEOtop files and argunents for \code{\link{get.geotop.inpts.keyword.value}}.
#' @param recFolder,rec_directory recovery files'directory or related GEOtip keyword (default). 
#' @param RecoveryTimeFileName name of the text file containg recovery time/date information (see default)
#' @param add_wpath adds GEOtop working directory to the recoveruy directory name. It is also used by \code{\link{get.geotop.inpts.keyword.value}}
#' @param start_datetime data/time start of GEOtop simulation or releted GEOtop keyword (default)
#' @param return_data_frame,return_secs,return_seconds logical . If \code{TRUE} functions returns a data frame or a time expressed in seconds or as a \code{POSIXct} date/time object if \code{date=TRUE}.
#'
#'
#'
#' @seealso \code{\link{get.geotop.inpts.keyword.value}}
#' 
#' @export
#' 
#' 
#' @importFrom lubridate seconds
#' @importFrom utils read.csv
#' 
#' 
#' @examples
#' # example code
#' 
#' library(geotopbricks)
#' wpath <- system.file('template/friuli',package="geotopbricks")
#' tz <- "Etc/GMT-1"
#' rectime <- get.geotop.recovery.time(wpath=wpath,date=FALSE,tz=tz)
#' rectime2 <- get.geotop.recovery.time(wpath=wpath,date=TRUE,tz=tz)
#'
get.geotop.recovery.time <- function(wpath,recFolder=rec_directory,rec_directory="SubfolderRecoveryFiles",
                                     RecoveryTimeFileName="RecoveryTime.txt",add_wpath=TRUE,return_data_frame=TRUE ,return_secs=return_seconds,return_seconds=TRUE,date=TRUE,
                                     start_datetime="InitDateDDMMYYYYhhmm",tz=tz,...) {
  
  if (recFolder=="SubfolderRecoveryFiles") {
    
    recFolder <- recFolder |> get.geotop.inpts.keyword.value(wpath=wpath,add_wpath=add_wpath,tz=tz,date=FALSE,...)
    
    
  } else if (add_wpath) {
    
    
    recFolder <- file.path(wpath,recFolder)
    
  }
  RecoveryTimeFile <- file.path(recFolder,RecoveryTimeFileName)
  
  out <- RecoveryTimeFile |> readLines()
  
  return_secs <- return_secs | date
  return_data_freme <- return_data_frame | return_secs
  if (return_data_frame) out <- read.csv(textConnection(out), header = TRUE)
  if (return_secs) out <- out[1,1]
  if (date) {
    if (start_datetime=="InitDateDDMMYYYYhhmm") {
    
    start_datetime <- start_datetime |> get.geotop.inpts.keyword.value(wpath=wpath,add_wpath=add_wpath,date=date,tz=tz,...)
    
    }
    out <- start_datetime+lubridate::seconds(out)
  }
  return(out)
}