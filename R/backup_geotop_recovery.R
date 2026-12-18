NULL
#' Backup a recovary directory/folder 
#' @param wpath,tz,date,add_wpath,... arguments for \code{\link{get.geotop.inpts.keyword.value}}
#' @param recFolder,rec_directory recovery files' directory or related GEOtip keyword (default). 
#' @param recBackupFolder,rec_directory_backup  directory where to backup recovery files' directory or related GEOtop/geotopbricks keyword (default).  
#' @param format date format string used as directory name for the single recovery backup.
#' @param verbose logical option

#' @export
#' @return a data frame with copied backup recovery files'name. 
#' @examples
#' 
#' \dontrun{
#' wpath <- "/mnt/e1/local/simulations/eurac_2025_c02/dischma/3d/train_0001/run/L30"
#' tz <- "Etc/GMT-1" 
#' out <- backup_geotop_recovery(wpath=wpath,tz=tz)
#' ## TO DO 
#' library(geotopbricks)
#' 
#' wpath <- "/mnt/e1/local/simulations/eurac_2025_c02/dischma/3d/train_0001/run/L30"
#' tz <- "Etc/GMT-1"
#' rec_keyword <- "SubfolderRecoveryFiles"
#' rec_keyword_backup <- "SubfolderRecoveryBackupFiles"
#' 
#' 
#' rec_time <- get.geotop.recovery.time(recFolder=rec_keyword,wpath=wpath,tz=tz,date=TRUE)
#' rec_directory <- get.geotop.inpts.keyword.value(rec_keyord,wpath=wpath,add_wpath=TRUE)
#' rec_directory_backup <- get.geotop.inpts.keyword.value(rec_keyord,wpath=wpath,add_wpath=TRUE)
#'  }

backup_geotop_recovery <- function(wpath=wpath,recFolder=rec_directory,rec_directory="SubfolderRecoveryFiles",
                                   recBackupFolder=rec_directory_backup,rec_directory_backup="SubfolderRecoveryBackupFiles",tz=tz,date=TRUE,add_wpath=TRUE,format="rec_simtime_%Y%m%d%H%m",verbose=FALSE,...) {
  
  ## REC DIRECTORY 
  if (recFolder=="SubfolderRecoveryFiles") {
    
    recFolder <- recFolder |> get.geotop.inpts.keyword.value(wpath=wpath,add_wpath=add_wpath,tz=tz,date=FALSE,...)
    
    
  } else if (add_wpath) {
    
    
    recFolder <- file.path(wpath,recFolder)
    
  }
  ## REC TIME 
  rectime <- get.geotop.recovery.time(recFolder,wpath=wpath,tz=tz,date=TRUE,add_wpath=FALSE)
  rectime_suffix <- format(rectime,format=format)
  
  
  ## BACKUP DIRECTORY 
  if (recBackupFolder=="SubfolderRecoveryBackupFiles") {
      
    recBackupFolder <- recBackupFolder |> get.geotop.inpts.keyword.value(wpath=wpath,add_wpath=add_wpath,tz=tz,date=FALSE,...)
      
      
  } else if (add_wpath) {
      
      
      recBackupFolder <- file.path(wpath,recBackupFolder)
      
  }
  recBackupFolder <- file.path(recBackupFolder,rectime_suffix)

  out <- c(recFolder,recBackupFolder)
  out <- list()
  out[["name"]] <- recFolder |> list.files(full.names=FALSE) 
  out[["from"]] <- recFolder |> list.files(full.names=TRUE)
  out[["to"]] <- file.path(recBackupFolder,out[["name"]])
  if (!file.exists(recBackupFolder)) dir.create(recBackupFolder,recursive=TRUE)
  
  out <- as.data.frame(out)
  for (i in 1:nrow(out)) {
    if (verbose) print(sprintf("Copying %04d : %s",i,out$name[i]))
    file.copy(from=out$from[i],to=out$to[i],overwrite=TRUE,copy.date=TRUE)
  }
  return(out)
}
  
  