get.dates <- function(links, date.char.begin, date.char.end, date.format, raster.dir){
  
  date <- unique(substr(links, date.char.begin, date.char.end))
  jday <- format(as.Date(date, format=date.format), "%Y%j")

  ##### check raster.dir to see if some rasters have already been processed, then remove those dates from the list ######
  dates.done <- substr(list.files(raster.dir), 1, 8)
  dates.done <- paste(substr(dates.done,1,4),substr(dates.done,5,6),substr(dates.done,7,8),sep='-')
  dates.done <- format(as.Date(dates.done, format="%Y-%m-%d"), "%Y%j")
  
  if(length(dates.done)>0){
  to.remove <- which(jday %in% dates.done)
  if(length(to.remove)>0){
    jday <- jday[-to.remove]
    date <- date[-to.remove]
    }
  }
  
  
  output <- list(date, jday)
  
  return(output)
}

