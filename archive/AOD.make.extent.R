make.extent <- function(extent){
  
  extent <- ext(extent, xy=FALSE)
  #extent <- project(extent,"+proj=longlat +datum=WGS84","+proj=lcc +lat_1=30 +lat_2=60 +lat_0=37 +lon_0=-120.5 +ellps=GRS80") #Lambert
  #extent <- project(extent,"+proj=longlat +datum=WGS84", "+proj=sinu +R=6371007.181 +nadgrids=@null +wktext") #sinusoidal
  return(extent)
  
}
