#Function for processing MAIAC AOD orbits
maiac_aod <- function(fname) {
  
  #fname <- "K:/data/MAIAC_AOD/raw/2022161_5.hdf"
  sds <- terra::sds(fname)#sds creats spatrasterdatasets (hold sub data sets)
  
    stack <- safe_cut(sds, 2) #having 2 grabs the 2nd layer, which is optical_depth_055
    terra::crs(stack) <- "+proj=sinu +R=6371007.181 +nadgrids=@null +wktext" #set crs as sinusoidal
    if (!is.null(stack)) {
    # There are multiple overpasses in the file, so we combine them with avg
    r <- terra::mean(stack, na.rm = TRUE)
    
    return(r)
  } else {
    return(NULL)
  }
  
}

