

########################## LOAD REQUIRED PACKAGES ###################################
library(httr)
library(ncdf4)
library(terra)
library(curl)
library(tidyverse)
library(foreach)
library(doParallel)
library(sp) 
library(sf)

############################### TYPE IN PRODUCT NAME! ##############################
product <- "MAIAC_AOD"

############### LOAD SUB-ROUTINES (CUSTOM FUNCTIONS) ################################
source("K:/scripts/MAIAC_AOD/AOD.average.orbits.R")
source("K:/scripts/MAIAC_AOD/AOD.mosaic.R")
source("K:/scripts/MAIAC_AOD/AOD.make.extent.R")
source("K:/scripts/MAIAC_AOD/AOD.get.dates.R")
source("K:/scripts/MAIAC_AOD/AOD.build.links.R")

######################################################################################
################### / / / / USER INPUTS / / / / ##############################
######################################################################################

######## enter NASA earthdata username and password
username <- "carbsatelliteprogram"
password <- "a1rquality.CA"


### print number of cores available for parallel processing
detectCores()
########### select number of cores to use for parallel processing
registerDoParallel(4)

################# set directories#################
## download raw files to:
#raw.dir <- paste("K:/data/",product,"/raw/",sep="")
raw.dir <- paste("D:/Users/lsalvato/Documents/", product,"_raw/",sep="")

#final directory for gtiffs:
gtif.dir <- paste("K:/data/", product,"/GeoTIFFs/", sep="")


##################### get links for downloading files ###########

## note: this file must be manually downloaded from NASA earthdata
links <- read.delim(paste("K:/Earthdata_links/",product,".txt",sep=""),
                    header=FALSE, 
                    stringsAsFactors = FALSE)[[1]]



######## use data provided in "links" to extract a date range for this run-through #######
## enter first character of date
date.char.begin <- 84
## enter last character of date
date.char.end <- 90
## double-check:
print(cat("###TESTING#### DOES THE FOLLOWING DATE MAKE SENSE? \n", substr(links[1], date.char.begin, date.char.end), 
"\n IF NOT, ADJUST DATE.CHAR WINDOW #####"))

##enter date format given above
date.format <- "%Y%j"


### check date range
print(paste("GIVEN DATE RANGE:", 
            min(as.Date(substr(links, date.char.begin, date.char.end), format=date.format)), 
            "THROUGH", 
            max(as.Date(substr(links, date.char.begin, date.char.end), format=date.format))))


######################################################################################
############################# BEGIN PROCESS ##########################################
######################################################################################

################# BUILD LIST OF DATES FROM 'LINKS' FILE #######################
dd <- get.dates(links, date.char.begin, date.char.end, date.format, raw.dir)
dates <- dd[[1]]
jday <- dd[[2]]


dates <- dates[!is.na(jday)]
jday <- jday[!is.na(jday)]

## convert julian day to conventional date format for use in file name later ##
dates.conv <- as.character(as.Date(dates,format=date.format))
dates.conv <- paste(substr(dates.conv,1,4), substr(dates.conv,6,7), substr(dates.conv,9,10), sep='')


# make "extent" spatial object, based on modeling team domain.
lat.bounds <- c(27, 46.5)
lon.bounds <- c(-132, -105)
extent <- ext(lon.bounds,lat.bounds)



## read CA shapefile for clipping the raster
CAbound = read_sf('K:/shapefiles/california-air-resources-board-air-basin-boundaries/CaAirBasin.shp')
CAbound = st_transform(CAbound, "+proj=lcc +lat_1=30 +lat_2=60 +lat_0=37 +lon_0=-120.5 +ellps=GRS80") #Lambert
#CAbound = st_transform(CAbound, "+proj=sinu +R=6371007.181 +nadgrids=@null +wktext") #Sinusoidal




# Custom function to handle bad files with a passthrough here
safe_cut <- purrr::possibly(`[`, otherwise = NULL)




######################################################################################
######################### BEGIN LOOP THROUGH EACH DAY ################################
library(doParallel)
library(foreach)



i=1
j=1
 #foreach(i= 1:length(dates),
  #       .packages=c("httr", "ncdf4", "terra", "curl", "tidyverse", "sf", "sp"),
   #      .noexport = c("aggregate","sds","units","names","mean","longnames","writeCDF","vect","project","crs",
    #                   "rasterize","values")) %dopar% {


for(i in 1:length(dates)) {
  
  ######## CALL CUSTOM FUNCTION TO BUILD DOWNLOAD URLS, DOWNLOAD PATHS, AND DOWNLOAD QA/QC CHECKS       
  df <- build.links(links, dates[i], username, password, jday[i], raw.dir)
  raw.files <- as.character(df$raw.files) 
  
  cat("Processing date:", dates.conv[i], "\n") #change this to be conv dates
  
  ## save number of rows in df (i.e., number of raw tiles in a day) for later use ##
  numraw <- nrow(df)
 
  
  
  
  
   ##### DOWNLOAD NETCDF FILES. IF DOWNLOAD IS INTERRUPTED, RESTART IT.
  while (nrow(df) > 0) {
    for (j in 1:nrow(df)) {
      cat("Downloading:", raw.files[j], "\n") # Adjusted this line
      try(GET(url = df$urls[[j]], write_disk(raw.files[[j]], overwrite = TRUE)))
      df$file.size[j] <- file.size(raw.files[[j]])
    }
    df <- df[which(df$size > df$file.size),]
  }
  
  
  tiles <- purrr::map(raw.files, maiac_aod)
  tiles <- Filter(Negate(is.null), tiles)
  
  maiac <- maiac_mosaic(tiles)
  
  rm(tiles)
  
  maiac_geo <- maiac %>% terra::project("+proj=longlat +datum=WGS84")
  rast.filt <- crop(maiac_geo, extent)
  
  rast.filt_lambert <- rast.filt %>% 
    terra::project("+proj=lcc +lat_1=30 +lat_2=60 +lat_0=37 +lon_0=-120.5 +ellps=GRS80")
  
  rast.masked = mask(crop(rast_filt_lambert, CAbound), CAbound)
  
  unmasked_fname = paste(gtif.dir, dates.conv[i], "_", product, '_full_domain.tif', sep='')
  masked_fname = paste(gtif.dir, dates.conv[i], "_",  product, '_CA_domain.tif', sep='')
  
  cat("Writing unmasked raster:", unmasked_fname, "\n")
  cat("Writing masked raster:", masked_fname, "\n")
  
  writeRaster(rast.filt_lambert, unmasked_fname, overwrite=TRUE)
  writeRaster(rast.masked, masked_fname, overwrite=TRUE)
  
  file.remove(raw.files)
  
}

# Clean up parallel backend
#stopCluster(cl)

######## VIZ PLAY #####
library(tmap)

tm_shape(rast.filt)+
  tm_raster(style= "quantile")+
 # tm_shape(CAbound)+
#  tm_borders(col="black")+
  tm_shape(poly)+
  tm_borders(col = "red")

  
tm_shape(try)+
  tm_raster(style= "quantile")+
  tm_shape(e)+
  tm_borders(col="black")

