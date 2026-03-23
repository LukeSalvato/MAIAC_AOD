#libraries
library(sf)
library(raster)
library(terra)
library(tidyverse)

# Make custom extent
lat.bounds <- c(27, 46.5)
lon.bounds <- c(-132, -105)
extent <- ext(lon.bounds,lat.bounds)
extent <- project(extent,"+proj=longlat +datum=WGS84","+proj=lcc +lat_1=30 +lat_2=60 +lat_0=37 +lon_0=-120.5 +ellps=GRS80")

#make custom fixed raster
fixed_raster <- rast(extent, res=c(1000, 1000), crs="+proj=lcc +lat_1=30 +lat_2=60 +lat_0=37 +lon_0=-120.5 +ellps=GRS80")

## read CA shapefile for clipping the raster, reproject to lambert
CAbound <- read_sf('K:/shapefiles/california-air-resources-board-air-basin-boundaries/CaAirBasin.shp')
CAbound <- st_transform(CAbound, "+proj=lcc +lat_1=30 +lat_2=60 +lat_0=37 +lon_0=-120.5 +ellps=GRS80")

# Set the directory where your files are located
folder_path <- "K:/data/MAIAC_AOD/GeoTIFFs/"
resampled_folder_path <- "K:/data/MAIAC_AOD/GeoTIFFs/resampled/"

# Get a list of files in the folder that match the pattern "full_domain.tif"
files <- list.files(folder_path, pattern = "full_domain\\.tif$", full.names = TRUE)


  # Loop over each file and do something
  for (file in files) {
 
    #file example 
    file <- "K:/data/MAIAC_AOD/GeoTIFFs/20201014_MAIAC_AOD_full_domain.tif"
    
    aod_raster <- rast(file)
    resampled_aod <- resample(aod_raster, fixed_raster)
    masked_aod <- mask(crop(resampled_aod, CAbound), CAbound)
    
    #get date info
    date_info <- substr(file, 28, 35)
    
    unmasked_fname = paste(resampled_folder_path, date_info, "_", 'AOD', '_full_domain.tif', sep='')
    masked_fname = paste(resampled_folder_path, date_info, "_", 'AOD', '_CA_domain.tif', sep='')
    
    writeRaster(resampled_aod, unmasked_fname, overwrite=TRUE)
    writeRaster(masked_aod, masked_fname, overwrite=TRUE)

   # file.remove(resampled_aod)
  #  file.remove(masked_aod)
    gc()
  }


