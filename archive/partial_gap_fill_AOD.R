#libraries
library(sf)
library(raster)
library(terra)
library(tidyverse)

#### This script gap filles AOD with a moving window process of 5km, 9km, and 25km,
#but does not back fill the remaining NAs with the overall median, which ws done for the other gap filling

## read CA shapefile for clipping the raster, reproject to lambert
CAbound <- read_sf('K:/shapefiles/california-air-resources-board-air-basin-boundaries/CaAirBasin.shp')
CAbound <- st_transform(CAbound, "+proj=lcc +lat_1=30 +lat_2=60 +lat_0=37 +lon_0=-120.5 +ellps=GRS80")

# Set the directory where your files are located
folder_path <- "K:/data/MAIAC_AOD/GeoTIFFs/resampled/"
gap_filled_folder_path <- "K:/data/MAIAC_AOD/GeoTIFFs/partially_gap_filled/"

# Get a list of files in the folder that match the pattern "full_domain.tif"
files <- list.files(folder_path, pattern = "full_domain\\.tif$", full.names = TRUE)

maiac_fill_gaps_complete <- function(maiac) {
  
  # Calculate the median value of the entire raster
  #md <- terra::global(maiac, fun = median, na.rm = TRUE)[[1]]
  
  # Fill gaps using a 5x5 moving window
  fill1 <- terra::focal(maiac, w = 5, fun = "mean", na.rm = TRUE, na.policy = "only")
  
  # Remove zero values and set them to NA
  fill1[fill1 == 0] <- NA
  
  # Fill remaining gaps using a 9x9 moving window
  fill2 <- terra::focal(fill1, w = 9, fun = "mean", na.rm = TRUE, na.policy = "only")
  fill2[fill2 == 0] <- NA
  
  # Fill remaining gaps using a 25x25 moving window
  fill3 <- terra::focal(fill2, w = 25, fun = "mean", na.rm = TRUE, na.policy = "only")
  fill3[fill3 == 0] <- NA
  
  # Fill any remaining gaps with the median value
  #fill3[is.na(fill3)] <- md
  
  return(fill3)
}


# maiac_fill_gaps_complete <- function(maiac) {
#   
#   md <- terra::global(maiac, fun = median, na.rm = TRUE) %>%
#     .$global
#   
#   fill1 <- terra::focal(maiac, w = 5, fun = "mean", na.rm = TRUE, na.only = TRUE)
#   blanks <- fill1 == 0
#   fill1[blanks] <- NA
#   fill2 <- terra::focal(fill1, w = 9, fun = "mean", na.rm = TRUE, na.only = TRUE)
#   blanks <- fill2 == 0
#   fill2[blanks] <- NA
#   fill3 <- terra::focal(fill2, w = 25, fun = "mean", na.rm = TRUE, na.only = TRUE)
#   blanks <- fill3 == 0
#   med_fill <- blanks * md
#   final <- fill3 + med_fill
#   
# }


#Rn this process in parallel:
library(foreach)
library(doParallel)

# Register cores
num_cores <- detectCores() - 1
cl <- makeCluster(num_cores)
registerDoParallel(cl)

foreach(file = files, .packages = c('terra', 'raster')) %dopar% {
  
  aod_raster <- rast(file)
  gap_filled_aod_raster <- maiac_fill_gaps_complete(aod_raster)
  
  masked_aod <- mask(crop(gap_filled_aod_raster, CAbound), CAbound)
  
  date_info <- substr(file, 38, 45)
  
  unmasked_fname = paste(gap_filled_folder_path, date_info, "_", 'AOD', '_full_domain.tif', sep='')
  masked_fname = paste(gap_filled_folder_path, date_info, "_", 'AOD', '_CA_domain.tif', sep='')
  
  writeRaster(gap_filled_aod_raster, unmasked_fname, overwrite=TRUE)
  writeRaster(masked_aod, masked_fname, overwrite=TRUE)
  
  gc()
}

# Loop over each file and do something
for (file in files) {
  
  #file example 
  #file <- "K:/data/MAIAC_AOD/GeoTIFFs/resampled/20200101_AOD_full_domain.tif"
  #file <- "K:/data/MAIAC_AOD/GeoTIFFs/resampled/20200910_AOD_full_domain.tif"
  
  aod_raster <- rast(file)
  gap_filled_aod_raster <- maiac_fill_gaps_complete(aod_raster)
 # plot(gap_filled_aod_raster)
  
  masked_aod <- mask(crop(gap_filled_aod_raster, CAbound), CAbound)
 # plot(masked_aod)
  #get date info
  date_info <- substr(file, 38, 45)
  
  unmasked_fname = paste(gap_filled_folder_path, date_info, "_", 'AOD', '_full_domain.tif', sep='')
  masked_fname = paste(gap_filled_folder_path, date_info, "_", 'AOD', '_CA_domain.tif', sep='')
  
  writeRaster(gap_filled_aod_raster, unmasked_fname, overwrite=TRUE)
  writeRaster(masked_aod, masked_fname, overwrite=TRUE)
  
  # file.remove(resampled_aod)
  #  file.remove(masked_aod)
  gc()
}

