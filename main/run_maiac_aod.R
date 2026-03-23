########################## LOAD REQUIRED PACKAGES ###################################
library(httr)
library(ncdf4)
library(terra)
library(curl)
library(tidyverse)
library(sf)

############################### TYPE IN PRODUCT NAME ##############################
product <- "MAIAC_AOD"

################ LOAD SUB-ROUTINES (CUSTOM FUNCTIONS) ################
project_dir <- "K:/scripts/MAIAC_AOD"

source(file.path(project_dir, "R", "AOD.average.orbits.R"))
source(file.path(project_dir, "R", "AOD.mosaic.R"))
source(file.path(project_dir, "R", "AOD.get.dates.R"))
source(file.path(project_dir, "R", "AOD.build.links.R"))
source("K:/scripts/MAIAC_AOD/config/credentials.R")


######################################################################################
################### / / / / USER INPUTS / / / / #####################################
######################################################################################

username <- EARTHDATA_USER
password <- EARTHDATA_PASS
######## NASA earthdata username and password
username <- "carbsatelliteprogram"
password <- "a1rquality.CA"


# determine home directory
home_dir <- path.expand("~")

# netrc path (Windows uses _netrc)
netrc_path <- file.path(home_dir, "_netrc")

# content of the file
netrc_contents <- paste(
  "machine urs.earthdata.nasa.gov",
  paste("login", username),
  paste("password", password),
  sep = "\n"
)

# write the file
writeLines(netrc_contents, netrc_path)

cat("Created netrc file at:\n", netrc_path, "\n")

Sys.setenv(NETRC = file.path(path.expand("~"), "_netrc"))
Sys.setenv(CURL_NETRC = "TRUE")

################# set directories #################
raw.dir   <- "K:/data/MAIAC_AOD/raw/"
out.dir   <- "K:/data/MAIAC_AOD/GeoTIFFs/2024_2025/"

if (!dir.exists(raw.dir)) dir.create(raw.dir, recursive = TRUE)
if (!dir.exists(out.dir)) dir.create(out.dir, recursive = TRUE)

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
############################# SPATIAL SETUP ##########################################
######################################################################################

# geographic extent used before Lambert reprojection
lat.bounds <- c(27, 46.5)
lon.bounds <- c(-132, -105)
extent_ll  <- ext(lon.bounds, lat.bounds)

# Lambert CRS
lambert_crs <- "+proj=lcc +lat_1=30 +lat_2=60 +lat_0=37 +lon_0=-120.5 +ellps=GRS80"

# fixed 1-km raster template
extent_lambert <- project(extent_ll, "+proj=longlat +datum=WGS84", lambert_crs)
fixed_raster <- rast(extent_lambert, res = c(1000, 1000), crs = lambert_crs)

# CA boundary
CAbound <- read_sf("K:/shapefiles/california-air-resources-board-air-basin-boundaries/CaAirBasin.shp") |>
  st_transform(lambert_crs)

######################################################################################
############################# HELPER FUNCTIONS #######################################
######################################################################################

# safer subset helper
safe_cut <- purrr::possibly(`[`, otherwise = NULL)

# gap-fill function on fixed 1-km raster
maiac_fill_gaps_complete <- function(x) {
  # Fill NA cells only using progressively larger moving windows
  fill1 <- terra::focal(x, w = 5,  fun = "mean", na.rm = TRUE, na.policy = "only")
  fill1[fill1 == 0] <- NA
  
  fill2 <- terra::focal(fill1, w = 9,  fun = "mean", na.rm = TRUE, na.policy = "only")
  fill2[fill2 == 0] <- NA
  
  fill3 <- terra::focal(fill2, w = 25, fun = "mean", na.rm = TRUE, na.policy = "only")
  fill3[fill3 == 0] <- NA
  
  return(fill3)
}

# processing function for one day's mosaicked raster
process_maiac_daily <- function(maiac_raster,
                                fixed_raster,
                                CAbound,
                                extent_ll,
                                lambert_crs,
                                do_gapfill = TRUE) {
  
  # project to lon/lat first, then crop to study extent
  maiac_geo <- terra::project(maiac_raster, "+proj=longlat +datum=WGS84")
  rast_filt <- terra::crop(maiac_geo, extent_ll)
  
  # project to Lambert
  rast_lambert <- terra::project(rast_filt, lambert_crs)
  
  # resample to fixed 1-km grid
  resampled <- terra::resample(rast_lambert, fixed_raster, method = "bilinear")
  
  # optional gap fill after resampling
  if (do_gapfill) {
    resampled <- maiac_fill_gaps_complete(resampled)
  }
  
  # CA-masked version
  masked <- terra::mask(terra::crop(resampled, CAbound), CAbound)
  
  list(
    full_domain = resampled,
    ca_domain   = masked
  )
}

######################################################################################
######################### BUILD LIST OF DATES ########################################
######################################################################################

dd <- get.dates(links, date.char.begin, date.char.end, date.format, raw.dir)
dates <- dd[[1]]
jday  <- dd[[2]]

dates <- dates[!is.na(jday)]
jday  <- jday[!is.na(jday)]

# convert julian day to YYYYMMDD
dates.conv <- as.character(as.Date(dates, format = date.format))
dates.conv <- paste0(substr(dates.conv, 1, 4),
                     substr(dates.conv, 6, 7),
                     substr(dates.conv, 9, 10))

######################################################################################
######################### BEGIN LOOP THROUGH EACH DAY ################################
######################################################################################
i = 1
for (i in seq_along(dates)) {
  
  cat("\n====================================================\n")
  cat("Processing date:", dates.conv[i], "\n")
  cat("====================================================\n")
  
  # build links for this date
  df <- build.links(links, jday[i], username, password, jday[i], raw.dir)
  raw.files <- as.character(df$raw.files)
  
  if (nrow(df) == 0) {
    cat("No files found for date:", dates.conv[i], "- skipping.\n")
    next
  }
  
  max_attempts <- 3
  attempt <- 1
  df$size.on.disk <- 0
  
  while (nrow(df) > 0 && attempt <= max_attempts) {
    cat("\nDownload attempt", attempt, "- files remaining:", nrow(df), "\n")
    
    for (j in seq_len(nrow(df))) {
      cat("Downloading:", df$raw.files[j], "\n")
      
      try(
        curl::curl_download(
          url = df$urls[[j]],
          destfile = df$raw.files[j],
          mode = "wb",
          handle = curl::new_handle(
            netrc = TRUE,
            followlocation = TRUE
          )
        ),
        silent = TRUE
      )
      
      df$size.on.disk[j] <- if (file.exists(df$raw.files[j])) {
        file.size(df$raw.files[j])
      } else {
        NA
      }
      
      cat("Expected:", df$size[j], "| Downloaded:", df$size.on.disk[j], "\n")
    }
    
    df <- df[is.na(df$size.on.disk) | df$size.on.disk < df$size, ]
    attempt <- attempt + 1
  }
  
  if (nrow(df) > 0) {
    print(df[, c("urls", "raw.files", "size", "size.on.disk")])
    stop("Some files failed to download correctly after max_attempts.")
  }
  # read tiles
  tiles <- purrr::map(raw.files, maiac_aod)
  tiles <- Filter(Negate(is.null), tiles)
  
  if (length(tiles) == 0) {
    cat("No valid tiles after reading raw files for:", dates.conv[i], "\n")
    file.remove(raw.files[file.exists(raw.files)])
    gc()
    next
  }
  
  # mosaic
  maiac <- maiac_mosaic(tiles)
  rm(tiles)
  gc()
  
  # resample + gap fill + CA mask
  out_rasters <- process_maiac_daily(
    maiac_raster = maiac,
    fixed_raster = fixed_raster,
    CAbound      = CAbound,
    extent_ll    = extent_ll,
    lambert_crs  = lambert_crs,
    do_gapfill   = TRUE
  )
  
  # output names
  unmasked_fname <- file.path(out.dir, paste0(dates.conv[i], "_AOD_full_domain.tif"))
  masked_fname   <- file.path(out.dir, paste0(dates.conv[i], "_AOD_CA_domain.tif"))
  
  cat("Writing unmasked raster:", unmasked_fname, "\n")
  terra::writeRaster(out_rasters$full_domain, unmasked_fname, overwrite = TRUE)
  
  cat("Writing masked raster:", masked_fname, "\n")
  terra::writeRaster(out_rasters$ca_domain, masked_fname, overwrite = TRUE)
  
  # cleanup
  file.remove(raw.files[file.exists(raw.files)])
  rm(df, raw.files, maiac, out_rasters)
  gc()
}

################################
#### New Loop try:
################################
i <- 1
cat("dates[i]:", dates[i], "\n")
cat("jday[i]:", jday[i], "\n")
cat("dates.conv[i]:", dates.conv[i], "\n")

df <- build.links(links, jday[i], username, password, jday[i], raw.dir)

print(df)
nrow(df)

head(df$urls)
head(df$raw.files)
head(df$size)

j <- 1

cat("URL:\n", df$urls[[j]], "\n")
cat("Destination:\n", df$raw.files[j], "\n")
cat("Expected size:\n", df$size[j], "\n")

j <- 1

res <- try(
  curl::curl_download(
    url = df$urls[[j]],
    destfile = df$raw.files[[j]],
    mode = "wb",
    handle = curl::new_handle(
      netrc = TRUE,
      followlocation = TRUE
    )
  ),
  silent = FALSE
)

file.info(df$raw.files[[j]])$size

for (i in seq_along(dates)) {
  
  cat("\n====================================================\n")
  cat("Processing date:", dates.conv[i], "\n")
  cat("====================================================\n")
  
  unmasked_fname <- file.path(out.dir, paste0(dates.conv[i], "_AOD_full_domain.tif"))
  masked_fname   <- file.path(out.dir, paste0(dates.conv[i], "_AOD_CA_domain.tif"))
  
  if (file.exists(unmasked_fname) && file.exists(masked_fname)) {
    cat("Outputs already exist for date:", dates.conv[i], "- skipping.\n")
    next
  }
  
  tryCatch({
    
    # build links for this date
    df <- build.links(links, jday[i], username, password, jday[i], raw.dir)
    
    if (nrow(df) == 0) {
      cat("No files found for date:", dates.conv[i], "- skipping.\n")
      next
    }
    
    # save full file list for later reading/cleanup
    all_raw_files <- as.character(df$raw.files)
    
    max_attempts <- 3
    attempt <- 1
    df$size.on.disk <- 0
    
    while (nrow(df) > 0 && attempt <= max_attempts) {
      cat("\nDownload attempt", attempt, "- files remaining:", nrow(df), "\n")
      
      for (j in seq_len(nrow(df))) {
        cat("Downloading:", df$raw.files[[j]], "\n")
        
        try(
          curl::curl_download(
            url = df$urls[[j]],
            destfile = df$raw.files[[j]],
            mode = "wb",
            handle = curl::new_handle(
              netrc = TRUE,
              followlocation = TRUE
            )
          ),
          silent = TRUE
        )
        
        df$size.on.disk[j] <- if (file.exists(df$raw.files[[j]])) {
          file.size(df$raw.files[[j]])
        } else {
          NA
        }
        
        cat("Expected:", df$size[j], "| Downloaded:", df$size.on.disk[j], "\n")
      }
      
      df <- df[is.na(df$size.on.disk) | df$size.on.disk < df$size, ]
      attempt <- attempt + 1
    }
    
    if (nrow(df) > 0) {
      print(df[, c("urls", "raw.files", "size", "size.on.disk")])
      stop("Some files failed to download correctly after max_attempts.")
    }
    
    # read tiles
    tiles <- purrr::map(all_raw_files, maiac_aod)
    tiles <- Filter(Negate(is.null), tiles)
    
    if (length(tiles) == 0) {
      cat("No valid tiles after reading raw files for:", dates.conv[i], "\n")
      file.remove(all_raw_files[file.exists(all_raw_files)])
      gc()
      next
    }
    
    # mosaic
    maiac <- maiac_mosaic(tiles)
    rm(tiles)
    gc()
    
    # resample + gap fill + CA mask
    out_rasters <- process_maiac_daily(
      maiac_raster = maiac,
      fixed_raster = fixed_raster,
      CAbound      = CAbound,
      extent_ll    = extent_ll,
      lambert_crs  = lambert_crs,
      do_gapfill   = TRUE
    )
    
    cat("Writing unmasked raster:", unmasked_fname, "\n")
    terra::writeRaster(out_rasters$full_domain, unmasked_fname, overwrite = TRUE)
    
    cat("Writing masked raster:", masked_fname, "\n")
    terra::writeRaster(out_rasters$ca_domain, masked_fname, overwrite = TRUE)
    
    # cleanup
    file.remove(all_raw_files[file.exists(all_raw_files)])
    rm(df, all_raw_files, maiac, out_rasters)
    gc()
    
  }, error = function(e) {
    cat("Error on date", dates.conv[i], ":", conditionMessage(e), "\n")
    
    # optional cleanup of partial files
    if (exists("all_raw_files")) {
      file.remove(all_raw_files[file.exists(all_raw_files)])
    }
    
    gc()
  })
}
