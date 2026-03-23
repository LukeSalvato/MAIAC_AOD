# Define source and destination folders
source_folder <- "K:/data/MAIAC_AOD/GeoTIFFs"
destination_folder <- "K:/data/MAIAC_AOD/GeoTIFFs/old"

# Get list of files in source folder
files <- list.files(source_folder, pattern = "\\.tif$", full.names = TRUE)




  for (file in files) {
    destination_file <- file.path(destination_folder, basename(file))
    
    # Move file
    file.rename(file, destination_file)
    
    # Print status
    cat("Moved", file, "to", destination_file, "\n")
  }
