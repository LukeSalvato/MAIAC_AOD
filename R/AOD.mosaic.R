####### function to mosaic tiles #####
maiac_mosaic <- function(tiles) {
  
  
  purrr::reduce(tiles, terra::mosaic, fun = "mean")
  
}