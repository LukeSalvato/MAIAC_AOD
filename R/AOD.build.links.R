build.links <- function(links, date., username, password, jday., raw.dir){
  
  #links
  #i = 12
  #date. = dates[i]
  ##### pull out relevant links for selected day ####
  # sublinks <- links[which(grepl(date., links))]
   #sublinks <- links[which(grepl(dates[12], links))]
   #sublinks12 <- links[which(grepl(paste0("lp-prod-protected/MCD19A2.061/MCD19A2.A", dates[12]), links))]
   #sublinks13 <- links[which(grepl(paste0("lp-prod-protected/MCD19A2.061/MCD19A2.A", dates[13]), links))]
  sublinks <- links[which(grepl(paste0("lp-prod-protected/MCD19A2.061/MCD19A2.A", date.), links))]
  
  ##### build download url with username and password
  urls <- str_remove(sublinks, "https://")
  urls <- paste("https://", username, ":", password, "@", urls, sep="")
  
  #### build raw file naming for download path
  raw.files <- paste(raw.dir, jday., "_", seq(1:length(urls)),".hdf",sep="")
  
  
  ###### build a dataframe that includes the expected file size as a variable. This will be used to check if the downloads completed
  size <- lapply(urls, function(x){httr::headers(HEAD(x))[["Content-Length"]]})
  df <- as.data.frame(cbind(urls, raw.files, size))
  df$size <- as.numeric(df$size)
  df$size.on.disk <- 0
  
  
  df <- df[df$size>2000,]
  return(df)
}

