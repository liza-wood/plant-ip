library(httr)
library(jsonlite)
# Documentation: https://data.uspto.gov/apis/patent-file-wrapper
source('00_config.R')
library(dplyr)
# Download USPTO PDFs ----
df <- readRDS(paste0(DATA_DIR, 'data_raw/uspto/uspto_raw.RDS'))
df <- tidyr::unnest(df, application, keep_empty = T)
df <- df[, c('patent_id', 'application_id')]
# Limits run from Sunday at midnight UTC
# Wrapper documents API is 1,200,000 / week

continuity_list <- vector("list", nrow(df))
for(i in 1:nrow(df)){
  # No stated rate limit per minute but I get 429 status codes from 
  # time to time, so slowing down
  if(df$patent_id[i] %in% names(continuity_list)) { next }
  Sys.sleep(.5)
  app_id = df$application_id[i]
  app_id = stringr::str_remove(app_id, "\\/")
  
  request = paste0("https://api.uspto.gov/api/v1/patent/applications/", 
                   app_id, "/continuity")
  cont_response <- VERB("GET", request, add_headers("x-api-key" = ODP_KEY))
  names(continuity_list)[i] <- df$patent_id[i]
  if(cont_response$status_code == 404) { 
    # Filewrapper only has documents from "published patent applications and 
    # issued patent data filed after January 1, 2001."
    # This means the first ~1000 do not have records
    continuity_list[[i]] <- 'no record'
  } else if(cont_response$status_code == 200){
      cont_response <- fromJSON(httr::content(cont_response, "text")) 
      continuity_list[[i]] <- cont_response
  } else if(cont_response$status_code == 429){
    print(paste("Timeout code 429, app ID:", app_id))
    continuity_list[[i]] <- 'timeout, rerun'
    Sys.sleep(60)
  } else {
    print(paste("Has different code, app ID:", app_id, "i = ", i, "code status",
                cont_response$status_code))
    continuity_list[[i]] <- 'different code'
  }
}

which(continuity_list == "different code")
reruns <- which(continuity_list == "timeout, rerun")

for(i in reruns){
  patent_id = names(continuity_list)[[i]]
  Sys.sleep(1)
  app_id = df$application_id[df$patent_id == patent_id]
  app_id = stringr::str_remove(app_id, "\\/")
  
  request = paste0("https://api.uspto.gov/api/v1/patent/applications/", 
                   app_id, "/continuity")
  cont_response <- VERB("GET", request, add_headers("x-api-key" = ODP_KEY))
  if(cont_response$status_code == 404) { 
    # Filewrapper only has documents from "published patent applications and 
    # issued patent data filed after January 1, 2001."
    # This means the first ~1000 do not have records
    continuity_list[[i]] <- 'no record'
  } else if(cont_response$status_code == 200){
    cont_response <- fromJSON(httr::content(cont_response, "text")) 
    continuity_list[[i]] <- cont_response
  } else if(cont_response$status_code == 429){
    print(paste("Timeout code 429, app ID:", app_id))
    continuity_list[[i]] <- 'timeout, rerun'
    Sys.sleep(60)
  } else {
    print(paste("Has different code, app ID:", app_id, "i = ", i, "code status",
                cont_response$status_code))
    continuity_list[[i]] <- 'different code'
  }
}

saveRDS(continuity_list, paste0(DATA_DIR,
                                'data_raw/uspto/continuity_list.RDS'))


