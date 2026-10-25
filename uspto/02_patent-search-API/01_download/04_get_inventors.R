library(patentsview)
library(jsonlite)
library(httr)
source('keys.R')
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')

patents_mult_inventors <- tidyr::unnest(uspto, inventors, keep_empty = T)
patents_mult_inventors$inventor_basename <- basename(patents_mult_inventors$inventor)
ids <- unique(patents_mult_inventors$inventor_basename[!is.na(patents_mult_inventors$inventor)])

url_base <- 'https://search.patentsview.org/api/v1/inventor/?q='

fields <- '&f=["inventor_id","inventor_name_first","inventor_name_last","inventor_gender_code","inventor_lastknown_country","inventor_lastknown_state","inventor_lastknown_longitude","inventor_lastknown_latitude"]' 
nresponse <- '&o={"size":1000}'

query_batches <- list()
start <- 1
size <- 20 
n_iter <- ceiling(length(ids)/size)
for(i in 1:n_iter){
  if(i %in% seq(45, n_iter, by = 45)) {Sys.sleep(60)} # Maximum queries per minute is 45
  if(i == n_iter){
    query <- with_qfuns(eq(inventor_id = ids[start:length(ids)])) # edit here
  } else {
    query <- with_qfuns(eq(inventor_id = ids[start:(start+(size-1))])) # edit here
  }
  query <- toJSON(query, auto_unbox = TRUE)
  url <- paste0(url_base,
                query, fields, nresponse)
  response <- VERB("GET", url, 
                   add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                   encode = 'json')
  response <- fromJSON(httr::content(response, "text")) 
  print(paste("Iteration", i, "has", response$total_hits, "total hits"))
  query_batches[[i]] <- response$inventors # edit here
  start = start + size
}

inventors <- data.table::rbindlist(query_batches)
saveRDS(inventors, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_inventors_raw.RDS')
