library(patentsview)
library(jsonlite)
library(httr)
library(stringr)
source('keys.R')
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')

patents_mult_cpc <- tidyr::unnest(uspto, cpc_current, keep_empty = T)
# Keep only the A01H6 or A01H5 classes
ids <- unique(patents_mult_cpc$cpc_group_id[!is.na(patents_mult_cpc$cpc_group_id) &
                                              str_detect(patents_mult_cpc$cpc_group_id, 'A01H6|A01H5')])

url_base <- 'https://search.patentsview.org/api/v1/cpc_group/?q='

fields <- '&f=["cpc_group_id","cpc_group_title"]'
nresponse <- '&o={"size":1000}'

query_batches <- list()
start <- 1
size <- 20 
n_iter <- ceiling(length(ids)/size)
for(i in 1:n_iter){
  if(n_iter > 45){
    if(i %in% seq(45, n_iter, by = 45)) {Sys.sleep(60)} # Maximum queries per minute is 45
  }
  if(i == n_iter){
    query <- with_qfuns(eq(cpc_group_id = ids[start:length(ids)])) # edit here
  } else {
    query <- with_qfuns(eq(cpc_group_id = ids[start:(start+(size-1))])) # edit here
  }
  query <- toJSON(query, auto_unbox = TRUE)
  url <- paste0(url_base,
                query, fields, nresponse)
  response <- VERB("GET", url, 
                   add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                   encode = 'json')
  response <- fromJSON(httr::content(response, "text")) 
  print(paste("Iteration", i, "has", response$total_hits, "total hits"))
  query_batches[[i]] <- response$cpc_groups # edit here
  start = start + size
}

cpc_groups <- data.table::rbindlist(query_batches)
saveRDS(cpc_groups, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_cpc_groups_raw.RDS')
  
  
  
  