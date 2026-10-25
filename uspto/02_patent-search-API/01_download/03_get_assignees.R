library(patentsview)
library(jsonlite)
library(httr)
source('keys.R')
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')

patents_mult_assignee <- tidyr::unnest(uspto, assignees, keep_empty = T)
patents_mult_assignee$assignee_basename <- basename(patents_mult_assignee$assignee)
ids <- unique(patents_mult_assignee$assignee_basename[!is.na(patents_mult_assignee$assignee)])

url_base <- 'https://search.patentsview.org/api/v1/assignee/?q='

fields <- '&f=["assignee_id","assignee_organization","assignee_individual_name_first","assignee_individual_name_last","assignee_type","assignee_lastknown_country","assignee_lastknown_state","assignee_lastknown_longitude","assignee_lastknown_latitude","assignee_num_patents"]' 
nresponse <- '&o={"size":1000}'

query_batches <- list()
start <- 1
size <- 20 
n_iter <- ceiling(length(ids)/size)
for(i in 1:n_iter){
  if(i %in% seq(45, n_iter, by = 45)) {Sys.sleep(60)} # Maximum queries per minute is 45
  if(i == n_iter){
    query <- with_qfuns(eq(assignee_id = ids[start:length(ids)])) # edit here
  } else {
    query <- with_qfuns(eq(assignee_id = ids[start:(start+(size-1))])) # edit here
  }
  query <- toJSON(query, auto_unbox = TRUE)
  url <- paste0(url_base,
                query, fields, nresponse)
  response <- VERB("GET", url, 
                   add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                   encode = 'json')
  response <- fromJSON(httr::content(response, "text")) 
  print(paste("Iteration", i, "has", response$total_hits, "total hits"))
  query_batches[[i]] <- response$assignees # edit here
  start = start + size
}

assignees <- data.table::rbindlist(query_batches)
saveRDS(assignees, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_assignees_raw.RDS')
