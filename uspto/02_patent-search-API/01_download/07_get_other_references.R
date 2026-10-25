library(patentsview)
library(jsonlite)
library(httr)
source('keys.R')
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')

ids <- uspto$patent_id
url_base <- 'https://search.patentsview.org/api/v1/patent/other_reference/?q='

nresponse <- '&o={"size":1000}'
start <- 1
size <- 20 
n_iter <- ceiling(length(ids)/size)
query_batches <- list()
for(i in 1:n_iter){
  if(i %in% seq(30, n_iter, by = 30)) {Sys.sleep(60)} # Maximum queries per minute is 45
  if(i == n_iter){
    query <- with_qfuns(eq(patent_id = ids[start:length(ids)]))
  } else {
    query <- with_qfuns(eq(patent_id = ids[start:(start+(size-1))]))
  }
  query <- toJSON(query, auto_unbox = TRUE)
  url <- paste0(url_base,
                query, nresponse)
  response <- VERB("GET", url, 
                   add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                   encode = 'json')
  response <- fromJSON(httr::content(response, "text")) 
  print(paste("Iteration", i, "has", response$total_hits, "total hits"))
  query_batches[[i]] <- response$other_references
  start = start + size
}


other_references <- data.table::rbindlist(query_batches)
saveRDS(other_references, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_other_references.RDS')
