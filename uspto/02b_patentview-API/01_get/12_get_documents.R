library(httr)
library(jsonlite)
library(tidyr)
library(stringr)
source('00_config.R')

# Documentation: https://data.uspto.gov/apis/patent-file-wrapper
# Wrapper documents limit API is 1,200,000 / week
# Limits run from Sunday at midnight UTC

continuity_list <- readRDS(paste0(DATA_DIR,
                                  'data_raw/uspto/uspto_continuity.RDS'))
length(which(continuity_list == 'no record'))
no_records <- names(continuity_list[which(continuity_list == 'no record')])
continuity_list_records <- continuity_list[-which(continuity_list == 'no record')]

save_path <- paste0(DATA_DIR, 'data_raw/uspto/uspto_document_bags.RDS')

if(file.exists(save_path)){
  doc_bags <- readRDS(save_path)
} else {
  doc_bags <- NULL
}
# Get list of documents for each application ----

# Claude's function ----
fetch_documents <- function(row, api_key) {
  app_id  <- str_remove(row$application_id, "\\/")
  request <- paste0("https://api.uspto.gov/api/v1/patent/applications/", app_id, "/documents")
  
  max_retries <- 3
  retry_count <- 0
  
  Sys.sleep(runif(1, 0.3, 0.7))  # stagger workers slightly to avoid burst 429s
  
  while (retry_count <= max_retries) {
    doc_response <- tryCatch(
      VERB("GET", request, add_headers("x-api-key" = api_key), timeout(30)),
      error = \(e) list(status_code = 999)  # network error / timeout
    )
    
    status <- doc_response$status_code
    
    if (status == 200) {
      return(tryCatch(
        fromJSON(httr::content(doc_response, "text", encoding = "UTF-8")),
        error = \(e) "parse_error"
      ))
    } else if (status %in% c(403, 404)) {
      return("no_record")
    } else if (status == 429) {
      retry_count <- retry_count + 1
      wait <- 60 * retry_count  # progressive backoff: 60s, 120s, 180s
      cat("429 for", app_id, "- waiting", wait, "s (attempt", retry_count, ")\n")
      Sys.sleep(wait)
    } else if (status == 999) {
      retry_count <- retry_count + 1
      cat("Network error for", app_id, "- retrying (attempt", retry_count, ")\n")
      Sys.sleep(10 * retry_count)
    } else {
      cat("Unexpected status", status, "for app_id:", app_id, "\n")
      return(paste0("error_", status))
    }
  }
  
  return("timeout_rerun")  # exhausted retries
}

## Make a data frame from the continuity list
df <- data.frame('patent_id' = names(continuity_list_records),
                 'application_id' = purrr::map_chr(continuity_list_records, list("patentFileWrapperDataBag", "applicationNumberText")))

ids <- df$patent_id

## Loop over in batches, queryong only the remaining
n_to_fetch = 1000

## Set once
already_done <- names(doc_bags)
remaining_ids <- ids[!ids %in% already_done]

while(length(remaining_ids) > 0){
  
  if (length(remaining_ids) < n_to_fetch){
    s <- 1:length(remaining_ids)
  } else {
    s <- sample(length(remaining_ids), n_to_fetch, replace = F)
  }
  
  s_ids <- remaining_ids[s]
  
  # Run them all:
  sub_df <- df[df$patent_id %in% s_ids, ]
  
  doc_bag_results <- lapply(seq_len(nrow(sub_df)), function(i) {
    fetch_documents(sub_df[i, , drop = FALSE], api_key = ODP_KEY)
  })
  
  names(doc_bag_results) <- s_ids
  
  # Merge new results into existing (handles partial reruns)
  doc_bags <- c(doc_bags, doc_bag_results)
  saveRDS(doc_bags, save_path)
  print(paste("Chunk done and saved. ", round(Sys.time())))
  Sys.sleep(5)
  
  already_done <- names(doc_bags)
  remaining_ids <- ids[!ids %in% already_done]
}

## Check if there are re-runs needed
#reruns <- which(doc_bags[[2]] == "timeout, rerun") # iterating through these reruns
#
## Need to specify the re-run
#
## Get bags
#doc_bags_l <- list()
#for(i in 1:length(doc_bags)){
#  temp_list <- doc_bags[[i]]
#  temp_list <- temp_list[lengths(temp_list) != 1]
#  doc_bag_sp <- data.table::rbindlist(
#    lapply(temp_list, `[[`, "documentBag"),
#    idcol = "list_name"
#  )
#  colnames(doc_bag_sp)[1] <- "patent_id"
#  doc_bags_l[[i]] <- doc_bag_sp
#}
#
#
#names(doc_bags) <- classes
#saveRDS(doc_bags, paste0(DATA_DIR, 'patent_bargain/doc_bags_multi_cpc.RDS'))
#
#
#