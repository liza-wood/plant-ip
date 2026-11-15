library(httr)
library(jsonlite)
library(tidyr)
library(stringr)
source('00_config.R')

# Documentation: https://data.uspto.gov/apis/patent-file-wrapper
# Wrapper documents limit API is 1,200,000 / week
# Limits run from Sunday at midnight UTC

continuity_list <- readRDS(paste0(DATA_DIR,
                                  'data_raw/uspto/continuity_list.RDS'))
length(which(continuity_list == 'no record'))
table(lengths(continuity_list))
no_records <- names(continuity_list[which(continuity_list == 'no record')])
continuity_list_records <- continuity_list[-which(continuity_list == 'no record')]

df_has_records <- df[df$has_odp_record == T,]
classes <- c("A01H6", # baseline angiosperms
             "A61K36", "A61K38", 
             "A61K39", # pharma
             "A01N25", # pesticides 
             "B64G1", # spaceships
             "C04B7", # cements
             "H10F10", # photo-voltaics
             "A01H5") 

df_list <- list()
for(i in 1:length(classes)){
  if(i == 1){
    df_list[[i]] <- df
  } else {
    temp_df <- readRDS(paste0(DATA_DIR, 'patent_bargain/other_cpc_patents/',
                            classes[i], '.RDS'))
    temp_df <- unnest(temp_df, application)
    # 2001 is the date, theoretically
    temp_df <- temp_df[lubridate::year(temp_df$patent_date) >= 1999,]
    df_list[[i]] <- temp_df
  }
}

a01h6_l <- readRDS(paste0(DATA_DIR, 'patent_bargain/doc_list.RDS'))

save_path <- paste0(DATA_DIR, 'patent_bargain/doc_list_multi_cpc2.RDS')
#doc_lists <- vector("list", length(df_list))
#doc_lists[[1]] <- a01h6_l
#saveRDS(doc_lists, save_path)

doc_lists <- readRDS(save_path)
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


# lapply ----
n_to_fetch = 10000

for (j in seq_along(df_list)) {
  if(j == 1) { next }
  temp_df <- df_list[[j]]
  # Skip already-completed entries
  already_done <- names(doc_lists[[j]])
  remaining_df <- temp_df[!temp_df$patent_id %in% already_done, ]
  
  if (nrow(remaining_df) == 0) {
    cat("Chunk", j, "already complete, skipping.\n")
    next
  } else if (nrow(remaining_df) < n_to_fetch){
    s <- 1:nrow(remaining_df)
  } else {
    s <- sample(nrow(remaining_df), n_to_fetch, replace = F)
  }
  
  s_ids <- remaining_df$patent_id[s]
  
  cat("Chunk", j, "| fetching", nrow(remaining_df))
  

  new_results <- apply(remaining_df[remaining_df$patent_id %in% s_ids,],
                       1, fetch_documents, api_key = ODP_KEY)
  names(new_results) <- s_ids
  
  # Merge new results into existing (handles partial reruns)
  doc_lists[[j]] <- c(doc_lists[[j]], new_results)
  
  saveRDS(doc_lists, save_path)
  print(paste("Chunk", j, "done and saved. ", round(Sys.time())))
}


# Read in ----
doc_lists <- readRDS(paste0(DATA_DIR, 
                            'patent_bargain/doc_list_multi_cpc2.RDS'))

# Check if there are re-runs needed
reruns <- which(doc_lists[[2]] == "timeout, rerun") # iterating through these reruns

# Need to specify the re-run

# Get bags
doc_bags <- list()
for(i in 1:length(doc_lists)){
  temp_list <- doc_lists[[i]]
  temp_list <- temp_list[lengths(temp_list) != 1]
  doc_bag <- data.table::rbindlist(
    lapply(temp_list, `[[`, "documentBag"),
    idcol = "list_name"
  )
  colnames(doc_bag)[1] <- "patent_id"
  doc_bags[[i]] <- doc_bag
}

table(doc_bag$documentCode)
library(tidyverse)
type_count <- doc_bag %>% 
  group_by(documentCode) %>% 
  count() %>% 
  arrange(-n)


names(doc_bags) <- classes
saveRDS(doc_bags, paste0(DATA_DIR, 'patent_bargain/doc_bags_multi_cpc.RDS'))


