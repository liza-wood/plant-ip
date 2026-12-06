library(httr)
library(jsonlite)

# Documentation: https://data.uspto.gov/apis/patent-file-wrapper
# Wrapper documents limit API is 1,200,000 / week
# Limits run from Sunday at midnight UTC

df <- read.csv(paste0(DATA_DIR, 'patent_bargain/patent_has_odp_record.csv'))
df_has_records <- df[df$has_odp_record == T,]
classes <- c("A01H6", # baseline angiosperms
             "A61K36", "A61K38", "A61K39", # pharma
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

save_path <- paste0(DATA_DIR, 'patent_bargain/transaction_list_multi_cpc.RDS')
#trans_lists <- vector("list", length(df_list))

trans_lists <- readRDS(save_path)

fetch_transactions <- function(row, api_key) {
  app_id  <- str_remove(row$application_id, "\\/")
  request <- paste0("https://api.uspto.gov/api/v1/patent/applications/", app_id, "/transactions")
  
  max_retries <- 3
  retry_count <- 0
  
  Sys.sleep(runif(1, 0.3, 0.7))  # stagger workers slightly to avoid burst 429s
  
  while (retry_count <= max_retries) {
    trans_response <- tryCatch(
      VERB("GET", request, add_headers("x-api-key" = api_key), timeout(30)),
      error = \(e) list(status_code = 999)  # network error / timeout
    )
    
    status <- trans_response$status_code
    
    if (status == 200) {
      return(tryCatch(
        fromJSON(httr::content(trans_response, "text", encoding = "UTF-8")),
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

n_to_fetch = 13000
for (j in seq_along(df_list)) {
  temp_df <- df_list[[j]]
  # Skip already-completed entries
  already_done <- names(trans_lists[[j]])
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
  
  work_on <- remaining_df[remaining_df$patent_id %in% s_ids,]
  
  new_results <- list()
  for(i in 1:nrow(work_on)){
    new_row <- fetch_transactions(work_on[i,], api_key = ODP_KEY)
    new_results[[i]] <- new_row
  }
  names(new_results) <- s_ids
  
  # Merge new results into existing (handles partial reruns)
  trans_lists[[j]] <- c(trans_lists[[j]], new_results)
  
  saveRDS(trans_lists, save_path)
  print(paste("Chunk", j, "done and saved. ", round(Sys.time())))
}


trans_bags <- list()
for(i in 1:length(doc_lists)){
  temp_list <- trans_lists[[i]]
  temp_list <- temp_list[lengths(temp_list) != 1]
  trans_bag <- data.table::rbindlist(
    lapply(temp_list, `[[`, "patentFileWrapperDataBag"),
    idcol = "list_name"
  )
  trans_bag <- tidyr::unnest(trans_bag, eventDataBag)
  colnames(trans_bag)[1] <- "patent_id"
  trans_bags[[i]] <- trans_bag
}

names(trans_bags) <- classes
saveRDS(trans_bags, paste0(DATA_DIR, 'patent_bargain/trans_bags_multi_cpc.RDS'))

