source('00_config.R')
library(dplyr)
# Download USPTO PDFs ----
uspto <- readRDS(paste0(DATA_DIR, 'plant_ip/data_raw/uspto/uspto_raw.RDS')) |> 
  filter(patent_type == 'utility')
uspto <- uspto['patent_id']
dest_dir <- paste0(DATA_DIR, '~/Dropbox/plant_ip/data_raw/uspto/uspto_pdfs/')

# this needs to be refreshed, go to basic patent search, open a pdf, then grab the token from the URL
# https://ppubs.uspto.gov/basic/
request_token = 'eyJzdWIiOiIwMmU0OGZlYS1jYjQ2LTRlN2EtOGM3My1iMjg3MjE0YzkxYjIiLCJ2ZXIiOiI4MmExZWRiNC05ZGM0LTRjNzMtOTJhYy1jNjE0ZGEzZmRmMTYiLCJleHAiOjB9'
for(i in 1:nrow(uspto)){
  if(i == 1){
    print(paste("Start time:", Sys.time()))
  }
  id <- uspto$patent_id[i]
  # Skip if already in downloaded
  if(id %in% gsub("\\.pdf", "", list.files(dest_dir))) { next }
  print(paste("Downloading number:", i))
  url <- paste0("https://ppubs.uspto.gov/api/pdf/downloadPdf/US-", id, "-A?source=USPAT&requestToken=", request_token)
  tryCatch(
    download.file(url, destfile = paste0(dest_dir, id, '.pdf')),
    error = function(e) {
      print(paste("404 for", id, "- retrying with -B1"))
      tryCatch(
        download.file(sub("-A\\?", "-B1?", url), destfile = paste0(dest_dir, id, '.pdf')),
        error = function(e2) {
          print(paste("404 for", id, "- retrying with -B2"))
          tryCatch(
            download.file(sub("-A\\?", "-B2?", url), destfile = paste0(dest_dir, id, '.pdf')),
            error = function(e3) {
              print(paste("404 for", id, "- skipping"))
            }
          )
        }
      )
    }
  )
  sleep_time = sample(seq(5, 30, .2), 1)
  print(paste("Sleeping for", sleep_time))
  Sys.sleep(sleep_time)
}

# Get the data 
pdfs <- list.files(paste0(DATA_DIR, "~/Dropbox/plant_ip/data_raw/uspto/uspto_pdfs"), 
                   full.names = T)