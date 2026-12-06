source('00_config.R')

pvp <- readxl::read_xlsx(paste0(DATA_DIR, 'data_raw/pvp/PVPOApplicationStatus.xlsx'))
colnames(pvp)[1] <- "id"
dest_dir <- paste0(DATA_DIR,'data_raw/pvp/pvp_pdfs/')

for(i in 1:nrow(pvp)){
  id <- pvp$id[i]
  # ID needs to be 9 characters. If not, add leading zeros
  if(nchar(id) < 10){
    add_zero <- 9-nchar(id)
    id <- paste0(paste(rep("0", add_zero), collapse = ""), id)
  }
  # Skip if in dest_dir
  if(id %in% gsub("\\.pdf", "", list.files(dest_dir))) { next }
  tryCatch({
    download.file(paste0("https://apps.ams.usda.gov/CMS//AdobeImages/", 
                         id, ".pdf"), 
                  destfile = paste0(dest_dir, id, '.pdf'))
    sleep_time = sample(seq(1, 5, .2), 1)
    print(paste("Sleeping for", sleep_time))
    Sys.sleep(sleep_time)
  }, error = function(e) {
    print(paste("Failed to download", id, "- Error:", e$message))
  })
}



