# full text API is behind, so use this:
# https://patentsview.org/download/claims
# https://patentsview.org/download/detail_desc_text
# https://patentsview.org/download/brf_sum_text

library(stringr)
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')

# Claims ----
## Download from patent website, should only need to do this once ----
dir <- "~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto_claims/"
url_fls <- paste0("https://s3.amazonaws.com/data.patentsview.org/claims/g_claims_", 1976:2024, ".tsv.zip")
names <- paste0('g_claims_', 1976:2024)

options(timeout=1200)
for(i in 1:length(url_fls)){
  if(!(basename(url_fls[i]) %in% list.files(dir))){
    download.file(url_fls[i], 
                  destfile = paste0(dir, names[i], ".tsv.zip"))
  }
  if(!(str_remove(basename(url_fls[i]),"\\.zip") %in% list.files(dir))){
    unzip(paste0(dir, basename(url_fls[i])), exdir = dir)
  }
}

## Match to patent id ----
all_fls <- list.files(dir, full.names = T)
tsv_fls <- all_fls[which(str_detect(all_fls, 'tsv$'))]

plant_claims <- list()
for(i in 1:length(tsv_fls)){
  claims <- read.delim(tsv_fls[i])
  plant_claims[[i]] <- claims[claims$patent_id %in% uspto$patent_id,]
}

claims_df <- data.table::rbindlist(plant_claims)

saveRDS(claims_df, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_claims.RDS')

# Brief summary text ----
## Downloaded from patent website, should only need to do this once ----

dir <- "~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto_briefsummary/"
url_fls <- paste0("https://s3.amazonaws.com/data.patentsview.org/brief-summary-text/g_brf_sum_text_", 1976:2024, ".tsv.zip")
names <- paste0('g_brf_sum_text_', 1976:2024)

options(timeout=1200)
for(i in 1:length(url_fls)){
  if(!(basename(url_fls[i]) %in% list.files(dir))){
    download.file(url_fls[i], 
                  destfile = paste0(dir, names[i], ".tsv.zip"))
  }
  if(!(str_remove(basename(url_fls[i]),"\\.zip") %in% list.files(dir))){
    unzip(paste0(dir, basename(url_fls[i])), exdir = dir)
  }
}

## Match to patent id ----
all_fls <- list.files(dir, full.names = T)
tsv_fls <- all_fls[which(str_detect(all_fls, 'tsv$'))]

plant_brf_sum <- list()
for(i in 1:length(tsv_fls)){
  brf_sum <- read.delim(tsv_fls[i])
  plant_brf_sum[[i]] <-  brf_sum[brf_sum$patent_id %in% uspto$patent_id,]
}

brf_sum_df <- data.table::rbindlist(plant_brf_sum)

saveRDS(brf_sum_df, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_brf_sum.RDS')

# Full text
## Downloaded from patent website, once ----
dir <- "~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto_fulltext/"
url_fls <- paste0("https://s3.amazonaws.com/data.patentsview.org/detail-description-text/g_detail_desc_text_", 1976:2024, ".tsv.zip")
names <- paste0('g_detail_desc_text_', 1976:2024)

options(timeout=12000)
for(i in 1:length(url_fls)){
  if(!(basename(url_fls[i]) %in% list.files(dir))){
    download.file(url_fls[i], 
                  destfile = paste0(dir, names[i], ".tsv.zip"))
  }
  if(!(str_remove(basename(url_fls[i]),"\\.zip") %in% list.files(dir))){
    unzip(paste0(dir, basename(url_fls[i])), exdir = dir)
  }
}

## Match to patent id ----
all_fls <- list.files(dir, full.names = T)
tsv_fls <- all_fls[which(str_detect(all_fls, 'tsv$'))]

# This hit a vector memory max at 38, which is 2013 I am not sure if it just cannot handle the whole file?
# It just can't seem to read the whole tsv
mem.maxVSize(vsize = 100000)
plant_text <- list()
for(i in 1:length(tsv_fls)){ # 
  text <- read.delim(tsv_fls[i])
  plant_text[[i]] <- text[text$patent_id %in% uspto$patent_id,]
}

text_df <- data.table::rbindlist(plant_text)
saveRDS(text_df, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_fulltext.RDS')

