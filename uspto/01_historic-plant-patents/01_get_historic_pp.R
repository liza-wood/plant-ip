# Source in the config to set DATA_DIR
source('00_config.R')

library(dplyr)
library(stringr)
library(rvest)
library(xml2)

# 1. Identify the names based on lists (not including descriptions) ----
url <- "https://historicip.com/patents/plants/plants.htm"
df_pp <- data.frame()
# pages will increase, but I only grab the first ones that get to 1976
pages <- 4500/100
for (i in 1:round(pages)){
  if(i != 1){
    url <- paste0("https://historicip.com/patents/plants/plants", i-1, ".htm")
  }
  page <- read_html(url)
  tbl <- xml_find_all(page, '//td') %>% 
    html_text()
  rows <- seq(1, length(tbl), by = 6)
  df <- data.frame("id" = tbl[rows],
                   "issue_date" = tbl[rows+1],
                   "filing_date" = tbl[rows+2],
                   "title" = tbl[rows+3],
                   "classifications" = tbl[rows+4],
                   "class_description" = tbl[rows+5])
  df_pp <- rbind(df_pp, df)
}

df_pp <- df_pp[lubridate::year(df_pp$issue_date) <= 1976, ]
df_pp$id <- str_remove(df_pp$id, ',')
edible <- df_pp[str_detect(df_pp$class_description, "fruit|nut|vegetable"),]
edible$title[edible$title == "Plant"] <- "Peach"
edible$title <- str_remove_all(edible$title, "[Pp]lants?|[Tt]rees?")
edible$title <- str_squish(trimws(tools::toTitleCase(edible$title)))
sort(unique(edible$title))

saveRDS(edible, paste0(DATA_DIR, 'data_raw/uspto/historic/historic_crop_list.RDS'))

