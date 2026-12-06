library(stringr)
library(rvest)
library(xml2)
library(stringr)
library(data.table)
dt <- readRDS(paste0(DATA_DIR, "data_raw/grin/grin_db_cut.RDS"))

# Pull out names
dt$accession_id <- trimws(str_extract(dt$heading, '(?<=Details for:)(\\w|\\s)*(?=,)'))

# Identify year
dt$year <- as.numeric(str_extract(dt$date_received, '\\d{4}'))
table(is.na(dt$year))
table(dt$year)
dt$date_received[dt$year == 1813]
dt$accession[dt$year == 1813]
dt$date_received[dt$year == 1821]
dt$accession[dt$year == 1821]
dt <- dt[dt$year > 1800,]

# Not using extratc_all for now
dt$origin_general <- str_extract(dt$origin, "Developed")
table(dt$origin_general)
table(is.na(dt$origin_general))


# Choose only those that have been worked on
dtdev <- dt[dt$origin_general == "Developed" & !is.na(dt$origin_general),] # 148k

table(dt$improvement_status)
table(dtdev$improvement_status)

css_text <- c("#MainContent_ctrlSum_lblLifeForm", # Can help me identify if tree of not?
              "#MainContent_ctrlHistory_pnlDeveloped a", # Developers
              "#MainContent_ctrlHistory_pnlDeveloped li", # Developers link
              "#MainContent_ctrlHistory_pnlDeveloped .panel-body", # as a backup, the whole panel text
              "#MainContent_ctrlNarrative_lblNarrative", # Narrative 
              "#MainContent_ctrlIPR_pnlIPR .panel-body" # All IPR?
) 

base <- "https://npgsweb.ars-grin.gov/gringlobal/accessiondetail?id="
ids <- sort(dtdev$accession)
short_list <- list()
# This comes if too long
short_list <- readRDS("~/OneDrive - University of Exeter/data/grin/grin_db_l_developed.RDS") 

text.l <- list()

for(i in 108931:length(ids)){ # length(ids)
  if(ids[i] %in% names(short_list)) { next }
  Sys.sleep(.4)
  url <- tryCatch(read_html(paste0(base, ids[i])),error = function(e) NULL)
  Sys.sleep(.4)
  if(is.null(url)) {
    Sys.sleep(1)
    url <- tryCatch(read_html(paste0(base, ids[i])),error = function(e) NULL)
    Sys.sleep(1)
  }
  # Extracting each item in CSS text
  for(j in css_text){
    if(j == "#MainContent_ctrlHistory_pnlDeveloped a"){
      text.l[[j]] <- url %>% 
        html_nodes(css = j) %>%
        html_attr("href") %>% 
        trimws()
    } else {
      text.l[[j]] <- url %>% 
        html_nodes(css = j) %>% 
        html_text() %>% 
        trimws()
    }
  }
  
  # Remove the link that is to a map location
  if(length(text.l$`#MainContent_ctrlHistory_pnlDeveloped a`) != 0){
    if(TRUE %in% str_detect(text.l$`#MainContent_ctrlHistory_pnlDeveloped a`, 'maps.aspx')){
      text.l$`#MainContent_ctrlHistory_pnlDeveloped a` <- text.l$`#MainContent_ctrlHistory_pnlDeveloped a`[-which(str_detect(text.l$`#MainContent_ctrlHistory_pnlDeveloped a`, 'maps.aspx'))]
    }
  }
  text.l[[length(css_text) + 1]] <- ids[i]
  names(text.l)[[length(css_text) + 1]] <- "accession"
  
  short_list[[length(short_list)+1]] <- text.l
  names(short_list)[[length(short_list)]] <- ids[i]
  # Save every 1,000 runs, about every 1.5 hours
  if(i %in% seq(1000, 150000, by = 1000)){
    saveRDS(short_list, "~/OneDrive - University of Exeter/data/grin/grin_db_l_developed.RDS")
    print(paste("Saving after at:", i, Sys.time()))
  }
}

saveRDS(short_list, "~/OneDrive - University of Exeter/data/grin/grin_db_l_developed.RDS")
