deposits <- readRDS('~/OneDrive - University of Exeter/data/grin/developed_deposits.RDS')
jpr <- deposits[str_detect(deposits$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 'Journal of Plant Registration'),]
# Journal of Plant Registration. GP-1030, WHEAT. Issued: 01 Sep 2018. Venegas, J. P., R. A. Graybosch, P. S. Baenziger, G. H. Bai, & P. St. Amand. 2018. Registration of Great Plains adapted reduced phytate winter wheat germplasm. J. Pl. Registr. 12(3):405.

jpr$doi <- trimws(str_extract(jpr$`#MainContent_ctrlIPR_pnlIPR .panel-body`, '(?<=DOI:).*'))
jpr$doi <- str_remove(jpr$doi, '\\.$')
jpr$doi <- ifelse(str_detect(jpr$doi, '^https'), str_remove(jpr$doi, 'https\\:\\/\\/doi\\.org\\/'), jpr$doi)
jpr$doi[jpr$doi == "10.1002/plr2.20399https://doi.org/10.1002/plr2.20399" & !is.na(jpr$doi)] <- "10.1002/plr2.20399"
jpr$title <- str_extract(jpr$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 
                         "(Registration|Release) [Oo]f .*(?= J\\. Pl\\. Registr\\.)")
# Title, but allowing for things like L.) to be in the middle of the title because scientific name
jpr$title <- ifelse(is.na(jpr$title),
                    str_extract(jpr$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 
                            "[A-Za-z0-9,;:\\-\\s\\[\\]\\(\\)‘’\\'“”]*(L\\.\\))?[A-Za-z0-9,;:\\-\\s\\[\\]\\(\\)‘’\\'“”]*\\.](?= J\\. Pl\\. Registr\\.)"), jpr$title)
jpr$title <- trimws(jpr$title)

jpr$bib <- str_extract(jpr$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 
                            "(?<=J\\. Pl\\. Registr\\.).*")
jpr$bib <- str_remove(jpr$bib, "DOI.*")
jpr$volume <- str_extract(jpr$bib, "\\d{1,2}(?=\\()")                       
jpr$issue <- str_extract(jpr$bib, "(?<=\\()\\d{1,2}(?=\\))")  
jpr$page <- str_extract(jpr$bib, "(?<=\\:)\\d{1,3}(?=\\.)")  


jpr$reg_number <- trimws(str_extract(jpr$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 
                              "(?<=Journal of Plant Registration\\.).*(?=,)"))
jpr$reg_number[jpr$reg_number == "GS-4, MILLET"] <- "GS-4"
jpr$reg_number[jpr$accession == 1699852] <- "PI 642421 MAP"
jpr$reg_number[jpr$accession == 1699853] <- "PI 642422 MAP"
jpr$crop[jpr$accession == 1699852] <- "soybean"
jpr$crop[jpr$accession == 1699853] <- "soybean"

jpr$crop <- tolower(trimws(str_extract(jpr$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 
                                     paste0("(?<=", 
                                            str_replace(jpr$reg_number, '\\-', '\\\\\\-'),
                                            ",)[a-zA-z\\s]+(?=\\.)"))))
jpr$crop[is.na(jpr$crop) & jpr$reg_number == "GS-4"] <- "pearl millet"


# Be logged in to Exeter VPN
library(httr2)
library(jsonlite)
source('~/Documents/Davis/R-Projects/wos_key.R')

# WOS API uses different base URL and authentication
base <- 'https://wos-api.clarivate.com/api/wos'
url <- httr2::url_parse(base)


query_wos <- function(){
    url$query <- list(
      databaseId = 'WOS',
      usrQuery = query,
      count = 25,
      firstRecord = 1
    )
    
    qurl <- httr2::url_build(url)
    
    response <- request(qurl) %>%
      req_headers(`X-ApiKey` = wos_key) %>%
      req_perform()
    
    js <- response %>%
      resp_body_string() %>%
      jsonlite::fromJSON()
    
    if(is.null(js$Data) || js$Data$Records$records == ""){
      print(paste0("No results: ", i))
      return(NULL)
    } else {
      
      records <- js$Data$Records$records$REC
      
      # Look at the title-related fields
      titles = records$static_data$summary$titles$title[[1]]
      title = titles$content[titles$type == 'item']
      if(length(title) > 1){
        title <- title[[1]]
        print(paste(i, "has >1 title hit"))
      } else {
        title <- title
      }
      
      # Look at the title-related fields
      doi = records$dynamic_data$cluster_related$identifiers$identifier
      if(length(doi) >= 1){
        doi <- doi[[1]]
        doi <- doi$value[doi$type == "doi"]
      } else {
        doi<- doi$value[doi$type == "doi"]
      }
      
      authors <- records$static_data$summary$names$name
      if(length(authors) == 1){
        authors <- authors[[1]]
      } else if(length(authors) > 1 & length(authors) < 13){
          if(is.null(authors[[1]]) | !'addr_no' %in% colnames(authors[[1]])){
            authors <- authors[[2]]
          } else {
            authors <- authors[[1]]
          }
        print(paste0(i, " has >2 author results"))
      } else {
        authors <- authors
      }
      
      if('addr_no' %in% colnames(authors)){
        if(TRUE %in% str_detect(authors$addr_no, '\\s')){
          authors <- tidyr::separate(authors, addr_no, 
                          into = c('addr_no1', 'addr_no2', 'addr_no3'),
                          sep = " ")
          authors <- tidyr::pivot_longer(authors, c('addr_no1', 'addr_no2', 'addr_no3'), names_to = 'number', values_to = 'addr_no') 
          authors <- authors[!is.na(authors$addr_no),]
        }
      }
      
      addresses <- records$static_data$fullrecord_metadata$addresses$address_name
      if(length(addresses) == 1){
        addresses <- addresses[[1]]$address_spec
      } else if(length(addresses) > 1){
        if(is.null(addresses[[1]])){
          addresses <- addresses[[2]]$address_spec
        } else {
          addresses <- addresses[[1]]$address_spec
        }
        print(paste0(i, " has >2 addresses results"))
      } else {
        addresses <- addresses$address_spec
      }
      
      if(is.null(addresses)){
        authors$addr_no <- NA
        addresses <- data.frame('addr_no' = NA, 'country' = NA, 'full_address' = NA)
      }
      # SEPERATE OUT AUTHOR NUMBERS TO GET MULTIPLE AFFILITON, LATER...
      authors <- authors[,c('addr_no', 'first_name', 'last_name')]
      authors$addr_no <- as.character(authors$addr_no)
      
      
      addresses <- addresses[,c('addr_no', 'country', 'full_address')]
      addresses$addr_no <- as.character(addresses$addr_no)
      author_add <- suppressMessages(left_join(authors, addresses))
      
      abstract <- records$static_data$fullrecord_metadata$abstracts$abstract$abstract_text
      if(is.null(abstract)){
        abstract = NA
      } else if('p' %in% colnames(abstract) & nrow(abstract) == 1){
        abstract = abstract$p
      } else if(nrow(abstract) > 1 & lengths(abstract$p[2])){
        if(is.null(abstract[[1]]) | is.na(abstract$p[1]) | 
           is.null(abstract$p[1]) | abstract$p[1] == "NULL"){
          abstract <- abstract$p[[2]][1]
          print(paste0(i, " has >2 abstract results"))
        } else {
          abstract <- abstract$p[1]
        }
      } else {
        abstract = abstract$p
      }
      
      if(lengths(abstract) > 1){
        abstract <- abstract[[1]][1]
      }
      wos <- data.frame('doi' = doi, 'title' = title, 'abstract' = abstract)
      wos$author_add <- list(author_add)
      
      return(wos)
    }
    
}

# DOI ----
unique_dois <- unique(jpr$doi)
unique_dois <- unique_dois[!is.na(unique_dois)]
doi_list <- list()
for(i in 1:length(unique_dois)){
  doi <- unique_dois[i]  
  query <- paste0('DO=', doi)
  doi_list[[i]] <- query_wos()
  Sys.sleep(0.5)
  if(i %in% seq(100, length(unique_dois), by = 100)){
    Sys.sleep(10)
  }
}

doi_df <- data.table::rbindlist(doi_list, fill = T)
got_doi <- unique(jpr$accession[which(jpr$doi %in% doi_df$doi)])
got_doi <- got_doi[!is.na(got_doi)]

# Title ----
get_these <- which((is.na(jpr$doi) | !jpr$doi %in% doi_df$doi)) # & !is.na(jpr$volume)
unique_titles <- unique(jpr$title[(is.na(jpr$doi) | !jpr$doi %in% doi_df$doi)] ) # & jpr$accession %in% biblio_df]
unique_titles <- unique_titles[!is.na(unique_titles)]
title_list <- list()
for(i in 1:length(unique_titles)) { 
  title <- unique_titles[i]
  jpr_matches = unique(jpr$accession[which(jpr$title == title)])
  #title <- str_remove_all(title, "\\)|\\(|\\]|\\[|‘|’|\\'|“|”|\\.|\\-|\\#")
  title <- str_remove_all(title, "\\#")
  
  
  query <- paste0('SO=("Journal of Plant Registrations") AND TI=(', title, ")")
  output <- query_wos()
  output$jpr_matches <- list(jpr_matches)
  title_list[[i]] <- output
  Sys.sleep(0.5)
  if(i %in% seq(100, length(unique_titles), by = 100)){
    Sys.sleep(10)
  }
}

title_df <- data.table::rbindlist(title_list, fill = T)
title_df <- title_df[!is.na(title_df$doi),] # it didn't find these
got_titles <- unique(unlist(title_df$jpr_matches))

# Reg no ----
get_these <- which(is.na(jpr$doi) & (is.na(jpr$title) | !jpr$accession %in% got_titles))
reg_nos <- data.frame(reg_nos = jpr$reg_number[get_these],
                      crops = jpr$crop[get_these])
unique_reg_nos <- unique(reg_nos)
reg_no_list <- list()

for(i in 1:nrow(unique_reg_nos)) { 
  reg_no <- unique_reg_nos$reg_nos[i]
  crop <- unique_reg_nos$crops[i]
  jpr_matches = unique(jpr$accession[which(jpr$reg_number == reg_no & jpr$crop == crop)])
  jpr_matches = jpr_matches[!jpr_matches %in% c(got_doi, got_titles)]
  query <- paste0('(SO=("Journal of Plant Registrations")) AND (AB=("', reg_no, '") AND AB=("', crop, '"))')
  output <- query_wos()
  output$jpr_matches <- list(jpr_matches)
  reg_no_list[[i]] <- output
  Sys.sleep(0.5)
  if(i %in% seq(100, nrow(unique_reg_nos), by = 100)){
    Sys.sleep(10)
  }
}
reg_no_df <- data.table::rbindlist(reg_no_list, fill = T)
reg_no_df <- reg_no_df[!is.na(reg_no_df$doi),]

doi_df_unn <- left_join(doi_df, jpr[,c('accession', 'doi')], by = 'doi')
title_df_unn <- tidyr::unnest(title_df, jpr_matches, keep_empty = T)
title_df_unn <- title_df_unn[,c("doi", "title", "abstract", "author_add", "jpr_matches")]
colnames(title_df_unn) <- colnames(doi_df_unn)
reg_no_df_unn <- tidyr::unnest(reg_no_df, jpr_matches, keep_empty = T)
colnames(reg_no_df_unn) <- colnames(doi_df_unn)
jpr_identified <- rbind(doi_df_unn, title_df_unn, reg_no_df_unn)

saveRDS(jpr_identified, '~/OneDrive - University of Exeter/data/grin/developed_deposits_jpr_identified.RDS')

