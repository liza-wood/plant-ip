# I like using patentsview to help me write queries: https://docs.ropensci.org/patentsview/articles/writing-queries.html
library(patentsview)
library(jsonlite)
library(httr)
source('~/rproj/plants/plant_ip/keys.R')

years <- 1976:2024
fields <- '&f=["patent_id","patent_date","patent_title","patent_abstract","cpc_current.cpc_group_id","inventors.inventor_id","assignees.assignee_id","application.application_id","application.filing_date","examiners.examiner_id","examiners.examiner_first_name","examiners.examiner_last_name","attorneys.attorney_id","botanic.latin_name","botanic.variety","gov_interest_statement","gov_interest_contract_award_numbers.award_number","gov_interest_organizations.fed_agency_name","gov_interest_organizations.level_one","gov_interest_organizations.level_two","gov_interest_organizations.level_three"]'
# Botanic only works for plant patents

# Utility patents (UP) with the A01H6 or A01H5 IPC code
up_df <- data.frame()
for(j in 1:length(years)){
  go = T
  nresponse <- '&o={"size":1000}'
  if(years[j] %in% c(2010, 2015)){Sys.sleep(60)}
  print(paste("Querying", years[j]))
  query <- with_qfuns(and(
    contains(cpc_current.cpc_group_id = c("A01H6", "A01H5")),
    or(
      eq(patent_year = as.character(years[j]))) 
  )
  )
  query <- toJSON(query, auto_unbox = TRUE)
  while(go == T){
    url <- paste0('https://search.patentsview.org/api/v1/patent/?q=',
                  query, fields, nresponse) # sort,
    response <- VERB("GET", url, 
                     add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                     encode = 'json')
    response <- fromJSON(httr::content(response, "text")) 
    patents <- response$patents
    # Because govt interest does not seem to arise until later, need to append
    
    if(is.null(nrow(patents))){
      #If null, skip
      go = F
      next
    } else if (nrow(patents) == 1000){
      nresponse <- paste0('&o={"size":1000,"after":"', patents$patent_id[1000],'"}') 
      print(paste("Next page"))
    } else {
      go = F
    }
    
    if(!('botanic' %in% colnames(patents))){
      patents$botanic <- NA
    } 
    
    if(!('gov_interest_organizations' %in% colnames(patents))){
      patents$gov_interest_organizations <- NA
    } 
    if (!('gov_interest_contract_award_numbers' %in% colnames(patents))){
      patents$gov_interest_contract_award_numbers <- NA
    }
    
    if(nrow(up_df) > 0){
      patents <- patents[,colnames(up_df)] 
    }

    up_df <- rbind(up_df, patents)
  }
}

nrow(up_df) # 18133

pp_df <- data.frame()
for(j in 1:length(years)){
  go = T
  nresponse <- '&o={"size":1000}'
  if(years[j] %in% c(2000, 2005, 2010, 2015)){Sys.sleep(60)}
  print(paste("Querying", years[j]))
  query <- with_qfuns(and(
    contains(patent_id = "PP"),
    or(
      eq(patent_year = as.character(years[j]))) 
  )
  )
  query <- toJSON(query, auto_unbox = TRUE)
  while(go == T){
    url <- paste0('https://search.patentsview.org/api/v1/patent/?q=',
                  query, fields, nresponse) # sort,
    response <- VERB("GET", url, 
                     add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                     encode = 'json')
    response <- fromJSON(httr::content(response, "text")) 
    patents <- response$patents
    
    if(is.null(nrow(patents))){
      #If null, skip
      go = F
      next
    } else if (nrow(patents) == 1000){
      nresponse <- paste0('&o={"size":1000,"after":"', patents$patent_id[1000],'"}') 
      print(paste("Next page"))
    }
    else {
      go = F
    }
    
    # Because botanic does not seem to arise until 2005, need to append
    if(!('botanic' %in% colnames(patents))){
      patents$botanic <- NA
    } 
    
    if(!('cpc_current' %in% colnames(patents))){
      patents$cpc_current <- NA
    } 
    
    if(!('gov_interest_organizations' %in% colnames(patents))){
      patents$gov_interest_organizations <- NA
    } 
    if (!('gov_interest_contract_award_numbers' %in% colnames(patents))){
      patents$gov_interest_contract_award_numbers <- NA
    }
    
    if(nrow(pp_df) > 0){
      patents <- patents[,colnames(pp_df)] 
    }
    
    pp_df <- rbind(pp_df, patents)

  }
}

nrow(pp_df) # 32316

pp_df$cpc_current <- NA
pp_df <- pp_df[,colnames(up_df)]
pp_df$patent_type = "plant"
up_df$patent_type = "utility"
uspto <- rbind(up_df, pp_df)

# There is some rubbish I have found in my cleaning (just really not plants), so if we remove those before we go too far
# rm_up <- c("10932426", "11642578", "10767267")
# uspto <- uspto[!(uspto$patent_id %in% rm_up),]

saveRDS(uspto, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')
