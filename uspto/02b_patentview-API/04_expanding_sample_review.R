library(stringr)
library(dplyr)
## Bin patents into categories
source('code/01_get_data/uspto/02_patent-search-API/02_clean/00_incorrect-ids.R')
fulltext <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_fulltext.RDS')
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_compiled_clean.RDS')
uspto <- uspto[!(uspto$patent_id %in% incorrect_ids),]
uspto <- uspto[uspto$patent_type == "utility",]
df_assignees <- tidyr::unnest(uspto, assignees)
assignees <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_assignees_clean.RDS')
df_assignees <- left_join(df_assignees, assignees)

df_assignees <- df_assignees[, c("patent_id", "patent_title", "patent_year", 
                                 "fao_crop_common", "assignee_organization_clean",
                                 "claim1_text")]
df_assignees <- left_join(df_assignees, fulltext[,1:2])

table(df_assignees$patent_year)
manual_yrs <- c(2018, 2013, 2008, 2003, 1998, 1993)
df_checks <- df_assignees[df_assignees$patent_year %in% manual_yrs,]

for(i in 3:4){
  df_assignees_checks <- df_assignees[df_assignees$patent_year %in% manual_yrs[i],]
  
  # These are the top-4 assignees
  print(paste("Year:", manual_yrs[i]))
  assignee_table_manual <- df_assignees_checks %>% 
    group_by(assignee_organization_clean) %>% 
    count() %>% 
    arrange(-n) %>% 
    ungroup() %>% 
    mutate(Percent = round(100*(n/sum(n))),
           rank = 1:nrow(.))
  top4 <- assignee_table_manual[1:4,]
  print(top4)
  # These are what's left
  df_assignees_checks <- df_assignees_checks[!(df_assignees_checks$assignee_organization_clean %in% top4$assignee_organization_clean) & !is.na(df_assignees_checks$assignee_organization_clean),]
  df_assignees_checks <- df_assignees_checks[!is.na(df_assignees_checks$patent_id),]
  other_assignees <- unique(df_assignees_checks$assignee_organization_clean)
  
  ## Get a sample from each remaining assignee, by top crop
  set.seed(1991)
  sample_df <- data.frame()
  for(j in 1:length(other_assignees)){
    top_crop <- suppressMessages(count(df_assignees_checks[df_assignees_checks$assignee_organization_clean == other_assignees[j],],
                                       .GRP = fao_crop_common) %>% 
                                   top_n(2) %>% arrange(-n)) %>% 
      filter(!is.na(.GRP))
    crop1 <- df_assignees_checks[df_assignees_checks$fao_crop_common == top_crop$.GRP[1] &
                                   df_assignees_checks$assignee_organization_clean == other_assignees[j],] 
    crop1n <- crop1[sample(1:nrow(crop1), 1),]
    if(nrow(top_crop) == 2){
      crop2 <- df_assignees_checks[df_assignees_checks$fao_crop_common == top_crop$.GRP[2] &
                                     df_assignees_checks$assignee_organization_clean == other_assignees[j],] 
      crop2n <- crop2[sample(1:nrow(crop2), 1),]
      df_temp <- rbind(crop1n, crop2n)
    } else if(nrow(top_crop) == 0){
      take_from <- df_assignees_checks[df_assignees_checks$assignee_organization_clean == other_assignees[j],]
      temp_df <- take_from[sample(nrow(take_from), 1),]
    } else {
      df_temp <- crop1n
    }
    
    sample_df <- rbind(sample_df, df_temp)
  }
  # Now we have a sample of 30 patents
  sample_df <- unique(sample_df)
  sample_df <- sample_df[!is.na(sample_df$patent_id),]
  sample_df <- sample_df[sample(nrow(sample_df), ifelse(nrow(sample_df) >= 30, 30, nrow(sample_df))),]
  sample_df$patent_type <- ""
  sample_df$disclosure_text <- ""
  sample_df2 <- sample_df
  # And we want to split up the text into paragraphs
  # But because sheets has a character limit per cell, we need to break up the cell 
  # Typically we can set something like max_para = 80 so that each cell has 80 paragraphs, and 
  # this is fine. But in 2008 and 2003 we have some ridiculously long paragraphs that shoot over
  # our cell character limit
  para <- str_split(sample_df2$description_text, '\\n')
  new_para <- list()
  for(k in 1:nrow(sample_df2)){
    max_para_nchar <- max(sapply(para[k], nchar))
    # So if we have some really big cells, like in 2008 and 2003, we will just arbitrary split them at 1000 characters, recombine, then break up again
    if(max_para_nchar > 10000){
      large_paras <- which(sapply(para[k], nchar) > 10000)
      for(p in large_paras){
        para[[k]][p] <- gsub("(.{1000})", "\\1\n\n", para[[k]][p], perl = T)
      }
      new_text <- paste0(para[[k]], collapse = '\n')
      para[k] <- str_split(new_text, '\\n')
      nchar(para[[k]])
    } 
    max_para = 80
    break_into <- ceiling(length(para[[k]])/max_para)
    combined_para <- list()
    start = 1
    for(l in 1:break_into){
      p <- paste0(para[[k]][start:(start+max_para)], collapse = "\n")
      p <- str_remove_all(p, '\\nNA\\n')
      p <- str_remove_all(p, 'NANA')
      combined_para[[l]] <- p
      start <- start+max_para
    }
    new_para[[k]] <- combined_para
  }
  sample_df2$description_text <- new_para
  sample_df2 <- tidyr::unnest(sample_df2, description_text)
  nchar(sample_df2$description_text)
  print(max(nchar(sample_df2$description_text)))
  #write.csv(sample_df, paste0('data/sample_data_empty', manual_yrs[i], '.csv', row.names = F))
  googlesheets4::write_sheet(sample_df2, ss = 'https://docs.google.com/spreadsheets/d/1djS7KcsVXQ7Yxn9bre4TEKBgnwIc-keRorm3fmsY59E/edit',
                             sheet = paste0('year', manual_yrs[i]))
}


#write.csv(sample_df, 'data/sample_data_empty.csv', row.names = F)
