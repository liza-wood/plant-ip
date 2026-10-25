library(dplyr)
library(stringr)
df <- unique(readRDS('~/Box/plant_ip/data/uspto_crop_vars.RDS'))
claims <- readRDS('~/Box/plant_ip/data/uspto_claims.RDS')
claims <- claims[claims$patent_id %in% df$patent_id,]
brf_sum <- readRDS('~/Box/plant_ip/data/uspto_brf_sum.RDS')
brf_sum <- brf_sum[brf_sum$patent_id %in% df$patent_id,]

#fulltext <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean#/uspto_fulltext.RDS')
#fulltext <- fulltext[fulltext$patent_id %in% df$patent_id,]

claims_combined <- data.frame()
for(i in 1:length(df$patent_id)){
  claims_temp <- claims[claims$patent_id == df$patent_id[i],]
  if(nrow(claims_temp) == 0) { next }
  claims_temp <- claims_temp[order(claims_temp$claim_number),]
  #claims_temp <- str_remove_all(claims_temp$claim_text, "^\\d+\\.\\s")
  pasted_claims <- paste(claims_temp$claim_text, collapse = "\n")
  combined_claims <- list(claims_temp$claim_text)
  temp_df <- data.frame('patent_id' = df$patent_id[i],
                        'claims_list' = "hold", 
                        'claims_pasted' = pasted_claims)
  temp_df$claims_list <- list(claims_temp$claim_text)
  claims_combined <- rbind(temp_df, claims_combined)
}

# Adding fulltext is not really useful because it creates chaos in the spreadsheet.
# Also the fulltext does not have the summary, which I am interested in
alltext <- left_join(claims_combined, brf_sum[,c('patent_id', 'summary_text')])
alltext <- left_join(df[,c('patent_id', "patent_abstract")], alltext)

alltext_up <- alltext[!str_detect(alltext$patent_id, "^PP"),]
set.seed(1991)
sample_ids <- sample(alltext_up$patent_id, size = 200, replace = F)

which(colnames(sample_df) == "claims_list")
sample_df <- alltext[alltext$patent_id %in% sample_ids, -3]
write.csv(sample_df, 'code/01_databases/uspto/plant-varieties/05_classify/data/sample_up_raw.csv', row.names = F)
