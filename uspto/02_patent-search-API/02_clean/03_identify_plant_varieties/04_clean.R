library(stringr)
library(dplyr)
class_results <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/gpt_variety_class_results_total_Oct72025.RDS') # total with no date was older

col_names <- c('patent_id', 'variety', 'process', 'trait', 'broad_plant', 'uncertain')
results <- data.frame(matrix(NA, 
                      nrow = length(class_results), 
                      ncol = length(col_names)))
colnames(results) <- col_names
for(i in 1:length(class_results)){
  answer <- class_results[[i]]$answer
  if(is.null(answer)) { next }
  results$patent_id[i] <- names(class_results)[i]
  results$variety[i] <- str_detect(answer, 'variety')
  results$process[i] <- str_detect(answer, 'process')
  results$trait[i] <- str_detect(answer, 'trait')
  results$broad_plant[i] <- str_detect(answer, 'broad plant')
  #results$GE[i] <- str_detect(answer, 'TRUE')
  results$uncertain[i] <- str_detect(answer, 'uncertain')
}
table(is.na(results$patent_id))
uspto_claims <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_claims_clean.RDS')
uspto_binned <- left_join(uspto_claims[c('patent_id', 'claim1_text', 'all_claims')], results)

saveRDS(uspto_binned, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_varieties_binned_final.RDS')
