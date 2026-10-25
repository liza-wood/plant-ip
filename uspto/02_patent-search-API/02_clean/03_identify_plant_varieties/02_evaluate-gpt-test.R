library(stringr)
library(dplyr)
library(tidyr)
library(kableExtra)
claims <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_claims_clean.RDS')
manual_df2 <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/variety_classification_manual.RDS')
test_results <- readRDS('~/OneDrive - University of Exeter/data/patent_bargain/test_gpt_class_results_prompt4_oct72025.RDS')
test <- unique(manual_df2[manual_df2$patent_id %in% names(test_results),c('patent_id', 'valid')])
table(duplicated(test$patent_id))
dup_ids <- test$patent_id[which(duplicated(test$patent_id))]
test$valid[test$patent_id %in% dup_ids] <- 'UNCERTAIN'
test <- unique(test)

# Need to widen out the actual results
test <- test %>% 
  mutate(logical = TRUE) %>% 
  pivot_wider(names_from = valid, values_from = logical, values_fill = FALSE)
test$trait <- NA
test$broad_plant <- NA
colnames(test) <- c('patent_id', 'GE', 'process', 'uncertain', 'variety', 'trait', 'broad_plant')

# Say which to prioritize; say to determine if there is not enough info
test_pred <- data.frame(matrix(NA, 
                               nrow = nrow(test), 
                               ncol = ncol(test)))
colnames(test_pred) <- colnames(test)
for(i in 1:nrow(test)){
  answer <- test_results[[i]]$answer
  if(is.null(answer)) { next }
  test_pred$patent_id[i] <- names(test_results)[i]
  test_pred$variety[i] <- str_detect(answer, 'variety')
  test_pred$process[i] <- str_detect(answer, 'process')
  test_pred$trait[i] <- str_detect(answer, 'trait')
  test_pred$broad_plant[i] <- str_detect(answer, 'broad plant')
  test_pred$GE[i] <- str_detect(answer, 'TRUE')
  test_pred$uncertain[i] <- str_detect(answer, 'uncertain')
}

test <- test[match(test_pred$patent_id,test$patent_id),]
table(test$patent_id == test_pred$patent_id)
themes <- colnames(test)[2:ncol(test)]

cm_list_api <- list()
for(i in 1:length(themes)){
  temp_df <- data.frame('Actual' = test[,themes[i]],
                                 'Prediction' = test_pred[,themes[i]])
  colnames(temp_df) <- c('Actual', 'Prediction')
  cm_list_api[[i]] <- temp_df
}

names(cm_list_api) <- themes

eval_list_api <- list()
for(i in 1:length(themes)){
  cm <- table(cm_list_api[[i]]$Actual, cm_list_api[[i]]$Prediction)
  # tp / tp + fp
  prec = cm[4] / sum(cm[4], cm[3])
  # tp / tp + fn
  sens = cm[4] / sum(cm[4], cm[2]) # same as recall
  int_list <- list(cm = cm,
                   # tp + tn / sum of all
                   accuracy = sum(cm[4], cm[1]) / sum(cm[1:4]),
                   precision = prec,
                   sensitivity = sens, # same as recall
                   fscore = (2 * (sens * prec))/(sens + prec),
                   specificity = cm[1] / sum(cm[1], cm[2]))
  eval_list_api[[i]] <- int_list
}
names(eval_list_api) <- themes

eval_tbl <- data.frame()
for(i in 1:length(eval_list_api)){
  testdf <- data.frame('name' = names(eval_list_api[i]),
                       lapply(eval_list_api[[i]][2:5], round, 2))
  eval_tbl <- rbind(eval_tbl, testdf)
}

#eval_tbl_prompt1 <- eval_tbl
# fscore of variety with prompt 1 was 0.96
table(test$variety)
table(test_pred$variety)

# GPT captures all but 7 of the varieties PJ identifies as varieties
table(test$patent_id[test$variety == T] %in% test_pred$patent_id[test_pred$variety == T])
# And it identifies 16 more
table(test_pred$patent_id[test_pred$variety == T] %in% test$patent_id[test$variety == T])
# How were the add ons manually classified?
add_on_ids <- test_pred$patent_id[test_pred$variety == T][which(!(test_pred$patent_id[test_pred$variety == T] %in% test$patent_id[test$variety == T]))]
table(manual_df2$valid[manual_df2$patent_id %in% add_on_ids])
# The vast majority of these are ones that PJ was uncertain about
# Example:
uncertain_varieties <- test_pred$patent_id[test_pred$variety == T][test_pred$patent_id[test_pred$variety == T] %in% manual_df2$patent_id[manual_df2$valid == "UNCERTAIN"]]
claims$all_claims[claims$patent_id %in% uncertain_varieties][1:3]
table(test_pred$variety, test_pred$GE)


# This is massively different, fscore was .05
# But when I checked full claims, I think the model might be right
table(test$GE)
table(test_pred$GE)
test_pred$patent_id[test_pred$GE == T][which(!(test_pred$patent_id[test_pred$GE == T] %in% test$patent_id[test$GE == T]))]

# What happened with the uncertain
table(test_pred$variety[test_pred$patent_id %in% test$patent_id[test$uncertain == TRUE]])

table(test$uncertain)
table(test_pred$uncertain)

eval_tbl <- eval_tbl %>% 
  mutate(name = tools::toTitleCase(name)) %>% 
  select(name, #n_observed, n_predicted, 
         accuracy, precision, sensitivity, fscore)
colnames(eval_tbl) <- c("Code", #"N observed", "N predicted", 
                        "Accuracy", "Precision",
                        "Recall", "F-score")

eval_tbl <- eval_tbl[eval_tbl$Code %in% c("Variety", "Process"),]
kable(eval_tbl, "html", align = c('l', rep('c', 5)), booktabs = T, row.names = F,
      caption = 'Table S1. GPT performance evaluation based on test data') %>%
  kable_styling(html_font = "Times", full_width = F) %>% 
  #column_spec(1, width = '3cm') %>% 
  save_kable("~/rproj/plants/plant_ip/code/01_get_data/uspto/tables/gpt_performance_variety_classification.html") 

webshot::webshot("code/01_get_data/uspto/tables/gpt_performance_variety_classification.html", 
                 "code/01_get_data/uspto/tables/gpt_performance_variety_classification.pdf")




