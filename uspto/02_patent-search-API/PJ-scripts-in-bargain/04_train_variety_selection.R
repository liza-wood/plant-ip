# Keras model to extract breeding history...
library(dplyr)
library(keras3)

patents23 <- readRDS('data/futility/patents23.RDS')
# I don't need claim or summary here and it just bogs down the data
which(colnames(patents23) %in% c('description_text', 'summary_text'))
patents23 <- patents23[,-c(13:14)]
sample <- read.csv('data/futility/sample_data_filled.csv')
# Get rid duplicates, that was my fault with the sample
sample <- sample[-which(duplicated(sample$patent_id)),]
# Then get rid of these two cases, which from the later breeding history review
# Seem to be cases where they pasted in the wrong number because the text they evaluated weren't
# Aligning with what the API brought for that ID
mistakes <- c("11653607", "11685927")
sample <- sample[-which(sample$patent_id %in% mistakes),]
sample <- sample[, c('patent_id', 'patent_title', 'is_plant_variety_TF')]
sample$patent_id <- as.character(sample$patent_id)
intersect(colnames(sample), colnames(patents23))
# Try getting rid of patent title and crop, maybe that is whats messing with the join?
colnames(patents23)
patents23_s <- patents23[,c('patent_id', 'claim_text')]

#df <- left_join(df, metadata) join fails here
sample <- merge(sample, patents23_s)
table(is.na(sample$claim_text)) 

sample$is_plant_variety_TF[sample$is_plant_variety_TF == "T?"] <- T
sample$is_plant_variety_TF[sample$is_plant_variety_TF == "F?"] <- F
sample$is_plant_variety_TF <- as.logical(sample$is_plant_variety_TF)
table(sample$is_plant_variety_TF)

# Identify a few more based on the data I have
## first, does the text pattern agree with humans?
test <- left_join(sample, patents23[c('patent_id', 'variety')])
off <- which(test$is_plant_variety_TF != test$variety)
# In general, manual is more conservative
test[off[1], c('patent_title','claim_text')]
test[off[1], c('is_plant_variety_TF','variety')]
test[off[2], c('patent_title','claim_text')]
test[off[2], c('is_plant_variety_TF','variety')]
test[off[3], c('patent_title','claim_text')]
test[off[3], c('is_plant_variety_TF','variety')]
test[off[4], c('patent_title','claim_text')]
test[off[4], c('is_plant_variety_TF','variety')]

table(patents23$variety)
# second word is variety, cultivar, inbred, hybrid
sure_plants <- paste(c("variety", "cultivar", "inbred", "hybrid"), collapse = "|")
varieties <- patents23[which(str_detect(word(patents23$patent_title, 2), sure_plants)),]
varieties <- varieties[!(varieties$patent_id %in% sample$patent_id),]
sample2_variety <- varieties # not sampling because... why?
sample2_variety$is_plant_variety_TF <- T
sample2_variety <- sample2_variety[,c('patent_id', 'patent_title', 'is_plant_variety_TF', 'claim_text')]

sure_methods <- paste(c("^Method", "^Apparatus", "^Compositions? and method"), collapse = "|")
methods <- patents23[c(which(str_detect(patents23$patent_title, sure_methods)),
                       which(patents23$cpc_group_id == "method")),]
methods <- methods[!(methods$patent_id %in% sample$patent_id),]
sample2_method <- methods
sample2_method$is_plant_variety_TF <- F
sample2_method <- sample2_method[,c('patent_id', 'patent_title', 'is_plant_variety_TF', 'claim_text')]

sample <- rbind(sample2_variety, sample2_method, sample)

patents23 <- patents23[,c('patent_id', 'patent_title', 'claim_text')]
# This leaves the unclassified very small, but this will help for future training?
unclass <- anti_join(patents23, sample)



############################## SECTION 1 #######################################
# Is this a plant variety? Binary, single feature (title + claim1) ----

sample$title_claim <- paste(sample$patent_title, sample$claim_text)
unclass$title_claim <- paste(unclass$patent_title, unclass$claim_text)

unclass <- neural_net(class_df = sample, unclass_df = unclass,
                      predicted_var = "is_plant_variety_TF",
                      input_var = "title_claim",
                      threshold = 0.999, rm_numbers = T)
# Accuracy ~ 0.97, loss 0.07
colnames(unclass)[which(colnames(unclass) %in% c('score', 'predict_class'))] <- c("is_PV_score", "is_PV_predict_class")

sample_PV <- sample[sample$is_plant_variety_TF == T,]
unclass_PV <- unclass[unclass$is_PV_predict_class == T,]

# 727
varieties23 <- unique(c(sample_PV$patent_id, unclass_PV$patent_id))
length(varieties23)/nrow(patents23)
saveRDS(varieties23, 'data/futility/variety23_ids.RDS')

sample_method <- sample[sample$is_plant_variety_TF == F,]
unclass_method <- unclass[unclass$is_PV_predict_class == F,]

methods <- rbind(sample_method[,c('patent_id', 'patent_title', 'claim_text')], 
                 unclass_method[,c('patent_id', 'patent_title', 'claim_text')])
nrow(methods) + length(varieties23) == nrow(patents23)
