# Keras model to extract breeding history...
library(dplyr)
library(keras3)
library(stringr)
source('code/01_databases/uspto/plant-varieties/03_identify_and_filter_plant_varieties//functions.R')

ids <- readRDS('~/Box/plant_ip/data/method_variety_ids.RDS')
uspto <- readRDS('~/Box/plant_ip/data/uspto_raw.RDS')
claims <- readRDS('~/Box/plant_ip/data/uspto_claims.RDS')
claims1 <- claims[claims$claim_sequence == 0,]
claims1$claim_text <- trimws(str_remove_all(claims1$claim_text, '^1\\s\\.|^1\\.'))

df <- left_join(uspto[,c('patent_id', 'patent_title')], 
                claims1[,c('patent_id', 'claim_text')])
df$is_plant_variety_TF <- ifelse(df$patent_id %in% ids$varieties | 
                       str_detect(df$patent_id, "PP"), T,
                     ifelse(df$patent_id %in% ids$methods, F, NA))

df$title_claim <- ifelse(!is.na(df$claim_text),
                         paste(df$patent_title, df$claim_text), df$patent_title)

# Train not on PP
train_df <- df[!is.na(df$is_plant_variety_TF) & !(str_detect(df$patent_id, "PP")),]
table(train_df$is_plant_variety_TF)
unclass_df <- df[is.na(df$is_plant_variety_TF),]

unclass <- neural_net(class_df = train_df, unclass_df = unclass_df,
                      predicted_var = "is_plant_variety_TF",
                      input_var = "title_claim",
                      threshold = 0.999, rm_numbers = T)
# Accuracy .99, loss 0.04
colnames(unclass)[which(colnames(unclass) %in% c('score', 'predict_class'))] <- c("is_PV_score", "is_PV_predict_class")

# I spot checked these have some uncertainties
is_true <- c("11185031", "8704050", "6211444", "6265643", "6320106")
is_false <- c("5354943", "5922390", "5955623", "6011164", 
              "6211438", "6274796", # ? <- this is herbicide resistance in plants and rice)
              "6291746", "6419976", "9057076", "9090904", "9187759", "9556424",
              "9832942", "10143149", "9920331", "10470385", "10626409", "10626412",
              "10815466", "11512281")

unclass$is_PV_predict_class[unclass$patent_id %in% is_true == T] <- T
unclass$is_PV_predict_class[unclass$patent_id %in% is_false == T] <- F


train_df_PV <- train_df[train_df$is_plant_variety_TF == T,]
unclass_df_PV <- unclass_df[unclass_df$is_PV_predict_class == T,]

variety_ids <- unique(c(train_df_PV$patent_id, unclass_df_PV$patent_id,
                       str_detect(uspto$patent_id, "PP")))
length(variety_ids)/nrow(uspto[str_detect(uspto$patent_id, "^\\d"),])
saveRDS(variety_ids, '~/Box/plant_ip/data/variety_ids_neuralnet.RDS')

