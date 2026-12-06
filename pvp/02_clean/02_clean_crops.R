library(stringr)
library(lubridate)
library(tidyverse)

df <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/pvp/pvp01.rds')
crops <- read.csv("~/Box/lgu/data_indices/crop.csv")
crops <- data.frame(sapply(crops, function(x) ifelse(x == "", NA, x)))

crops$crop_name_scientific <- str_remove_all(crops$crop_name_scientific, "\\.|\\?\\?")
df$scientific_name <- str_remove_all(df$scientific_name, "\\.|\\?\\?")

df$crop_name_common <- NA
for(i in 1:nrow(df)){
  for(j in 1:nrow(crops)){
    if(str_detect(tolower(df$common_name[i]), tolower(crops$crop_name_common[j])) == T &
       !is.na(str_detect(tolower(df$common_name[i]), tolower(crops$crop_name_common[j])))){
      df$crop_name_common[i] <- crops$crop_name_common[j]
    } else if (str_detect(toupper(df$common_name[i]), crops$ip_name[j]) == T &
               !is.na(str_detect(toupper(df$common_name[i]), crops$ip_name[j]) == T)){
      df$crop_name_common[i] <- crops$crop_name_common[j]
    } else if (str_detect(tolower(df$common_name[i]), tolower(crops$crop_name_scientific[j])) == T &
               !is.na(str_detect(tolower(df$common_name[i]), tolower(crops$crop_name_scientific[j])))){
      df$crop_name_common[i] <- crops$crop_name_common[j]
    } else if (str_detect(tolower(df$scientific_name[i]), tolower(crops$crop_name_scientific[j])) == T &
               !is.na(str_detect(tolower(df$scientific_name[i]), tolower(crops$crop_name_scientific[j])))){
      df$crop_name_common[i] <- crops$crop_name_common[j]
    } else {next}
  }
}

# Check to see if any remaining
sort(unique(df$common_name[is.na(df$crop_name_common)]))

df <- df %>% 
  left_join(crops) %>% 
  unique() %>% 
  mutate(crop_cat = case_when(
    fao_class1 == "sugar_crops" ~ "Sugar, spice & medicinal",
    fao_class1 == "spice_crops" ~ "Sugar, spice & medicinal",
    fao_class1 == "medicinal" ~ "Sugar, spice & medicinal",
    fao_class1 == "cereals" ~ "Cereals",
    fao_class1 == "fruits_nuts" ~ "Fruits & nuts",
    fao_class1 == "grasses_fodder" ~ "Grasses & fodder",
    fao_class1 == "leguminous" ~ "Leguminous",
    fao_class1 == "non_food" ~ "Non-food (cotton & tabacco)",
    fao_class1 == "oilseeds" ~ "Oilseeds",
    fao_class1 == "root_tuber" ~ "Roots & tubers",
    fao_class1 == "veg_melon" ~ "Vegetables & melons",
    ornamental == T ~ "Ornamental",
    T ~ fao_class1
  ))

saveRDS(df, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/pvp/pvp02.rds')
