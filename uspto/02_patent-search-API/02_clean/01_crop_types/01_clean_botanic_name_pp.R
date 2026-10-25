library(stringr)
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')
# Unnest the botanic column to reveal latin_name and variety
pp <- tidyr::unnest(uspto, botanic, keep_empty = T)
pp <- unique(pp)

# 0. Set-up and simple clean ----
## Let's just focus on plant patents since UPs don't have botanic field
pp <- pp[str_detect(pp$patent_id, "PP"), ]
table(is.na(pp$latin_name)) # No botanics for PP before 2004, 11436 without anything

## Base errors found manually
pp$variety[pp$patent_id == "PP35070"] <- "BLCM03"
pp$latin_name[pp$patent_id == "PP35070"] <- "Cliftonia monophylla"
pp$latin_name[pp$patent_id == "PP20235"] <- "Oncidiinae" # Brassidium?

## Clean up the latin name and title
pp$latin_name_clean <- str_remove_all(pp$latin_name, '\\(|\\)|\\[|\\]|\\d|\\-|\\‘|\\’|\\:|\\;')
pp$latin_name_clean <- str_remove_all(pp$latin_name_clean, '^[Hh]ybrid ')
pp$latin_name_clean <- str_replace_all(pp$latin_name_clean, '(?<=\\w)×(?=\\w)', ' × ')
pp$latin_name_clean <- str_replace_all(pp$latin_name_clean, '(?<=\\w)×(?=\\s)', ' × ')
pp$latin_name_clean <- str_remove(pp$latin_name_clean, '(?<=\\w)×$')
pp$latin_name_clean <- str_remove(pp$latin_name_clean, '^[Xx×]\\s?(?=[A-Z])')

pp$patent_title_clean <- str_remove(pp$patent_title, '^[Xx×]\\s?(?=[A-Z])')
pp$patent_title_clean <- str_remove_all(pp$patent_title_clean, '\\"')

# 1. Make a crop index ----
## See 00_crop_index.R
source('code/01_get_data/uspto/patent-view/02_clean/01_crop_types/00_crop_index.R')
## First bind the indices read in
joint_index <- rbind(plant_index, extra_plants)

joint_index_ids <- joint_index[,c('latin_name', 'id')]

# 2. Exact match to latin names ----
## Exact match with a join
pp <- dplyr::left_join(pp, joint_index_ids, 
                       by = c("latin_name_clean" = "latin_name"))
# Currently the exact matches of latin name are 6553
table(is.na(pp$id))

# 3. Pattern match across nested decisions ---- 
## Pattern match to the joint index
## First do ornamental, to reduce mistakes of classifying things like flowers named "orange" or "tangerine" as crops
## But, there are a few cases: "Grapevine, ""American Rose"""; `Lucky Rose Golden` Apple tree

# Manually assign now
pp$patent_title[pp$patent_id == "PP6829"]
pp$variety[pp$patent_id == "PP6829"] <- "America Rose"
pp$latin_name[pp$patent_id == "PP6829"] <- "Vitis vinifera"
pp$patent_title[pp$patent_id == "PP9707"]
pp$variety[pp$patent_id == "PP9707"] <- "Lucky Rose Golden"
pp$latin_name[pp$patent_id == "PP9707"] <- "Malus pumila" 

## Ornamental first
ornamental_index <- joint_index[joint_index$ornamental == T,]
for(i in 1:nrow(pp)){
  if(!is.na(pp$id[i])){
    next
  }
  if(i %in% seq(1000, nrow(pp), by = 1000)){
    print(paste("Progress, iteration:", i))
  }
  for(j in 1:nrow(ornamental_index)){
    # First look for the latin name in the latin name clean, so not exact match but close
    if(str_detect(tolower(pp$latin_name_clean[i]), 
                  tolower(ornamental_index$latin_name[j])) == T &
       !is.na(str_detect(pp$latin_name_clean[i], ornamental_index$latin_name[j]))){
      pp$id[i] <- ornamental_index$id[j]
      # Then go with common name in the first word of the title
    } else if(str_detect(tolower(word(pp$patent_title_clean[i], 1)), 
                  paste0("\\b",tolower(ornamental_index$common_name[j]),"\\b")) == T &
       !is.na(str_detect(pp$patent_title_clean[i], ornamental_index$common_name[j]))){
      pp$id[i] <- ornamental_index$id[j]
      # Then go for finding the full latin name in title
    } else if(str_detect(tolower(pp$patent_title_clean[i]), 
                         paste0("\\b",tolower(ornamental_index$latin_name[j]),"\\b")) == T &
              !is.na(str_detect(pp$patent_title_clean[i], ornamental_index$latin_name[j]))){
      pp$id[i] <- ornamental_index$id[j]
      # Then go for just the genus name in the title
    } else if(str_detect(tolower(pp$patent_title_clean[i]), 
                         paste0("\\b",tolower(ornamental_index$genus[j]),"\\b")) == T &
              !is.na(str_detect(pp$patent_title_clean[i], ornamental_index$genus[j]))){
      pp$id[i] <- ornamental_index$id[j]
      # Then go with common name in the whole title
    } else if(str_detect(tolower(pp$patent_title_clean[i]), 
                         paste0("\\b",tolower(ornamental_index$common_name[j]),"\\b")) == T &
              !is.na(str_detect(pp$patent_title_clean[i], ornamental_index$common_name[j]))){
      pp$id[i] <- ornamental_index$id[j]
    }  else {next}
  }
}

table(is.na(pp$id)) # 7618 left

# Then do crops
crop_index <- joint_index[joint_index$ornamental == F,]
for(i in 1:nrow(pp)){
  if(i %in% seq(1000, nrow(pp), by = 1000)){
    print(paste("Progress, iteration:", i))
  }
  if(!is.na(pp$id[i])){
    next
  }
  for(j in 1:nrow(crop_index)){
    # First look for the latin name in the latin name clean, so not exact match but close
    if(str_detect(tolower(pp$latin_name_clean[i]), 
                  tolower(crop_index$latin_name[j])) == T &
       !is.na(str_detect(pp$latin_name_clean[i], crop_index$latin_name[j]))){
      pp$id[i] <- crop_index$id[j]
      # Then go with common name in the first word of the title
    } else if(str_detect(tolower(word(pp$patent_title_clean[i], 1)), 
                         paste0("\\b",tolower(crop_index$common_name[j]),"\\b")) == T &
              !is.na(str_detect(pp$patent_title_clean[i], crop_index$common_name[j]))){
      pp$id[i] <- crop_index$id[j]
      # Then go for finding the full latin name in title
    } else if(str_detect(tolower(pp$patent_title_clean[i]), 
                         paste0("\\b",tolower(crop_index$latin_name[j]),"\\b")) == T &
              !is.na(str_detect(pp$patent_title_clean[i], crop_index$latin_name[j]))){
      pp$id[i] <- crop_index$id[j]
      # Then go for just the genus name in the title
    } else if(str_detect(tolower(pp$patent_title_clean[i]), 
                         paste0("\\b",tolower(crop_index$genus[j]),"\\b")) == T &
              !is.na(str_detect(pp$patent_title_clean[i], crop_index$genus[j]))){
      pp$id[i] <- crop_index$id[j]
      # Then go with common name in the whole title
    } else if(str_detect(tolower(pp$patent_title_clean[i]), 
                         paste0("\\b",tolower(crop_index$common_name[j]),"\\b")) == T &
              !is.na(str_detect(pp$patent_title_clean[i], crop_index$common_name[j]))){
      pp$id[i] <- crop_index$id[j]
    }  else {next}
  }
}

table(is.na(pp$id)) # still 4664 true, so unclassified
 
# 4. Manual changes based on obvious typos ----
pp$id[str_detect(pp$patent_title_clean, "[Zz]oysiagrass")] <- joint_index$id[joint_index$latin_name == "Zoysia japonica"]
pp$id[str_detect(pp$patent_title_clean, "[Gg]rapevine|^Grapvine")] <- joint_index$id[joint_index$latin_name == "Vitis vinifera"]
pp$id[str_detect(pp$patent_title, "[Ll]avendula")] <- joint_index$id[joint_index$latin_name == "Lavandula angustifolia"]
pp$id[str_detect(pp$patent_title_clean, "[Pp]eartree")] <- joint_index$id[joint_index$latin_name == "Pyrus communis"]
pp$id[str_detect(pp$patent_title_clean, "Hop plant|Hop variety")] <- joint_index$id[joint_index$latin_name == "Humulus lupulus"]
pp$id[str_detect(pp$patent_title_clean, "^Interspecific tree")] <- joint_index$id[joint_index$latin_name == "Prunus domestica"]

# Crape myrtle, Crepe myrtle, crapemyrtle
pp$id[str_detect(pp$patent_title_clean, "[Cc]repe [Mm]yrtle|[Cc]rapemyrtle|Crape\\-myrtle")] <- joint_index$id[joint_index$latin_name == "Lagerstroemia indica"]

# Nectarine is same as peach, so manually update
pp$id[str_detect(pp$patent_title_clean, "^[Nn]ectarine|Dwarf [Nn]ectarine [Tt]ree")] <- joint_index$id[joint_index$latin_name == "Prunus persica"]
# Prune is same as plum, so manually update
pp$id[str_detect(pp$patent_title_clean, "^French prune ")] <- joint_index$id[joint_index$latin_name == "Prunus domestica"]
pp$id[str_detect(pp$patent_title_clean, "Kiwifruit")] <- joint_index$id[joint_index$latin_name == "Actinidia deliciosa"]
# Cherry is not captured as sour or sweet, just assign sour?
pp$id[str_detect(pp$patent_title_clean, "^[Cc]herry | cherry tree")] <- joint_index$id[joint_index$latin_name == "Prunus avium"]
pp$id[str_detect(pp$patent_title_clean, "^Hemp ")] <- joint_index$id[joint_index$latin_name == "Cannabis sativa"]

table(is.na(pp$id)) # still 4030 unclassified 

# 5. Check what is left and iterate back to the index-making ----
unmatched <- pp[is.na(pp$id),]
# Using this to build an extra index
genera <- sort(unique(word(pp$latin_name_clean[is.na(pp$id)], 1)))
genera <- genera[nchar(genera) > 2]
genera <- unique(str_remove_all(genera, '\\.'))
genera <- data.frame(genera)
#write.csv(genera, '~/Desktop/genera.csv', row.names = F)


for(i in 1:nrow(pp)){
  if(i %in% seq(1000, nrow(pp), by = 1000)){
    print(paste("Progress, iteration:", i))
  }
  if(!is.na(pp$id[i])){
    next
  }
  for(j in 1:nrow(extra_plants)){
    # First look for the latin name in the latin name clean, so not exact match but close
    if(str_detect(tolower(pp$latin_name_clean[i]), 
                  tolower(extra_plants$latin_name[j])) == T &
       !is.na(str_detect(pp$latin_name_clean[i], extra_plants$latin_name[j]))){
      pp$id[i] <- extra_plants$id[j]
      # Then go with common name in the first word of the title
    } else if(str_detect(tolower(word(pp$patent_title_clean[i], 1)), 
                         paste0("\\b",tolower(extra_plants$common_name[j]),"\\b")) == T &
              !is.na(str_detect(pp$patent_title_clean[i], extra_plants$common_name[j]))){
      pp$id[i] <- extra_plants$id[j]
      # Then go for finding the full latin name in title
    } else if(str_detect(tolower(pp$patent_title_clean[i]), 
                         paste0("\\b",tolower(extra_plants$latin_name[j]),"\\b")) == T &
              !is.na(str_detect(pp$patent_title_clean[i], extra_plants$latin_name[j]))){
      pp$id[i] <- extra_plants$id[j]
      # Then go for just the genus name in the title
    } else if(str_detect(tolower(pp$patent_title_clean[i]), 
                         paste0("\\b",tolower(extra_plants$genus[j]),"\\b")) == T &
              !is.na(str_detect(pp$patent_title_clean[i], extra_plants$genus[j]))){
      pp$id[i] <- extra_plants$id[j]
      # Then go with common name in the whole title
    } else if(str_detect(tolower(pp$patent_title_clean[i]), 
                         paste0("\\b",tolower(extra_plants$common_name[j]),"\\b")) == T &
              !is.na(str_detect(pp$patent_title_clean[i], extra_plants$common_name[j]))){
      pp$id[i] <- extra_plants$id[j]
    }  else {next}
  }
}

table(is.na(pp$id)) #4084

# Check for some things that I reviewed manually
# Black gala (apple)
pp$id[pp$patent_id == "PP12842"] <- crop_index$id[crop_index$latin_name == "Malus pumila"]
# Black beauty (muscadine grape)
pp$id[pp$patent_id %in% c("PP7295", "PP7592", "PP7314", "PP7294",
                          "PP7296", "PP7268", "PP7591", "PP7267", "PP7265")] <- crop_index$id[crop_index$latin_name == "Vitis rotundifolia"]
# Blackcurrant
pp$id[pp$patent_id == "PP11439"] <- crop_index$id[crop_index$latin_name == "Ribes nigrum"]
# Corn plant 
pp$id[pp$patent_id %in% c("PP17444", "PP17444", "PP6906", "PP7977")] <- crop_index$id[crop_index$latin_name == "Zea diploperennis"]
# Dragon fruit
pp$id[pp$patent_id %in% c("PP33176", "PP33153", "PP33586")] <- crop_index$id[crop_index$latin_name == "Hylocereus undatus"]
# Finger lime
pp$id[pp$patent_id %in% c("PP34188", "PP34493")] <- crop_index$id[crop_index$latin_name == "Citrus australasica"]
# kiwifruit
pp$id[pp$patent_id == "PP8344"] <- crop_index$id[crop_index$latin_name == "Actinidia deliciosa"]
# Mushroom
#pp$id[pp$patent_id == ""] <- crop_index$id[crop_index$latin_name == ""]
# Navel (orange?)
pp$id[pp$patent_id == "PP9241"] <- crop_index$id[crop_index$latin_name == "Citrus sinensis"]
# Nectarine
pp$id[pp$patent_id %in% c("PP11496", "PP7821", "PP9053", "PP8255",
                          "PP8486", "PP8485", "PP8534")] <- crop_index$id[crop_index$latin_name == "Prunus persica"]
# Pawpaw
pp$id[pp$patent_id %in% c("PP14452", "PP14453")] <- crop_index$id[crop_index$latin_name == "Asimina triloba"]
# Plantain
pp$id[pp$patent_id == ""] <- crop_index$id[crop_index$latin_name == "Musa × paradisiaca"]
# Prune
pp$id[pp$patent_id %in% c("PP4232", "PP12398", "PP12224")] <- crop_index$id[crop_index$latin_name == "Prunus domestica"]
# Pummelo (Pommelo)
pp$id[pp$patent_id == "PP25151"] <- crop_index$id[crop_index$latin_name == "Citrus maxima"]
# Quince
pp$id[pp$patent_id == "PP19562"] <- crop_index$id[crop_index$latin_name == "Cydonia oblonga"]
# Rootstock
pp$id[pp$patent_id == ""] <- crop_index$id[crop_index$latin_name == ""]
# Rhubarb
pp$id[pp$patent_id == "PP4575"] <- crop_index$id[crop_index$latin_name == "Rheum rhabarbarum"]
# Sugar maple
pp$id[pp$patent_id %in% c("PP4534", "PP4654", "PP10590", "PP5273",
                          "PP11119", "PP5079", "PP4979")] <- crop_index$id[crop_index$latin_name == "Acer saccharum"]
# Sugar cane
pp$id[pp$patent_id %in% c("PP12710", "PP10839")] <- crop_index$id[crop_index$latin_name == "Saccharum sp."]
# Sweetpotato
pp$id[pp$patent_id %in% c("PP15380", "PP15038")] <- crop_index$id[crop_index$latin_name == "Ipomoea batatas"]
# Tayberry and Tummelberry
pp$id[pp$patent_id %in% c("PP4424", "PP5697")] <- crop_index$id[crop_index$latin_name == "Rubus hybrid"]
# These are ornamental, in the end yucca
pp$id[pp$patent_id == "PP14616"] <- joint_index$id[joint_index$latin_name == "Yucca aloifolia"]
pp$id[pp$patent_id == "PP14616"] <- joint_index$id[joint_index$latin_name == "Yucca recurvifolia"]

pp <- dplyr::left_join(pp, rbind(plant_index, extra_plants), by = 'id')
table(is.na(pp$ornamental)) # 3991 left, but basically sure they are ornamental
table(pp$common_name[pp$ornamental == F])
table(pp$common_name[pp$ornamental == T])



# If not identified, make it T -- I have manually reviewed the remaining couple thousand and they are not crops
pp$ornamental[is.na(pp$ornamental)] <- T

saveRDS(pp, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_pp_latin_clean.RDS')







