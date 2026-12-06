library(stringr)
# Plant patents clean
pp <- readRDS(paste0(DATA_DIR, 'data_clean/uspto/uspto_pp_latin_clean.RDS'))
rm_pp <- which(colnames(pp) %in% c('cpc_current', 'botanic', 'latin_name_clean',
                                   'patent_title_clean', 'nchar_crop', 'latin_name.x'))
colnames(pp)[which(colnames(pp) == "latin_name.y")] <- 'latin_name'
pp <- pp[,-rm_pp]
pp$cpc_group_id <- NA
pp$plant_family <- NA
pp$crop_desc <- NA
pp$crop <- NA
pp$has_A01H134 <- NA

# Utility patents clean
up <- readRDS(paste0(DATA_DIR, 'data_clean/uspto/uspto_up_cpc_clean.RDS'))
rm_up <- which(colnames(up) %in% c('cpc_current', 'botanic', 'cpc_group', 'cpc_group_title'))
up <- up[,-rm_up]
up$latin_name <- NA
up$genus <- NA
up$species <- NA
up$common_name <- NA

pp <- pp[,colnames(up)]
uspto <- rbind(pp, up)

# NA for ornamental now those that we could not determine the CPC
crops <- uspto[uspto$ornamental == F & !is.na(uspto$ornamental),]
ornamentals <- uspto[uspto$ornamental == T | is.na(uspto$ornamental),]
table(is.na(crops$crop), crops$patent_type) # Only crops should be missing from PP

# Help create index for FAO match
fao_index <- read.csv("data_indices/fao_index.csv")
## So mix is taking the crop column from UPs and common_name from PPs
crops$crop_mix <- ifelse(crops$patent_type == "utility",
                             crops$crop, crops$common_name)
crops$crop_mix <- str_remove(crops$crop_mix, "\\\\b")
crops$crop_mix <- tolower(crops$crop_mix)
needs_manual_match <- unique(tolower(crops$crop_mix))[which(!unique(tolower(crops$crop_mix)) %in% tolower(fao_index$crop_name_common))]
needs_manual_match <- data.frame('crop_mix' = unique(needs_manual_match))
#write.csv(needs_manual_match, '~/Desktop/needs_manual_match.csv', row.names = F)

# I used this manual list, next to FAO index, to create a disambiguation dictionary
fao_match <- unique(read.csv("data_indices/manual_fao_match.csv"))
fao_match$crop_mix <- tolower(fao_match$crop_mix)
fao_match <- unique(fao_match)

# This should be zero or NA
needs_manual_match$crop_mix[which(!needs_manual_match$crop_mix %in% fao_match$crop_mix)]
# If not zero, can manually add to manual and resave
# In this case right now, these are from the A01H5 left

# Give the key to crops
crops <- dplyr::left_join(crops, fao_match)
table(is.na(crops$closest_fao_match)) # These should have exact matches, so can just fill NAs with the crop_mix columns
crops$closest_fao_match[is.na(crops$closest_fao_match)] <- crops$crop_mix[is.na(crops$closest_fao_match)]
crops$closest_fao_match <- tolower(crops$closest_fao_match)

# And join with index
fao_index$crop_name_common <- tolower(fao_index$crop_name_common)
crops <- dplyr::left_join(crops, fao_index, by = c("closest_fao_match" = "crop_name_common"))
table(is.na(crops$fao_class1)) # This should be zero
# These 2 numbers should match, the only missing crop class data is for ornamentals, GE, or 
table(is.na(crops$ornamental))
colnames(crops)
crops <- crops[,c("patent_id", 
                  "cpc_group_id", "plant_family", "crop_desc", "crop",
                  "latin_name", "genus", "species", "common_name", "crop_mix",
                  "closest_fao_match", "crop_name_scientific", "fao_class1", "fao_class2",
                  "ornamental")]

colnames(ornamentals)
ornamentals$crop_mix <- NA
ornamentals$closest_fao_match <- NA
ornamentals$crop_name_scientific <- NA
ornamentals$fao_class1 <- NA
ornamentals$fao_class2 <- NA
ornamentals <- ornamentals[,c("patent_id", 
                              "cpc_group_id", "plant_family", "crop_desc", "crop",
                  "latin_name", "genus", "species", "common_name", "crop_mix",
                  "closest_fao_match", "crop_name_scientific", "fao_class1", "fao_class2",
                  "ornamental")]

all_patents <- rbind(crops, ornamentals)
colnames(all_patents)[3:5] <- paste0("cpc_", colnames(all_patents)[3:5])
colnames(all_patents)[6:9] <- paste0("botanic_", colnames(all_patents)[6:9])
colnames(all_patents)[10] <- "cpc_botanic_mix"
colnames(all_patents)[11] <- "fao_crop_common"
colnames(all_patents)[12] <- "fao_crop_latin"

all_patents <- left_join(all_patents, uspto[c('patent_id', 'has_A01H134')])

sort(unique(tolower(all_patents$cpc_crop[!str_detect(all_patents$patent_id, '^PP') & is.na(all_patents$fao_crop_common)])))

# Issues found later down the line, in manual spot checks: 
## Not a soybean
all_patents$fao_crop_common[all_patents$patent_id == '8558077'] <- 'faba bean'
all_patents$fao_class1[all_patents$patent_id == '8558077'] <- 'leguminous'
all_patents$fao_class2[all_patents$patent_id == '8558077'] <- 'broad_bean'

saveRDS(all_patents, paste0(DATA_DIR, 'data_clean/uspto/uspto_crop_clean.RDS'))
