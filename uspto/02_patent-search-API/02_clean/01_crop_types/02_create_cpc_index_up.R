library(stringr)
# 1. Clean the class index ----
classes <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_cpc_groups_raw.RDS')
# I am not sure where this index came from. I made it manually, maybe?
ornamental <- read.csv('~/Box/plant_ip/data/cpc_index.csv')
ornamental$cpc_group_id <- str_remove_all(ornamental$cpc_group_id, '\\s+')
classes <- dplyr::left_join(classes, ornamental)
# Here are their assignments:
# https://www.uspto.gov/web/patents/classification/cpc/html/cpc-A01H.html#A01H6/028
## Take anything after taxonomy and remove the examples
classes$plant_family <- str_extract(classes$cpc_group_title,
                                    '(?<=taxonomy\\-).*')
classes$plant_family <- str_remove_all(classes$plant_family,
                                       ', e\\.g.*')
## Get the list of crops relevant
classes$crop_desc <- trimws(str_extract(classes$cpc_group_title,
                                        '(?<=e\\.g\\.).*'))
## And in some cases the specific crop
classes$crop <- str_extract(classes$crop_desc,
                            '(?<=\\-).*')
classes$crop <- ifelse(is.na(classes$crop), classes$crop_desc, classes$crop)

saveRDS(classes, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_cpc_groups_clean.RDS')