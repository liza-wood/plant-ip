library(stringr)
library(dplyr)
source('code/01_get_data/uspto/patent-view/02_clean/00_incorrect-ids.R')
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')
assignees <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_assignees_raw.RDS')

uspto <- uspto[!(uspto$patent_id %in% incorrect_ids),]

# This is just to remove the handful that were from the incorrect patents
uspto_assignees <- tidyr::unnest(uspto, assignees)
assignees <- assignees[assignees$assignee_id %in% uspto_assignees$assignee_id,]

# 0. Create dictionary for name disambiguation ----
# Create dictionary for manual work ----
# Let's take a look at the dictionaries made by Jaina. Her original is in the Drive
dict <- read.csv('~/OneDrive - University of Exeter/data/plant_ip/data_indices/uspto_assignee_rename_dictionary.csv')

# to upper
assignees$assignee_organization_clean <- toupper(assignees$assignee_organization)
# replace periods, dashes, or apostrophes with spaces
assignees$assignee_organization_clean <- str_replace_all(assignees$assignee_organization_clean, "\\.|\\-|\\'", ' ')
# remove all other punctuation
assignees$assignee_organization_clean <- str_remove_all(assignees$assignee_organization_clean, '[:punct:]')
assignees$assignee_organization_clean <- str_squish(assignees$assignee_organization_clean)

# Are the ones chosen by this 'Applicant' column actually the right choice for these data?
# Don't drag in all this extra data and the chance that the selected 'Applicant' is irrelevant to these data
dict <- dict[dict$Applicant %in% assignees$assignee_organization_clean &
               dict$Namestandard %in% assignees$assignee_organization_clean,]

write.csv(dict, '~/OneDrive - University of Exeter/data/plant_ip/data_indices/uspto_assignee_rename_dictionary_shortenedLW.csv', row.names = F)

assignees <- left_join(assignees, dict, by = c('assignee_organization_clean' = 'Applicant'))
table(is.na(assignees$Namestandard), is.na(assignees$assignee_organization_clean))
need_matches <- data.frame("Applicant" = sort(assignees$assignee_organization_clean[is.na(assignees$Namestandard) & !is.na(assignees$assignee_organization_clean)]))
writexl::write_xlsx(need_matches, '~/Desktop/need_matches.xlsx')

assignees <- data.frame(assignees)
rm_col <- which(colnames(assignees) == 'Namestandard')
assignees <- assignees[,-rm_col]

## 1. Read in manual work and improve ----
#dict <- read.csv('~/OneDrive - University of Exeter/data/plant_ip/data_indices/uspto_assignee_rename_dictionary_shortenedLW_manual.csv')
dict <- xlsx::read.xlsx('~/OneDrive - University of Exeter/data/plant_ip/data_indices/uspto_assignee_rename_dictionary_shortenedLW_manual.xlsx', sheetIndex = 1)
dict <- dict[,-which(colnames(dict) == 'notes')]
dict <- unique(dict)

length(unique(dict$assignee_organization_clean)) # 2814 assignees
length(unique(dict$assignee_organization_clean_standard)) # becomes 2246 assignees
2814-2246
# 568 records were reduced to 308 unique assignees
length(unique(dict$assignee_organization_clean_standard[duplicated(dict$assignee_organization_clean_standard) == T]))

# Join to by standard names to create the first link
assignees$assignee_organization_clean <- trimws(assignees$assignee_organization_clean)
dict$assignee_organization_clean <- str_squish(trimws(dict$assignee_organization_clean))
dict$assignee_organization_clean_standard <- str_squish(trimws(dict$assignee_organization_clean_standard))
assignees_link <- left_join(assignees, dict)
# make sure there are no NAs in the standard where there are values in the clean
table(is.na(assignees_link$assignee_organization_clean[!is.na(assignees_link$assignee_organization_clean_standard)]))

# Simplify so you are just working with those with org names
assignees_org <- assignees_link[!is.na(assignees_link$assignee_organization_clean_standard),]

# Join standard name with assignee id to create a key
## First reduce down to those that will be there standard (used) assignees;
standard_assignees <- unique(assignees_org[assignees_org$assignee_organization_clean == assignees_org$assignee_organization_clean_standard,])
# this drops 610 that were mistaken
nrow(assignees_org) - nrow(standard_assignees)

## Then isolate so that we are just working with the disambiguated ids and clean standard names
standard_assignees <- unique(standard_assignees[,c('assignee_id', 'assignee_organization_clean_standard')])
colnames(standard_assignees) <- c('assignee_id_disambiguated', 'assignee_organization_clean_standard')

## Then join to create the key from original to disambiguated
assignees_key <- left_join(assignees_org[,c('assignee_id', 'assignee_organization_clean', 'assignee_organization_clean_standard')], standard_assignees, by = 'assignee_organization_clean_standard')
# They should all have matches. If they do not it seems like some strange text encoding challenge
table(is.na(assignees_key$assignee_id_disambiguated))

assignees_key <- assignees_key[,-which(colnames(assignees_key) == 'assignee_organization_clean')]

assignees_id <- assignees['assignee_id']
assignees_disam <- left_join(assignees['assignee_id'], assignees_key[,c('assignee_id', 'assignee_id_disambiguated')])
# Fill in for the individuals with no new id
assignees_disam$assignee_id_disambiguated <- ifelse(is.na(assignees_disam$assignee_id_disambiguated), assignees_disam$assignee_id, assignees_disam$assignee_id_disambiguated)
assignees_disam <- left_join(assignees_disam, assignees, by = c('assignee_id_disambiguated' = 'assignee_id'))

saveRDS(assignees_disam, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_assignees_disambiguated.RDS')




