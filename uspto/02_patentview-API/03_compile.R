# Read in:
library(dplyr)
source('code/01_get_data/uspto/02_patent-search-API/02_clean/00_incorrect-ids.R')
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')
uspto <- tidyr::unnest(uspto, application, keep_empty = T)
uspto$filing_date <- lubridate::date(uspto$filing_date)
uspto$filing_year <- lubridate::year(uspto$filing_date)

uspto$patent_date <- lubridate::date(uspto$patent_date)
uspto$patent_year <- lubridate::year(uspto$patent_date)

uspto <- uspto[,c('patent_id', 'patent_type',
                  'patent_title', #'patent_abstract', These are replaced because some were missing
                  'patent_date', 'patent_year', 'filing_date', 'filing_year',
                  'application_id',
                  'gov_interest_statement', 
                  # these stay nested
                  'gov_interest_organizations',
                  'gov_interest_contract_award_numbers', 'assignees',
                  'inventors')]
uspto$incorrect <- ifelse(uspto$patent_id %in% incorrect_ids, T, F)
crops <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_crop_clean.RDS')
crops <- crops[, c('patent_id', 'ornamental', 'fao_crop_common', 'fao_class1', 'fao_class2')]
uspto <- left_join(uspto, crops)
abstracts <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_abstracts_clean.RDS')
uspto <- left_join(uspto, abstracts)
bins <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_varieties_binned_final.RDS')
uspto <- left_join(uspto, bins)
patent_citations <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_patent_citations_compiled.RDS')
uspto <- left_join(uspto, patent_citations)

## NEED TO EDIT, GOT THIS FROM PATENT BARGAIN
library(dplyr)
df <- readRDS(paste0(DATA_DIR, 'patent_bargain/df_00.RDS'))
df <- df[df$variety == T, c('patent_id', 'application_id', 'filing_date', 'patent_date',
                            'patent_title', 'claim1_text', 'all_claims')]
df$application_id = stringr::str_remove(df$application_id, "\\/")
family_df <- readRDS(paste0(DATA_DIR, 'patent_bargain/continuity_families.RDS'))

df <- left_join(df, family_df)
#saveRDS(df, paste0(DATA_DIR, 'patent_bargain/df_02.RDS'))


saveRDS(uspto, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_compiled_clean.RDS')

## just a quick look at the bins
table(uspto$variety)
table(uspto$variety, uspto$patent_year)
prop.table(table(uspto$variety, uspto$patent_year), margin = 2)
