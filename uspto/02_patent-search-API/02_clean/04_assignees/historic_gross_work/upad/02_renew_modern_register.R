library(dplyr)
library(stringr)
library(readxl)
library(data.table)

# Start with just the plant patents to make all of this a little easier on me
patents <- fread('data/gross_sampat/ext_upad/downloaded_uspto/documentid.csv')
patents <- patents[str_detect(patents$grant_doc_num, '^[Pp]'),]
patents <- patents %>%
  filter(grant_doc_num != "", !is.na(grant_doc_num), !is.na(grant_date)) %>%
  rename(patent_id = grant_doc_num)

# Load known entity crosswalk (primary)
primary_entities <- read_excel("data/gross_sampat/ext_upad/from_gross_sampat/entity_classification_pp.xlsx", sheet = "Entities")
colnames(primary_entities) <- tolower(colnames(primary_entities))
## Get the number of values from indeterminate to unknown
primary_entities$tagged <- rowSums(!is.na(primary_entities[c(which(colnames(primary_entities) == "indeterminate")):which(colnames(primary_entities) == "other/unknown")]))
## Keep those that have some row values
primary_entities <- primary_entities %>% 
  filter(tagged >= 1) %>% 
  distinct()

# Load known entity crosswalk (supplemental)
supplemental_entities <- read_excel("data/gross_sampat/ext_upad/from_gross_sampat/entity_classification_pp.xlsx", sheet = "Manual Supplement")
colnames(supplemental_entities) <- tolower(colnames(supplemental_entities))
## Get the number of values from indeterminate to unknown
supplemental_entities$tagged <- rowSums(!is.na(supplemental_entities[c(which(colnames(supplemental_entities) == "indeterminate")):which(colnames(supplemental_entities) == "other/unknown")]))
supplemental_entities <- supplemental_entities %>% 
  filter(tagged >= 1) %>% 
  distinct()

# Combine entity crosswalks
combined_entities <- bind_rows(primary_entities, supplemental_entities)
# Weird space problem
combined_entities$entity <- str_replace_all(combined_entities$entity, '\\s', ' ')
colnames(combined_entities)[26] <- 'other_unknown'

# Load known conveyance crosswalk
conveyance_text <- read_excel("data/gross_sampat/ext_upad/from_gross_sampat/conveyance_text_pp.xlsx", 
                              sheet = "Conveyances") %>%
  select(convey_text, assignment, license)

# Load assignment data
assignment <- fread("data/gross_sampat/ext_upad/downloaded_uspto/assignment.csv") 
assignment <- assignment[assignment$rf_id %in% patents$rf_id, c('rf_id', 'convey_text')]

# Merge in entity name
assignee <- fread("data/gross_sampat/ext_upad/downloaded_uspto/assignee.csv") %>%
  rename(entity = ee_name)
assignee <- assignee[assignee$rf_id %in% patents$rf_id, c('rf_id', 'entity')]

# Merge in categorized entities
assignment_m <- merge(assignment, assignee, by = "rf_id")

assignment_m <- merge(assignment_m, combined_entities, by = "entity")

# Allocate indeterminate cases and restrict to focal patents
assignment_usg <- assignment_m %>%
  #mutate(usg = ifelse(indeterminate == "X", "X", usg),
  #      other_unknown = ifelse(indeterminate == "X", "X", other_unknown)) %>%
  select(-indeterminate, -`non-usg`) %>%
  filter(usg == "X")

# Merge in categorized conveyances and filter conveyance texts
# convey text is also weird
conveyance_text$convey_text <- str_replace_all(conveyance_text$convey_text, '\\s', ' ')
assignment_usg <- merge(assignment_usg, conveyance_text, by = "convey_text") %>%
  filter(!(str_detect(convey_text, 
                     "SECURITY|LIEN|SEIZURE|DELINQUENT|TAXES|FORFEITURE|PLAINTIFF|DEFENDANT")))

# Convert to indicators
assignment_usg <- assignment_usg %>%
  mutate(across(c(usg:other_unknown, assignment, license), ~ ifelse(. == "X", 1, 0))) %>% 
  # code wouldn't allow me to do this in one function line
  mutate(across(c(usg:other_unknown, assignment, license), ~ ifelse(is.na(.), 0, .)))

# Identify source
assignment_usg$register_patent <- 1

# Reduce to transaction level
assignment_summary <- assignment_usg %>%
  group_by(rf_id) %>%
  summarise(across(c(register_patent, usg: other_unknown, assignment, license), max))

# Merge in patent number
final_data <- merge(assignment_summary, patents, by = "rf_id") %>%
  group_by(patent_id) %>%
  summarise(across(c(register_patent, usg:other_unknown, assignment, license), max))

# Save final dataset
saveRDS(final_data, "data/gross_sampat/ext_upad/modern_register.rds")
