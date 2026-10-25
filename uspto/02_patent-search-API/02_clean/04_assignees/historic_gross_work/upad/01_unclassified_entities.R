library(dplyr)
library(stringr)
library(readxl)
library(data.table)

# Step 1: Classify entities as government agencies ----

# Start with just the plant patents to make all of this a little easier on me
patents <- fread('data/gross_sampat/ext_upad/downloaded_uspto/documentid.csv')
patents <- patents[str_detect(patents$grant_doc_num, '^[Pp]'),]
patents <- patents %>%
  filter(grant_doc_num != "", !is.na(grant_doc_num), !is.na(grant_date)) %>%
  rename(patent_id = grant_doc_num)
  
# Load known entity crosswalk
entities_cat <- read_excel("data/gross_sampat/ext_upad/from_gross_sampat/entity_classification.xlsx", sheet = "Entities")
colnames(entities_cat) <- tolower(colnames(entities_cat))
## Get the number of values from indeterminate to unknown
entities_cat$tagged <- rowSums(!is.na(entities_cat[c(which(colnames(entities_cat) == "indeterminate")):which(colnames(entities_cat) == "other/unknown")]))
## Keep those that have some row values
entities_cat <- entities_cat %>% 
  ## All rows should have at least one value, or else they wouldn't be in the entity list
  filter(tagged >= 1) %>% 
  ## Keep only these columns
  select(entity, starts_with("ct_"), starts_with("pct_"), usg)
## Save this object as categories entities

# Load assignment data
assignment <- fread("data/gross_sampat/ext_upad/downloaded_uspto/assignment.csv")
assignment <- assignment[assignment$rf_id %in% patents$rf_id, c('rf_id', 'convey_text')]

# Merge in conveyance type
conveyance <- fread("data/gross_sampat/ext_upad/downloaded_uspto/assignment_conveyance.csv")
conveyance <- conveyance[conveyance$rf_id %in% patents$rf_id, ]

assignment_m <- merge(assignment, conveyance, by = "rf_id", all.x = TRUE, all.y = FALSE)

# Identify select conveyances by name
## These are the text cues that suggest government license
assignment_m$cat1 <- str_detect(assignment_m$convey_text, "CONFIRMATORY LICENSE")
assignment_m$cat2 <- str_detect(assignment_m$convey_text, "EXECUTIVE ORDER 9424")
assignment_m$cat3 <- pmax(assignment_m$cat1, assignment_m$cat2, na.rm = TRUE)

# Cross-tabs; take a look at the conveyance assignment and the text categories
table(assignment_m$convey_ty, assignment_m$cat1)
table(assignment_m$convey_ty, assignment_m$cat2)
table(assignment_m$cat3)

# Identify alleged government conveyances
assignment_m$govern <- assignment_m$convey_ty == "govern"

# Restrict to focal transactions: government conveyances, as specified, or has the certain text
assignment_gov <- assignment_m[assignment_m$cat3 == 1 | assignment_m$govern == T,]

# Merge in entity name
assignee <- fread("data/gross_sampat/ext_upad/downloaded_uspto/assignee.csv")
assignee <- assignee[assignee$rf_id %in% patents$rf_id, ]

assignment_gov <- merge(assignment_gov, assignee, by = "rf_id", all.x = TRUE)
assignment_gov <- assignment_gov %>% rename(entity = ee_name)

# Collapse to entity level
entity_counts_gov <- assignment_gov %>% group_by(entity) %>% summarise(ct = n())

# Prep data to expand transactions for each entity
entity <- assignee %>% select(rf_id, ee_name) %>% rename(entity = ee_name) %>% 
  group_by(entity) %>% count()

# Expand to all transactions for each entity
# hard to know what is being merged here, but I think the thing data before the prep data phase
# and then what came out of prep data phase
merged_entities <- merge(entity, entity_counts_gov, by = "entity", all.x = TRUE)

# Collapse to entity level again
new_gov_entities <- merged_entities %>% group_by(entity) %>% 
  summarise(ct_all = sum(n), ct_gov = sum(ct)) %>% 
  filter(ct_gov > 0)

# Calculate percent of transactions that are government transactions
new_gov_entities$ct_gov <- ifelse(is.na(new_gov_entities$ct_gov), 0, new_gov_entities$ct_gov)
new_gov_entities$pct_gov <- new_gov_entities$ct_gov / new_gov_entities$ct_all

# Browse the uncategorized entities
new_gov_entities <- new_gov_entities[order(-new_gov_entities$ct_all),]
new_gov_entities
# I added these to a new Excel labeled PP

# Step 2: Further classify entities ----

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

# Prep assignment data
assignee_us <- assignee %>% 
  filter(ee_country %in% c("UNITED STATES", "NOT PROVIDED", "")) %>% 
  select(rf_id, ee_name) %>% 
  rename(entity = ee_name)

# Merge in categorized entities
assignee_us_m <- merge(assignee_us, combined_entities, by = "entity", all.x = TRUE)

# Merge them together
asignee_patents <- merge(assignee_us_m, patents, by = "rf_id", all = TRUE)

# Retrieve conveyance text
asignee_patents_m <- merge(asignee_patents, assignment, by = "rf_id", all.x = TRUE)

# OPTIONAL: Merge with additional government interest dataset
# government_data <- fread("../Register Dataset.dta")
# merged_data <- merge(merged_data, government_data, by = "patent_id", all.x = TRUE)

# Code to filter non-government entities based on regex
library(stringr)
filtered_assignees <- asignee_patents_m %>% 
  filter(!str_detect(entity, paste(c("COMPANY", "CORPORATION", "INCORPORATED", "PARTNERSHIP",
                                       "LIMITED", "UNIVERSITY", "COLLEGE", "CO\\.", "CORP\\.",
                                       "INC\\.", "L\\.L\\.C", "L\\.P", "LLP", "LLC", "LTD", 
                                       " LP", " INC", " CORP", " CO", "BANK", "TRUST",
                                       "AGENT", "ESTATE"), collapse = "|")))

sort(unique(filtered_assignees$entity))
# Identify government entities
filtered_assignees$usa <- 0
filtered_assignees$usa[str_detect(filtered_assignees$entity, "AGRICULTURE, THE SECRETARY OF, THE UNITED STATES OF AMERICA")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "AGRICULTURE, THE UNITED STATES OF AMERICA, AS REPRESENTED")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "AGRICULTURE, UNITED STATES OF AMERICA, AS REPRESENTED BY THE SECRETARY")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "AGRICULTURE, UNITED STATES OF AMERICA, THE AS REPRESENTED BY THE SECRETARY")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "AGRICULTURE, UNITED STATES OF AMERICA, THE, AS REPRESENTED BY THE SECRETARY")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "AGRICULTURE, UNITED STATES OF AMERICA, THE, AS REQUESTED BY THE SECRETARY")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "AGRICULTURE, UNITED STATES, AS REPRESENTED BY THE SECRETARY OF AGRICULTURE")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "CITY OF MILWAUKEE")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "CITY OF ROSEMEAD")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "SECRETARY OF AGRICULTURE, THE UNITED STATES OF AMERICA, AS REPRESENTED BY THE")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "SECRETARY OF AGRICULTURE, UNITED STATES OF AMERICA, AS REPRESENTED BY THE, THE")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "THE UNITED STATES OF AMERICA AS REPRESENTED BY THE SECRETARY OF AGRICULTURE")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "THE UNITED STATES OF AMERICA, AS REPRESENTED BY THE SECRETARY OF AGRICULTURE")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "THE UNITED STATES OF AMERICA, AS REPRESENTED BY THE SECRETARY OF AGRICULTUTE")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "UNITED STATES DEPARTMENT OF AGRICULTURE")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "UNITED STATES OF AMERICA")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "UNITED STATES OF AMERICA, AS REPRESENTED BY THE SECRETARY OF AGRICULTURE")] <- 1
filtered_assignees$usa[str_detect(filtered_assignees$entity, "UNITED STATES OF AMERICA, THE, AS REPRESENTED BY THE SECRETARY OF AGRICULTURE")] <- 1

# Restrict to government entities
government_entities <- filtered_assignees %>% filter(usa == 1)

# Collapse to entity level
government_entities_count <- government_entities %>% 
  group_by(entity) %>% summarise(ct = n())
# I added this to the manual spreadsheet

# Step 3: Classify conveyance text associated with government entities ----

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

# load known conveyance crosswalk
conveyance_text <- read_excel("data/gross_sampat/ext_upad/from_gross_sampat/conveyance_text.xlsx")

# Load assignment and assignee data
## Already loaded
assignee <- rename(assignee, entity = ee_name)

# Merge in entity name
assignment_m <- merge(assignment, assignee, by = "rf_id", all.x = TRUE)

# Merge in categorized entities
combined_entities$entity[10] == assignment_m$entity[1478]
combined_entities$entity <- str_replace_all(combined_entities$entity, '\\s', ' ')
combined_entities$entity[10] == assignment_m$entity[1478]

assignment_m <- left_join(assignment_m, combined_entities, by = "entity")

# Restrict to government entities
government_entities <- assignment_m %>% filter(usg == "X")

# Collapse to conveyance text level
conveyance_summary <- government_entities %>% group_by(convey_text) %>% 
  summarise(ct = n())

# Merge in categorized conveyances
conveyance_summary <- merge(conveyance_summary, select(conveyance_text, -ct), 
                            by = "convey_text", all.x = TRUE)

# Drop government interest conveyances that don't reflect government funding
non_gov_interest_phrases <- c("SECURITY", "LIEN", "SEIZURE", "DELINQUENT", "TAXES", "FORFEITURE", "PLAINTIFF", "DEFENDANT")
conveyance_summary <- conveyance_summary %>% 
  filter(!str_detect(convey_text, paste(non_gov_interest_phrases, collapse = "|")))

# I pasted these into conveyance text pp

