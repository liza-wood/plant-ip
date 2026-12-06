library(dplyr)

df <- readRDS('data/all_pp_crop.RDS') %>% 
  select(id, title:issue_year, cited_patent_number, crop_name, fao_class1, fao_class2, source)
gov_int <- readRDS('data/gov_interest_classified.RDS')
assg <- readRDS('data/assignees_classified.RDS')
upad <- readRDS('data/upad_classified.RDS')

all_int <- left_join(df, assg)
all_int <- left_join(all_int, gov_int)
all_int <- left_join(all_int, upad)

# What is in each
## From assignments plainly from the data
table(all_int$assignee_type) # 617 universities, 49 fed government
## From manually looking into assignments and identifying co-assignee
nrow(all_int[all_int$govt_co_assignee == T &
                !(all_int$assignee_type %in% c(6,9)),]) # Added 2 for private with government co-assignee
## From UPAD assignee data
nrow(all_int[!is.na(all_int$upad_assignment_org_name) &
               !(all_int$assignee_type %in% c(6,9)),]) # Added 4
## From UPAD license data
nrow(all_int[!is.na(all_int$upad_license_org_name) &
               !(all_int$assignee_type %in% c(6,9)),]) # Added 1

# Assign overall government
## This is any government role, including university assignee
all_int$usg <- ifelse(all_int$assignee_type %in% c(6,8,9) |
                        all_int$govt_co_assignee == T |
                        !is.na(all_int$govint_org_name) | 
                        !is.na(all_int$upad_assignment_org_name) |
                        !is.na(all_int$upad_license_org_name), T, F)
table(all_int$usg) # 866
table(is.na(all_int$usg))

## This is any government role, excluding university assignee
all_int$usg_nouni <- ifelse(!is.na(all_int$govint_org_name) |
                     !is.na(all_int$upad_license_org_name) |
                     !is.na(all_int$upad_assignment_org_name) |
                       all_int$assignee_type == 6 | all_int$govt_co_assignee == T, T, F)
table(all_int$usg_nouni) # 145
table(is.na(all_int$usg_nouni))

## Government interest, no assignee considered
all_int$govint <- ifelse(!is.na(all_int$govint_org_name) | 
                            !is.na(all_int$upad_license_org_name), T, F)
table(all_int$govint) # 82
table(is.na(all_int$govint))

## Cited patents
all_int$cited_patent_number

saveRDS(all_int, 'data/independent_vars.RDS')
