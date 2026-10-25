## THIS IS ACTUALLY UNNECESSARY BECAUSE THERE IS NOTHING TO EDIT.
## IN THE COMPILE SCRIPT I JUST KEEP THEM AS IS
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')
table(is.na(uspto$gov_interest_statement)) # 318 government interest statements
gi_statement <- uspto[!is.na(uspto$gov_interest_statement), c('patent_id', 'gov_interest_statement',
                                                              'gov_interest_organizations')]
nrow(gi_statement) # 318 with statement, 2 don't list orgs, but one says none yet does list an org?

saveRDS(gi_statement, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_government_interest_statements_clean.RDS')

gi_org <- tidyr::unnest(uspto, gov_interest_organizations)
gi_org <- gi_org[!is.na(gi_org$level_one), c('patent_id', 'gov_interest_statement',
                                             'level_one', 'level_two', 'level_three')]
length(unique(gi_org$patent_id)) # 316 with GI orgs
# Otherwise all are in the si_statement
table(gi_org$patent_id %in% gi_statement$patent_id)

saveRDS(gi_org, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_government_interest_organizations_clean.RDS')

gi_contracts <- tidyr::unnest(uspto, gov_interest_contract_award_numbers)
gi_contracts <- gi_contracts[!is.na(gi_contracts$award_number), 
                             c('patent_id', 'gov_interest_statement',
                               'award_number')]
length(unique(gi_contracts$patent_id)) # 276 with specific contract numbers
# Otherwise all are in the si_statement
table(gi_contracts$patent_id %in% gi_statement$patent_id)

saveRDS(gi_contracts, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_government_interest_awards_clean.RDS')
