uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')
gov_int_orgs <- tidyr::unnest(uspto, gov_interest_organizations, keep_empty = T)
table(is.na(gov_int_orgs$level_one))
table(is.na(gov_int_orgs$level_two))
table(is.na(gov_int_orgs$level_three))
which(!is.na(gov_int_orgs$level_three))
gov_int_orgs[13065, 'level_one']
gov_int_orgs[13065, 'level_two']
gov_int_orgs[13065, 'level_three']
gov_int_orgs <- unique(c(gov_int_orgs$level_one, gov_int_orgs$level_two, gov_int_orgs$level_three))
gov_int_orgs <- sort(gov_int_orgs[!is.na(gov_int_orgs)])
gov_int_orgs

gov_int_contracts <- tidyr::unnest(uspto, gov_interest_contract_award_numbers, keep_empty = T)
unique(gov_int_contracts$award_number)

# I don't think I need save anything because it all just comes from the patent return

