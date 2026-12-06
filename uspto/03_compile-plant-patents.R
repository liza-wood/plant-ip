# Combine historic and contemporary
library(dplyr)
cont <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_compiled_clean.RDS')
cont[cont == ""] <- NA
hist <- read.csv('~/Desktop/oldR-mayNeed/plant_ip_data/historic_pp_crop_manual.csv')
hist[hist == ""] <- NA

colnames(cont)
colnames(hist)

colnames(hist)[which(colnames(hist) == "id")] <- "patent_id"
colnames(hist)[which(colnames(hist) == "issue_date")] <- "patent_date"
colnames(hist)[which(colnames(hist) == "title")] <- "patent_title"
colnames(hist)[which(colnames(hist) == "crop_name")] <- "fao_crop_common"
colnames(hist)[which(colnames(hist) == "claim_clean")] <- "patent_abstract"
colnames(hist)[which(colnames(hist) == "inventor")] <- "inventors"


hist$patent_date <- lubridate::date(hist$patent_date)
hist$patent_year <- lubridate::year(hist$patent_date)
hist$patent_type <- "plant historic"

hist$filing_date = NA
hist$filing_year = NA
hist$application_id = NA
hist$gov_interest_statement = NA
hist$gov_interest_organizations = NA
hist$gov_interest_contract_award_numbers = NA
hist$assignees = NA
# For later
hist$assignee_organization = hist$assignee
hist$assignee_first_name = NA
hist$assignee_last_name = NA
hist$assignee_latitude = NA
hist$assignee_longitude = NA
hist$assignee_state = NA
hist$assignee_country = NA

hist$num_claims = NA


hist <- select(hist, colnames(cont))
hist$app_date <- lubridate::date(hist$app_date)
hist$issue_date <- lubridate::date(hist$issue_date)


df <- rbind(hist, cont)

# I altered the FAO class so that basil and mint were listed as aromatic, not as medicinal
df <- filter(df, !(fao_class1 %in% c('grasses_fodder', 'medicinal', 'non_food')))
table(df$source)
saveRDS(df, 'data/all_pp_crop.RDS')
