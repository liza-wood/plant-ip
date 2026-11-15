# Combine historic and contemporary
library(dplyr)
cont <- readRDS('data/pp_crop.RDS')
cont[cont == ""] <- NA
hist <- read.csv('~/Desktop/Desktop2025/plant_ip_data/historic_pp_crop_manual.csv')
hist[hist == ""] <- NA

colnames(cont) <- tolower(colnames(cont))
colnames(cont)
colnames(cont)[which(colnames(cont) == "inventor_city_um")] <- "inventor_city"
colnames(hist)
cont$uspc = str_extract(cont$uspcs_subclass_id, '\\d{3}')
cont$full_text = NA
# Make id have no leading zeros and no trailing weird numbers
cont$id <- ifelse(!is.na(cont$id_edited), cont$id_edited, cont$id)
cont$source = "patentR"

cont <- select(cont, id, wku, title, abstract, app_date, issue_date, app_year, issue_year,
               inventor, inventor_city, inventor_country, cited_patent_number,
               assignee, icl_class, uspc, references, abstract, full_text,
               crop_name, crop_name_scientific, fao_class1, fao_class2, 
               assignee_type:govint_raw_statement, source)
cont$app_date <- lubridate::date(cont$app_date)
cont$issue_date <- lubridate::date(cont$issue_date)
#hist$id_edited = ""
hist$wku = NA
hist$app_date = NA
hist$app_year = NA
hist$issue_year = lubridate::year(hist$issue_date)
hist$icl_class = NA
hist$references = NA
hist$full_text = hist$abstract
hist$abstract = hist$claim_clean
hist$assignee_organization = hist$assignee
hist$assignee_first_name = NA
hist$assignee_last_name = NA
hist$assignee_latitude = NA
hist$assignee_longitude = NA
hist$assignee_state = NA
hist$assignee_country = NA
hist$inventor_county_fips = NA
hist$inventor_state = NA
hist$inventor_latitude = NA
hist$inventor_longitude = NA
hist$num_claims = NA
hist$govint_contract_award_number = NA
hist$govint_org_id = NA
hist$govint_org_level_one = NA
hist$govint_org_level_two = NA
hist$govint_org_level_three = NA
hist$govint_org_name = NA
hist$govint_raw_statement = NA
hist$source = "historical_ocr"
hist <- select(hist, colnames(cont))
hist$app_date <- lubridate::date(hist$app_date)
hist$issue_date <- lubridate::date(hist$issue_date)


df <- rbind(hist, cont)

# I altered the FAO class so that basil and mint were listed as aromatic, not as medicinal
df <- filter(df, !(fao_class1 %in% c('grasses_fodder', 'medicinal', 'non_food')))
table(df$source)
saveRDS(df, 'data/all_pp_crop.RDS')
