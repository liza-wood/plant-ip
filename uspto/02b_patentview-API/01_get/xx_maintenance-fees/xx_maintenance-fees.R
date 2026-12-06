library(stringr)
library(tidyverse)
fee_df <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_patent_center_transactions.RDS')
status_df <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_patent_center_status.RDS')

uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')
source('~/rproj/plants/plant_ip/code/01_get_data/uspto/patent-view/02_clean/00_incorrect-ids.R')
uspto <- uspto[!(uspto$patent_id %in% incorrect_ids),]
uspto <- tidyr::unnest(uspto, application, keep_empty = T)
table(duplicated(uspto$patent_id)) # No duplicates

up <- uspto[uspto$patent_type == "utility",]
up$patent_year <- as.numeric(str_extract(up$patent_date, '\\d{4}'))
status_df <- dplyr::right_join(status_df, up)

status_df$maintenance_fee_expiration <- ifelse(str_detect(status_df$status, 'Patent Expired Due to NonPayment of Maintenance Fees'), status_df$status, NA)
status_df$maintenance_fee_expiration_date <- str_extract(status_df$maintenance_fee_expiration, '\\d{1,2}\\/\\d{1,2}\\/\\d{4}')
status_df$maintenance_fee_expiration_year <- as.numeric(str_extract(status_df$maintenance_fee_expiration_date, '\\d{4}'))

time_to_expire <- status_df %>% 
  group_by(patent_year, maintenance_fee_expiration_year) %>% 
  count()  %>% 
  filter(patent_year >= 2000) %>% 
  mutate(maintenance_fee_expiration_year = ifelse(is.na(maintenance_fee_expiration_year), patent_year, maintenance_fee_expiration_year),
         time = maintenance_fee_expiration_year-patent_year)

expired_count <- yearly_rate %>% 
  filter(maintenance_fee_expiration_year != patent_year) %>% 
  group_by(patent_year) %>% 
  summarize(later_expired_n = sum(n),
            avg_time_to_expire = round(mean(c(rep(time, n)))))

total_count <- yearly_rate %>% 
  group_by(patent_year) %>% 
  summarize(all_patents_n = sum(n)) %>% 
  left_join(expired_count) %>% 
  mutate(later_expired_n = ifelse(is.na(later_expired_n), 0, later_expired_n)) %>% 
  mutate(percent = later_expired_n/all_patents_n)


total_count %>% 
  ggplot(aes(x = patent_year, y = percent, 
             fill= avg_time_to_expire)) +
  geom_col()

