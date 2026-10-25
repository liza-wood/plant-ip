library(stringr)
library(dplyr)
ros <- read.csv('~/OneDrive - University of Exeter/data/plant_ip/data_raw/ros/_pcs_oa.csv')
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')
head(ros)
head(uspto$patent_id)

id_pattern <- paste0("\\-", paste0(tolower(uspto$patent_id), collapse = "\\-|\\-"), "\\-")
ros_plants <- ros[str_detect(ros$patent, id_pattern),]

sort(ros_plants$patent)[1:5]
sort(ros_plants$patent)[(nrow(ros_plants) - 5):nrow(ros_plants)]

ros_plants$country <- str_extract(ros_plants$patent, '^[a-z]{2}')
ros_plants$patent_id <- str_extract(ros_plants$patent, '\\d{4,12}|pp\\d{4,8}')
ros_plants$version <- str_extract(ros_plants$patent, '[a-z]{0,2}\\d{0,2}$')

ros_plants <- ros_plants[ros_plants$country == "us",]
saveRDS(ros_plants, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_ros.RDS')

pq <- readr::read_tsv('~/OneDrive - University of Exeter/data/plant_ip/data_raw/ros/pqrs_dataset.tsv')
inventors <- tidyr::unnest(uspto, inventors) %>% select(inventor_id) %>% unique()
pq_plant_inventors <- pq %>% 
  filter(inventor_id %in% inventors$inventor_id) %>% 
  select(-c(`...1`)) %>% unique()

saveRDS(pq_plant_inventors, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/pq_plant_inventors.RDS')
