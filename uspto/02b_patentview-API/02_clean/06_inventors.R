library(stringr)
library(dplyr)
inventors <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_inventors_raw.RDS')

# 1. Missing data ----
## A. Missing location ----
table(is.na(inventors$inventor_lastknown_country))

## Right now I have only corrected the PPs, I don't know that will be necessary for anything else
inventors$inventor_lastknown_country[inventors$inventor_name_first == 'Christine P.' & inventors$inventor_name_last == 'Wolters'] <- "GB"
inventors$inventor_lastknown_country[inventors$inventor_name_first == 'Attilio' & inventors$inventor_name_last == 'Sonnoli, Jr.'] <- "IT"

## And these are US so I will zero in more closely
## This guy is with Rutgers
inventors$inventor_lastknown_country[inventors$inventor_name_first == 'Stephen A.' & inventors$inventor_name_last == 'Garrison'] <- "US"
inventors$inventor_lastknown_state[inventors$inventor_name_first == 'Stephen A.' & inventors$inventor_name_last == 'Garrison'] <- "NJ"
inventors$inventor_lastknown_latitude[inventors$inventor_name_first == 'Stephen A.' & inventors$inventor_name_last == 'Garrison'] <- 40.4862
inventors$inventor_lastknown_longitude[inventors$inventor_name_first == 'Stephen A.' & inventors$inventor_name_last == 'Garrison'] <- -74.4518
## This guy is from Minneapolis Oregon? Seems to be a typo, will group with Oregon
inventors$inventor_lastknown_country[inventors$inventor_name_first == 'John' & inventors$inventor_name_last == 'McFerson'] <- "US"
inventors$inventor_lastknown_state[inventors$inventor_name_first == 'John' & inventors$inventor_name_last == 'McFerson'] <- "OR"
inventors$inventor_lastknown_latitude[inventors$inventor_name_first == 'John' & inventors$inventor_name_last == 'McFerson'] <- 45.5202
inventors$inventor_lastknown_longitude[inventors$inventor_name_first == 'John' & inventors$inventor_name_last == 'McFerson'] <- -122.674

saveRDS(inventors, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_inventors_clean.RDS')