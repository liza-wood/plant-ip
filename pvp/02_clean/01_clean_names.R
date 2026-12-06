library(tidyverse)

df <- readxl::read_xlsx('~/OneDrive - University of Exeter/data/plant_ip/data_raw/pvp/PVPOApplicationStatus.xlsx')
df <- janitor::clean_names(df)
df$issue_year <- ifelse(df$issued_date == "", NA, year(mdy(df$issued_date)))
table(df$issue_year)
table(is.na(df$issue_year)) # I do not want abandoned or un-issued applications
df <- df[!is.na(df$issue_year),]

df$id <- ifelse(nchar(df$application_number) == 7, 
                 paste0(0,0, df$application_number),
                 ifelse(nchar(df$application_number) == 8, 
                        paste0(0, df$application_number),
                        df$application_number))

df$experimental_name[df$experimental_name == "____" & 
                       !is.na(df$experimental_name)] <- NA
df$experimental_name[df$experimental_name == "-" & 
                       !is.na(df$experimental_name)] <- NA
df$experimental_name[df$experimental_name == "." & 
                       !is.na(df$experimental_name)] <- NA
df$experimental_name <- str_remove_all(df$experimental_name, "^\\<|\\>$")
# Separate
# , ; or x & *

# Manual
df$experimental_name[df$application_number == 9800051] <- 'Piquante; PT1950'
df$experimental_name <- str_remove_all(df$experimental_name, '€')
df$experimental_name[df$application_number == 200500314] <- 'PST-2J$'
df$experimental_name[df$application_number == 202000153] <- '470249'
df$experimental_name[df$application_number == 202000052] <- NA
# error also in the main name
df$experimental_name[df$application_number == 200200004] <- '91426E39'
df$variety_name[df$application_number == 200200004] <- 'Dawson'

# for those that just have breeding history, remove
df$experimental_name[df$application_number == 200200107] <- NA
df$experimental_name[df$application_number == 9700357] <- NA
df$experimental_name[df$application_number == 201200095] <- NA
df$experimental_name[df$application_number == 8700134] <- NA
df$experimental_name[df$application_number == 8800149] <- NA
df$experimental_name[df$experimental_name %in% c('from Burpee, 1973',
                                                 'from Burpee, 1974')] <- NA
df$experimental_name[df$experimental_name == 'Q36313 x Hyb-7'] <- NA


df$experimental_name[df$application_number == 202000212] <- 'SV9203GV'
df$experimental_name[df$experimental_name == '79-839 RZlettuce'] <- '79-839 RZ'

# these are just the IDs and then the date
df$experimental_name <- ifelse(str_detect(df$experimental_name,
                                          '\\- 12\\/22\\/14$|\\- 2\\/6\\/2013$|^7\\/1\\/2003$|7600070\\-4\\/28\\/76'), NA, df$experimental_name)
df$experimental_name <- str_remove_all(df$experimental_name, "Filing Date \\d{1,2}\\/\\d{1,2}\\/\\d{4}")

df$experimental_name[df$experimental_name == 'PST-8SO; 4/18/96'] <- 'PST-8SO'
df$experimental_name[df$experimental_name == 'PST-R6SB   201500205 - 1/16/15'] <- 'PST-R6SB'

df$experimental_name <- str_remove_all(df$experimental_name, "\\[Pure\\-Seed\\]")

df$experimental_name[df$experimental_name == 'PST-A418 PST-418'] <- 'PST-A418; PST-418'
df$experimental_name[df$experimental_name == 'PST-1701 A95-1701'] <- 'PST-1701; A95-1701'
df$experimental_name[df$experimental_name == 'PST-731 A98-731'] <- 'PST-731; A98-731'
df$experimental_name[df$experimental_name == 'A98-739 PST-739'] <- 'A98-739; PST-739'

df2 <- separate(df, experimental_name, sep = ";|,| and | or ", 
         into = paste0('experimental_name', 1:3))


df2$experimental_name1 <- ifelse(df2$variety_name == df2$experimental_name1, NA, df2$experimental_name1)
df2 <- pivot_longer(df2, cols = paste0('experimental_name', 1:3),
                    names_to = 'exp_name_num', values_to = 'experimental_name') %>% 
  filter(exp_name_num == 'experimental_name1' | 
           (!is.na(experimental_name)))
df2$experimental_name <- trimws(df2$experimental_name)
df2$experimental_name <- str_remove_all(df2$experimental_name, '\\d{1,2}\\/\\d{1,2}\\/{2,4}')
df2$experimental_name[df2$experimental_name == ""] <- NA
            
df2$experimental_name <- str_remove_all(df2$experimental_name, "^\\(|\\)$")
df2$experimental_name <- str_remove_all(df2$experimental_name, "\\'")
df2$experimental_name <- str_remove_all(df2$experimental_name, '\\"')

saveRDS(df2, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/pvp/pvp01.rds')



