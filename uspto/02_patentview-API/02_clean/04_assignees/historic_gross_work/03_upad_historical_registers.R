# See what I should do with these registers...
library(tidyr)
df <- readRDS('data/all_pp_crop.RDS')
modern_reg <- readRDS("data/gross_sampat/ext_upad/modern_register.rds")
modern_reg <-  modern_reg %>% 
  mutate(patent_id = str_remove_all(patent_id, "(?<=PP)0{1,2}")) 
hist_reg <- readxl::read_xlsx("data/gross_sampat/Historical Register - Plant Patents.xlsx")
hist_reg <- hist_reg[hist_reg$`Patent Number` == 'Plant Pat. 60' & hist_reg$Box == 64,]

upad <- data.frame('id' = modern_reg$patent_id)
upad$upad_assignment_org_name <- ifelse(modern_reg$usda == T & modern_reg$assignment == T,
                                        "USDA",
                                 ifelse(modern_reg$hhs == T & modern_reg$assignment == T,
                                        "HHS",
                                 ifelse(modern_reg$state == T & modern_reg$assignment == T,
                                        "State", NA)))
upad$upad_license_org_name <- ifelse(modern_reg$usda == T & modern_reg$license == T,
                                        "USDA",
                              ifelse(modern_reg$hhs == T & modern_reg$license == T,
                                     "HHS",
                              ifelse(modern_reg$state == T & modern_reg$license == T,
                                     "State", NA)))
hist_new <- data.frame("id" = 'PP60',
                       "upad_assignment_org_name" = NA,
                       "upad_license_org_name" = 'USDA')

upad <- rbind(upad, hist_new)
df_sh <- select(df, id)
df_sh <- left_join(df_sh, upad)

saveRDS(df_sh, 'data/upad_classified.RDS')
