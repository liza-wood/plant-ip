library(stringr)
library(dplyr)
library(ggplot2)

dt <- readRDS("~/OneDrive - University of Exeter/data/grin/grin_db_cut.RDS")
dt$year = str_extract(dt$date_received, '\\d{4}')
coop <- readRDS('~/OneDrive - University of Exeter/data/grin/cooperators.RDS')

l <- readRDS("~/OneDrive - University of Exeter/data/grin/grin_db_l_developed.RDS")

dev_vars <- dt[dt$accession %in% names(l),]
table(dev_vars$improvement_status)
dev_vars <- dev_vars[dev_vars$improvement_status %in% c("Cultivar", "Genetically Engineered", "Rootstock"),]
table(dev_vars$improvement_status)
dev <- data.table::rbindlist(l)
dev$coop_id <- str_extract(dev$`#MainContent_ctrlHistory_pnlDeveloped a`, '(?<=id\\=)\\d+')
cg <- c('CIAT Disclaimer', 'CIP Disclaimer', 'CIMMYT Disclaimer', 
        'ICRISAT Disclaimer', 'IRRI Disclaimer')

table(is.na(dev$`#MainContent_ctrlIPR_pnlIPR .panel-body`))
dev$ip <- ifelse(is.na(dev$`#MainContent_ctrlIPR_pnlIPR .panel-body`), "None",
                 ifelse(str_detect(dev$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 
                            '[Pp]atent'), 'Patent',
                 ifelse(str_detect(dev$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 
                            'Plant Variety Protection|PVP'), 'PVP',
                 ifelse(str_detect(dev$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 
                                   "FAO Standard Material Transfer Agreement"), 'FAO MTA',
                 ifelse(str_detect(dev$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 
                                   paste0(cg, collapse = "|")), 'CG Disclaimer',
                 ifelse(str_detect(dev$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 
                            "Restriction"), 'Restriction',     
                 ifelse(str_detect(dev$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 
                                   'Journal of Plant Registration'), 'Journal',
                 ifelse(str_detect(dev$`#MainContent_ctrlIPR_pnlIPR .panel-body`, 
                                   'Crop Science Registration'), 'Journal', 
                 
                        "None"))))))))

table(dev$ip)
table(is.na(dev$ip))

dev$ip_group <- ifelse(dev$ip %in% c("CG Disclaimer", "FAO MTA", "Journal",
                                     "Restriction"), "NGO register", dev$ip)

dev_ip <- unique(dev[,c('accession', 'ip', 'ip_group')])
dev_vars <- left_join(dev_vars, dev_ip)

# Developed varieties ----
dev_vars$ip_group <- factor(dev_vars$ip_group, c('Patent', 'PVP', 'NGO register', "None"))
dev_vars %>% 
  group_by(year, ip_group) %>% 
  count() %>% 
  ggplot(aes(x = year, y = n, fill = ip_group)) +
  geom_col() +
  theme_minimal() +
  labs(title = "Developed varieties deposited into GRIN", 
       y = "Number",
       x = "", fill = "") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# What is the deal with 2008/09 ----
vars08 = dev_vars[dev_vars$year == 2008 & !ip %in% c("PVP", "Patent"),]
table(vars08$improvement_status)
# Developed varieties (Un-protected) ----
dev_vars %>% 
  filter(!ip_group %in% c("Patent", "PVP")) %>% 
  group_by(year) %>% 
  count() %>% 
  ggplot(aes(x = year, y = n)) +
  geom_col() +
  theme_minimal() +
  labs(title = "Developed varieties deposited into GRIN", 
       subtitle = "Excluding PVP and patents",
       y = "Number",
       x = "") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Bring in cooperators ----
dev <- dev[!dev$ip_group %in% c("Patent", "PVP") & !is.na(dev$coop_id),]
dev <- dev[dev$accession %in% dev_vars$accession,]

dt_dev <- dplyr::left_join(dev[,c('accession', 'coop_id',
                           "#MainContent_ctrlNarrative_lblNarrative")], 
                    dt[,c('accession', 'heading', 'taxonomy', 'year',
                          'genus', 'subgenus', 'family', 'subfamily', 'tribe',
                          'common_name')])

dt_dev <- dplyr::left_join(dt_dev, coop)
table(is.na(dt_dev$type)) 
dt_dev <- dt_dev[!is.na(dt_dev$type),]

# Look at cooperators country ----
coop %>% 
  filter(coop_id %in% dt_dev$coop_id) %>% 
  group_by(country) %>% 
  count() %>% 
  arrange(-n) %>% 
  filter(n >=25) %>% 
  ggplot(aes(x = factor(country, .$country), y = n)) + 
  geom_col() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

dt_dev %>% 
  mutate(country = case_when(
    country == "Unknown" ~ "Unknown",
    country != "United States" ~ "Other",
    T ~ "United States"
  )) %>% 
  group_by(year, country) %>% 
  count() %>% 
  group_by(country) %>%
  arrange(year) %>%
  mutate(rolling_avg = zoo::rollmean(n, k = 5, fill = NA, align = "right")) %>%
  ggplot(aes(x = year, y = rolling_avg, color = country, group = country)) +
  geom_line() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(x = "", y = "Number of deposits (rolling average)", color = "",
       title = "Deposits by developer's country")

# Look at cooperators type ----
dt_dev$type[dt_dev$type == "X"] <- "Unknown"
table(duplicated(dt_dev$accession))

table(is.na(dt_dev$accession))
dup_ids <- unique(dt_dev$accession[which(duplicated(dt_dev$accession))])
dt_dev$has_public <- NA
for(i in 1:length(dup_ids)){
  temp_df <- dt_dev[dt_dev$accession == dup_ids[i],]
  if("12" %in% temp_df$type){
    dt_dev$has_public[dt_dev$accession == dup_ids[i]] <- T
  } else if("6" %in% temp_df$type){
    dt_dev$has_public[dt_dev$accession == dup_ids[i]] <- T
  } else if("8" %in% temp_df$type){
    dt_dev$has_public[dt_dev$accession == dup_ids[i]] <- T
  } else if("9" %in% temp_df$type){
    dt_dev$has_public[dt_dev$accession == dup_ids[i]] <- T
  } else {
    dt_dev$has_public[dt_dev$accession == dup_ids[i]] <- F
  }
}
table(dt_dev$has_public) # Do any of the multi-cooperators involve public actors?
table(is.na(dt_dev$has_public))

dt_dev2 <- unique(dt_dev[dt_dev$has_public == T | is.na(dt_dev$has_public),
                  c('accession', "#MainContent_ctrlNarrative_lblNarrative",
                    'year', 'genus', 'subgenus', 'common_name', 'country',
                    'type', 'has_public', 'coop_id', 'coop_info_clean')])
dt_dev2$public_types <- ifelse(dt_dev2$type %in% c("12"), "University",
                               ifelse(dt_dev2$type %in% c("6", "8", "9"), "Government",
                                      "Other"))

dt_dev2 <- dt_dev2[dt_dev2$country == "United States",]
table(duplicated(dt_dev2$accession))

# Who developed them? ----
dt_dev2 %>% 
  select(accession, year, public_types) %>% 
  group_by(year, public_types) %>% 
  count() %>% 
  group_by(public_types) %>%
  arrange(year) %>%
  mutate(rolling_avg = zoo::rollmean(n, k = 5, fill = NA, align = "right")) %>%
  filter(year >= 1950 & year <= 2021) %>% 
  ggplot(aes(x = as.numeric(year), y = rolling_avg, color = public_types, group = public_types)) +
  geom_line() + 
  theme_minimal() +
  labs(x = "", y = "Count (5-year rolling average)", fill = "", 
       title = "GRIN cultivar deposits (excluding USPTO & PVP)",
       subtitle = "US-based developers by sector",
       color = "Sector") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  +
  scale_x_continuous(breaks = seq(1950, 2020, by = 10))

saveRDS(dt_dev2, 'dt_dev2.RDS')
other2024 <- dt_dev2[dt_dev2$year == 2024,]

dt_dev2 %>% 
  select(accession, year, public_types) %>% 
  group_by(year, public_types) %>% 
  count() %>% 
  group_by(year) %>% 
  mutate(prop = n/sum(n)) %>% 
  group_by(public_types) %>%
  arrange(year) %>%
  mutate(rolling_avg = zoo::rollmean(prop, k = 5, fill = NA, align = "right")) %>%
  filter(year >= 1945) %>% 
  ggplot(aes(x = year, y = rolling_avg, color = public_types, group = public_types)) +
  geom_line() + 
  theme_minimal() +
  labs(x = "", y = "Proportion of deposites (rolling average)", fill = "", 
       title = "Proportion of US deposited cultivars by breeders' sector",
       color = "Sector") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
