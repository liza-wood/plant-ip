library(stringr)
# Downloaded tables from here
# https://patentsview.org/download/data-download-tables
# And here is data dictionary
# https://patentsview.org/download/data-download-dictionary

# 1. Decide between API and TSV ----
## 1.a Look at the interests in the API data ----
df <- readRDS('data/all_pp_crop.RDS')
table(!is.na(df$govint_org_name)) #81 orgs
table(!(is.na(df$govint_raw_statement))) #83 statements

# What are the two statements with no interest assigned?
df$govint_raw_statement[(!is.na(df$govint_raw_statement) & is.na(df$govint_org_name)) &
            !is.na(df$govint_raw_statement)]

df$govint_org_name[(!is.na(df$govint_raw_statement) & is.na(df$govint_org_name)) &
                          !is.na(df$govint_raw_statement)] <- "United States Government"

## 1.b Look at the assignees in the TSV data ----
## How does this compare to tables downloaded?
int_org <- read.csv("data/gross_sampat/ext_pv_interest_statements/g_gov_interest_org.tsv", sep="\t")

## Restrict to the plant patents that I am dealing with (crops)
## (df$id should be with no leading zeroes; what was recognized by the API)
int_org_pp_crop <- unique(int_org[int_org$patent_id %in% df$id, ])
## The entities in above are more than what we have as assignees
length(unique(int_org_pp_crop$patent_id)) # 81, same as API; But there are duplicates
int_org_pp_crop$dup = duplicated(int_org_pp_crop$patent_id)
multiple_interest <- unique(int_org_pp_crop$patent_id[int_org_pp_crop$dup == T])
## What do these statements looks like...
df$govint_raw_statement[df$id %in% multiple_interest]
# They are NIFA + USDA, so just leave it as assigned in the API
mult_gov_int <- int_org_pp_crop$fedagency_name[int_org_pp_crop$patent_id %in% 
                                                 multiple_interest]
mult_gov_int 

# 2. Disambiguate: ----
## Think about classification
table(df$govint_org_name)

## Replace NIFA with DOA
df$govint_org_name[df$govint_org_name == "National Institute of Food and Agriculture"] <- "Department of Agriculture"

## Look at generic government interest ----
df$govint_raw_statement[df$govint_org_name == "United States Government" &
                          !is.na(df$govint_org_name)]

# Some of these say they do NOT have government interest:
df$govint_org_name[str_detect(df$govint_raw_statement, "the United States Government has no rights in the invention")&!is.na(df$govint_org_name)] <- NA

# Another mentions a USDA-NIFA-AFRI grant or Specfiality or Hatch Act
df$govint_org_name[str_detect(df$govint_raw_statement, "USDA\\-NIFA\\-AFRI|Specialty Crop Research Initiative|Hatch Act") & !is.na(df$govint_org_name)] <- "Department of Agriculture"

## Look again at generic
df$govint_raw_statement[df$govint_org_name == "United States Government" &
                          !is.na(df$govint_org_name)]

df$govint_org_specific = NA
df$govint_org_specific[df$govint_org_name == "United States Government" &
                         !is.na(df$govint_org_name) &
                         is.na(df$govint_org_specific)] <- "Generic"

## Look at USDA ----
df$govint_raw_statement[df$govint_org_name == "Department of Agriculture" &
                          !is.na(df$govint_org_name)]

# Hatch Act
# Including this one https://reeis.usda.gov/web/crisprojectpages/0184917-improvement-of-strawberry-and-raspberry-cultivars.html
df$govint_org_specific[df$govint_org_name == "Department of Agriculture" &
                         !is.na(df$govint_org_name) &
                         str_detect(df$govint_raw_statement, 'Hatch Act|Hatch Funds|HATCH project|NYG\\-632421')] <- "Hatch Act"

# NIFA
df$govint_org_specific[df$govint_org_name == "Department of Agriculture" &
                         !is.na(df$govint_org_name) &
                         str_detect(df$govint_raw_statement, 'Agriculture National Initiative for Competitive Grants Program|NIFA|National Institute of Food and Agriculture|Specialty Crop Research Initiative')] <- "NIFA"

# CRADA: https://www.ars.usda.gov/northeast-area/docs/what-is-a-crada/
df$govint_org_specific[df$govint_org_name == "Department of Agriculture" &
                         !is.na(df$govint_org_name) &
                         str_detect(df$govint_raw_statement, 'CRADA|Cooperative Research and Development Agreement')] <- "CRADA"

# Cooperative agreements: https://www.fsa.usda.gov/programs-and-services/cooperative-agreements/index#coopAgree
# And other
df$govint_org_specific[df$govint_org_name == "Department of Agriculture" &
                         !is.na(df$govint_org_name) &
                         str_detect(df$govint_raw_statement, 'Specific Cooperative Agreement')] <- "Cooperative Agreement"

# Extension
df$govint_org_specific[df$govint_org_name == "Department of Agriculture" &
                         !is.na(df$govint_org_name) &
                         str_detect(df$govint_raw_statement, 'Cooperative State Research, Education, and Extension Service')] <- "Extension"

# State
df$govint_org_specific[df$govint_org_name == "Department of Agriculture" &
                         !is.na(df$govint_org_name) &
                         str_detect(df$govint_raw_statement, 'Florida Department of Agriculture and Consumer Services')] <- "State Department of Agriculture"

# Look at those that are not specified
df$govint_raw_statement[df$govint_org_name == "Department of Agriculture" &
                          !is.na(df$govint_org_name) &
                          is.na(df$govint_org_specific)] 

df$govint_org_specific[df$govint_org_name == "Department of Agriculture" &
                          !is.na(df$govint_org_name) &
                          is.na(df$govint_org_specific)] <- "Generic USDA"

# Summarize and save ----
entity_counts <- df %>% 
  filter(!is.na(govint_org_name)) %>% 
  group_by(govint_org_name, govint_org_specific) %>% 
  count()

df_sh <- select(df, id, govint_org_name, govint_org_specific)
saveRDS(df_sh, 'data/gov_interest_classified.RDS')

