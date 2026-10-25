## Freshly taken from chatGPT
library(stringr)

# Function to clean text
cleanText <- function(data) {
  # Replace non-names and clerical errors
  data[data == "NULL" | data == "undisambiguated"] <- ""
  
  # Normalize to ASCII character set
  data <- iconv(data, to = "ASCII//TRANSLIT")
  
  # Preliminary corrections
  data <- sub("^by ", "", data)
  
  # Replace diacritics: v1
  data <- str_replace_all(data, "\\.ANG\\.", "A")
  data <- str_replace_all(data, "\\.ang\\.", "a")
  data <- str_replace_all(data, "\\.O slashed\\.", "O")
  data <- str_replace_all(data, "\\.o slashed\\.", "o")
  data <- str_replace_all(data, "\\.Ae butted\\.", "A")
  data <- str_replace_all(data, "\\.ae butted\\.", "a")
  data <- str_replace_all(data, "\\.Cedilla\\.", "C")
  data <- str_replace_all(data, "\\.cedilla\\.", "c")
  data <- str_replace_all(data, "\\.beta\\.", "ss")
  data <- str_replace_all(data, "\\.sup\\.th", "th")
  data <- str_replace_all(data, "M\\.sup\\.a", "")
  
  # Replace diacritics: v2
  # Please note that the regex and replacement patterns from Stata would need to be converted to R regex patterns
  # These replacements are repeated for v3 as well

  
  # Replace other punctuation conservatively
  data <- str_replace(data, '"', " ")
  data <- str_replace(data, "`", " ")
  data <- str_replace(data, "\\.", " ")
  data <- str_replace(data, ",", " ")
  data <- str_replace(data, "/", " ")
  data <- str_replace(data, "\\\\", " ")
  data <- str_replace(data, "\\(", " ")
  data <- str_replace(data, "\\)", " ")
  data <- str_replace(data, "\\{", " ")
  data <- str_replace(data, "\\}", " ")
  data <- str_replace(data, "<", " ")
  data <- str_replace(data, ">", " ")
  data <- str_replace(data, "-", " ")
  data <- str_replace(data, "_", " ")
  data <- str_replace(data, "!", " ")
  data <- str_replace(data, "@", " ")
  data <- str_replace(data, "#", " ")
  data <- str_replace(data, ":", "i")
  
  # Eliminate white space
  data <- str_trim(data)
  data <- str_squish(data)
  
  return(data)
}

# Load data
## How many assignees do I have from the patentview API?
df <- readRDS('data/all_pp_crop.RDS')
table(df$assignee != "") #3281 assignees
table(df$assignee != "" | df$inventor != "") # All contemporary have either an inventor or assignee

## How does this compare to tables downloaded?
# rawassignee is actually called g_assignee_not_disambiguated
entities <- read.csv("data/gross_sampat/ext_pv_assignees/g_assignee_not_disambiguated.tsv", sep="\t")
# Let's just see what we're dealing with here
entities_pp <- entities[str_detect(entities$patent_id, '^PP'), ]
# Restrict to the plant patents that I am dealing with (crops)
df$in_tsv <- df$id %in% entities_pp$patent_id
table(df$in_tsv) # 3281 in tsv, same as above


# Remove cases with missing assignees
entities_pp <- entities_pp[entities_pp$raw_assignee_organization != "", ]

# Restrict to US federal, state, county government 
## From data dictionary
## 1- Unassigned, 2 - US Company or Corporation, 3 - Foreign Company or Corporation, 
## 4 - US Individual, 5 - Foreign Individual, 6 - US Federal Government, 
## 7 - Foreign Government, 8 - US County Government, 9 - US State Government. 
## Note: A "1" appearing before any of these codes signifies part interest)

table(entities_pp$assignee_type)

## Check for US gov that may be mis-classified
which(str_detect(tolower(entities_pp$raw_assignee_organization), 
                 'united states of america|secretary of agriculture') & 
        !(entities_pp$assignee_type %in% c(6,8,9,16)))
entities_pp[13446,] # this is an error, should be 6
entities_pp[16398,] # this is an error, should be 6
entities_pp[22250,] # this is an error, should be 6
entities_pp[25255,] # this is an error, should be 6

entities_pp$assignee_type[13446] <- 6
entities_pp$assignee_type[16398] <- 6
entities_pp$assignee_type[22250] <- 6
entities_pp$assignee_type[25255] <- 6
## Getting all government and partial government, and US universities 
entities_pp_gov <- entities_pp[entities_pp$assignee_type %in% c(6,8,9,16) |
                              (entities_pp$assignee_type == 2 &
                               str_detect(tolower(entities_pp$raw_assignee_organization), 
                                          'university|research foundation')),]

# Convert to upper case
entities_pp_gov$organization <- toupper(entities_pp_gov$raw_assignee_organization)

# Remove those mis-classified as government
companies <- c('LACEBARK, INC.', 'TECNOVIV LLC', 'THE CONARD PYLE COMPANY', "Z'S NUTTY RIDGE, LLC")
entities_pp_gov <- entities_pp_gov[!(entities_pp_gov$organization %in% companies),]
entities_pp_gov$assignee_type = ifelse(entities_pp_gov$organization == 
                                         "BOARD OF REGENTS OF THE UNIVERSITY OF NEBRASKA-LINCOLN",
                                       9, entities_pp_gov$assignee_type)

# Clean up strings
entities_pp_gov$organization <- cleanText(entities_pp_gov$organization)

# Ignore partial interest
table(entities_pp_gov$assignee_type)
entities_pp_gov$assignee_type <- ifelse(entities_pp_gov$assignee_type == 16, 6, 
                                        entities_pp_gov$assignee_type)
# Collapse to entity level
entity_counts <- entities_pp_gov %>% 
  group_by(organization, assignee_type) %>% count()

# Manually clean each entity; there are less than 116
uc = c("REGENTS OF THE UNIVERSITY OF CALIFORNIA",
       "THE REGENTS OF THE UNIVERSITY OF CALIFORNIA",
       "THE REAGENTS OF THE UNIVERSITY OF CALIFORNIA",
       "UNIVERSITY OF CALIFORNIA",
       "THE REGENTS OF THE UNIVERSITY OF CA")
uga = c("UNIVERSITY OF GEORGIA RESEARCH FOUNDATION", 
        "UNIVERSITY OF GEORGIA RESEARCH FOUNDATION INC",
        "THE UNIVERSITY OF GEORGIA RESEARCH FOUNDATION INC",
        "UNIVERSITY OF GEORGIA RESEARCH FOUNDATION INC",
        "THE UNIVERSITY OF GEORGIA RESEARCH FOUNDATION",
        "UNIVERSITY OF GA RESEARCH FOUNDATION INC.")
ncsu = c("NORTH CAROLINA STATE UNIVERSITY", # Has different types
         "NORTH CAROLINA UNIVERSITY",
         "NORTH CAROLLNA STATE UNIVERSITY",
         "NORTHCAROLINA STATE UNIVERSITY")
unc = c("UNIVERSITY OF NORTH CAROLINA",
        "UNIVERSITY OF NORTH CAROLINA AT CHAPEL HILL",
        "UNIVERSITY OF NORTH CAROLINA AT CHARLOTTE")
usda = c("THE UNITED STATES OF AMERICA AS REPRESENTED BY THE SECRETARY OF AGRICULTURE",
         "THE UNITED STATES OF AMERICA AS REPRESENTED BY THE DEPARTMENT OF AGRICULTURE",
         "THE UNITED STATES OF AMERCIA AS REPRESENTED BY THE SECRETARY OF AGRICULTURE",
         "THE UNITED STATES OF AMERICA AS REPRESENTED BY THE SECRETARY AGRICULTURE")
cornell = c("CORNELL UNIVERSITY", 
            "CORNELL UNIVERSITY CORNELL CTR FOR TECHNOLOGY ENTERPRISE & COMMERCIALIZATION",
            "CORNELL RESEARCH FOUNDATION INC")
umn = c("REGENTS OF THE UNIVERSITY OF MINNESOTA",
        "UNIVERSITY OF MINNESOTA",
        "REGENTS OF THE UNIVERSITY OF MINN")
txam = c("TEXAS A&M UNIVERSITY SYSTEM", "THE TEXAS A&M UNIVERSITY SYSTEM",
         "TEXAS A & M UNIVERSITY SYSTEM", "THE TEXAS A&M UNIVERSITY")
ark = c("UNIVERSITY OF ARKANSAS", "THE BOARD OF TRUSTEES OF THE UNIVERSITY OF ARKANSAS",
        "UNIVERSITY OF ARKANSAS DIVISION OF AGRICULTURE", 
        "UNIVERSITY OF ARKANSAS AGRICULTURAL EXPERIMENT STATION",
        "ARKANSAS AGRICULTURAL EXPERIMENT STATION UNIVERSITY OF ARKANSAS",
        "BOARD OF TRUSTEES OF THE UNIVERSITY OF ARKANSAS",
        "THE BOARD OF TRUSTEES OF THE UNIVERSITY OF ARKANSAS N A.",
        "UNIVERSITY OF ARKANAS")
rutgers = c("RUTGERS UNIVERSITY", "RUTGERS THE STATE UNIVERSITY OF NEW JERSEY",
             "RUTGERS THE STATE UNIVERSITY", "RUTGERS THE STATE UNIVERSITY OF NEW JERSEY")
wu = c("WASHINGTON STATE UNIVERSITY", "WASHINGTON STATE UNIVERSITY RESEARCH FOUNDATION",
        "WASHINGTON STATE UNIVERSITY FOUNDATION")
uconn = c("UNIVERSITY OF CONNECTICUT", "THE UNIVERSITY OF CONNECTICUT",
          "UNIVERSITY OF CONNECTICUT OFFICE OF THE VICE PRESIDENT FOR RESEARCH",
          "UNIVERSITY OF CONNECTICUT TECHNOLOGY COMMERCIALIZATION SERVICES",
          "UNIVERSITY OF CONNECTICUT TECHNOLOGY COMMERIALIZATION SERVICES")
umich = c("MICHIGAN STATE UNIVERSITY", "BOARD OF TRUSTEES OF MICHIGAN STATE UNIVERSITY",
          "BOARD OF TRUSTEES OPERATING MICHIGAN STATE UNIVERSITY",
          "BOARD OF TRUSTEES A CONSTITUTIONAL CORP OPERATING MICHIGAN STATE UNIVERSITY",
          "BOARD OF TRUSTEES MICHIGAN STATE UNIVERSITY",
          "BOARD OF TRUSTESS OF MICHIGAN STATE UNIVERSITY")
ia = c("IOWA STATE UNIVERSITY RESEARCH FOUNDATION",
       "IOWA STATE UNIVERSITY RESEARCH FOUNDATION INC")
or = c("OREGON STATE UNIVERSITY",
       "STATE OF OREGON ACTING BY AND THROUGH THE STATE BOARD OF HIGHER EDUCATION ON BEHALF OF OREGON STATE UNIVERSITY",
       "STATE BOARD OF HIGHER EDUCATION ON BEHALF OF OREGON STATE UNIVERSITY",
       "STATE OF OREGON ACTING BY AND THROUGH THE STATE BOARD OF HIGHER EDUCATION ON BEHALF OF OREGON STATE UNIVERSITY",
       "THE STATE OF OREGON ACTING BY & THROUGH THE STATE BOARD OF HIGHER EDUCATION, ORGEON STATE UNIVERSITY",
       "THE STATE OF OREGON OREGON STATE UNIVERSITY")
la = c("BOARD OF SUPERVISORS OF LOUISIANA STATE UNIVERSITY AND AGRICULTURAL AND MECHANICAL COLLEGE",
       "THE BOARD OF SUPERVISORS OF LOUISIANA STATE UNIVERSITY AND AGRICULTURAL AND MECHANICAL COLLEGE",
       "BOARD OF SUPERVISORS OF LOUISIANA STATE UNIVERSITY AND A&M COLLEGE THROUGH THE LSU AG CENTER",
       "BOARD OF SUPERVISORS OF LOUISIANA STATE UNIVERSITY AND AGRICULTURAL AND MECHANICAL COLLEGE THROUGH THE LSU AGCENTER",
       "BOARD OF SUPERVISORS OF LOUISIANA STATE UNIVERSITY AND AGRICULTURE AND MECHANICAL COLLEGE")
il = c("UNIVERSITY OF ILLINOIS", "BOARD OF TRUSTEES OF THE UNIVERSITY OF ILLINOIS",
       "THE BOARD OF TRUSTEES OF THE UNIVERSITY OF ILLINOIS",
       "UNIVERSITY OF ILLINOIS FOUNDATION")
md = c("UNIVERSITY OF MARYLAND", "UNIVERSITY OF MARYLAND COLLEGE PARK")
tn = c("UNIVERSITY OF TENNESSEE RESEARCH FOUNDATION",
       "THE UNIVERSITY OF TENNESSEE RESEARCH CORPORATION",
       "UNIVERSITY OF TENNESSEE RESEARCH CORPORATION")
uf = c("UNIVERSITY OF FLORIDA", "THE UNIVERSITY OF FLORIDA BOARD OF TRUSTEES",
       "UNIVERSITY OF FLORIDA RESEARCH FOUNDATION INC", "THE UNIVERSITY OF FLORIDA",
       "UNIVERSITY OF FLORIDA BOARD OF TRUSTEES")
fam = c("FLORIDA A&M UNIVERSITY", "FLORIDA AGRICULTURAL AND MECHANICAL UNIVERSITY")
pd = c("PURDUE RESEARCH FOUNDATION",
       "PURSUE RESEARCH FOUNDATION")
wi = c("UNIVERSITY OF WISCONSIN",
       "WISCONSIN ALUMNI RESEARCH FOUNDATION", "UNIVERSITY OF WISCONSIN AT RIVER FALLS")
nb = c("BOARD OF REGENTS UNIVERSITY OF NEBRASKA LINCOLN",
       "BOARD OF REGENTS OF THE UNIVERSITY OF NEBRASKA",
       "THE BOARD OF REGENTS OF THE UNIVERSITY OF NEBRASKA",
       "BOARD OF REGENTS OF THE UNIVERSITY OF NEBRASKA LINCOLN",
       "BOARD OF REGENTS OF UNIVERSITY OF NEBRASKA")
ok = c("THE BOARD OF REGENTS FOR OKLAHOMA STATE UNIVERSITY",
       "OKLAHOMA STATE UNIVERSITY")
ndsu = c("NDSU RESEARCH FOUNDATION", "NDSU -RESEARCH FOUNDATION")
penst = c("PENN STATE RESEARCH FOUNDATION", "THE PENN STATE RESEARCH FOUNDATION")
suny = c("THE RESEARCH FOUNDATION OF STATE UNIVERSITY OF NEW YORK",
         "THE RESEARCH FOUNDATION OF STATE UNIVSERSITY OF NEW YORK",
         "SUNY RESEARCH FOUNDATION")
aust = c("STEPHEN F AUSTIN STATE UNIVERSITY", "STEPHEN R AUSTIN STATE UNIVERSITY")

private_uni = c("THE TRUSTEES OF THE UNIVERSITY OF PENNSYLVANIA",
                "VANDERBILT UNIVERSITY")
entities_pp_gov <- entities_pp_gov %>% 
  mutate(organization_disambiguated = case_when(
    organization %in% ark ~ ark[1],
    organization %in% aust ~ aust[1],
    organization %in% cornell ~ cornell[1],
    organization %in% fam ~ fam[1],
    organization %in% ia ~ ia[1],
    organization %in% il ~ il[1],
    organization %in% la ~ la[1],
    organization %in% md ~ md[1],
    organization %in% nb ~ nb[1],
    organization %in% ncsu ~ ncsu[1],
    organization %in% ndsu ~ ndsu[1],
    organization %in% ok ~ ok[1],
    organization %in% or ~ or[1],
    organization %in% pd ~ pd[1],
    organization %in% penst ~ penst[1],
    organization %in% rutgers ~ rutgers[1],
    organization %in% suny ~ suny[1],
    organization %in% tn ~ tn[1],
    organization %in% txam ~ txam[1],
    organization %in% uc ~ uc[1],
    organization %in% uconn ~ uconn[1],
    organization %in% uf ~ uf[1],
    organization %in% uga ~ uga[1],
    organization %in% umich ~ umich[1],
    organization %in% umn ~ umn[1],
    organization %in% unc ~ unc[1],
    organization %in% usda ~ usda[1],
    organization %in% wi ~ wi[1],
    organization %in% wu ~ wu[1],
    T ~ organization
  )) %>% 
  filter(organization != "VIRGINIA NURSERYMEN'S HORTICULTURE RESEARCH FOUNDATION INC") %>% 
  mutate(assignee_type_edited = case_when(
    organization_disambiguated %in% private_uni ~ 2,
    assignee_type == 6 ~ 6,
    T ~ 9
  ))

entity_counts <- entities_pp_gov %>% 
  group_by(organization_disambiguated, assignee_type_edited) %>% 
  count()

entity_counts$usg <- ifelse(entity_counts$assignee_type_edited == 6, T, F)
# Merge in categorized entities (not sure about this part, as it requires a separate categorized_entities dataframe)
# Note: The R code above provides equivalent functionality to the provided Stata code. However, the part related to merging categorized entities is not fully implemented as it requires the availability of a separate dataframe categorized_entities, which is not provided in the given Stata code. You would need to provide or create this dataframe separately and then merge it with entity_counts.
  