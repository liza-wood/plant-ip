library(stringr)
library(dplyr)
## Bin patents into categories
source('code/01_get_data/uspto/patent-view/02_clean/00_incorrect-ids.R')
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')
assignees <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_assignees_raw.RDS')
uspto <- uspto[!(uspto$patent_id %in% incorrect_ids),]

# This is just to remove the handful that were from the incorrect patents
uspto_assignees <- tidyr::unnest(uspto, assignees)
assignees <- assignees[assignees$assignee_id %in% uspto_assignees$assignee_id,]


# Downloaded tables from here
# https://patentsview.org/download/data-download-tables
# And here is data dictionary
# https://patentsview.org/download/data-download-dictionary


# Manual !
# Bartel individual = BARTELS BREEDING B V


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

# 1. Decide between API and TSV ----
## 1.a Look at the assignees in the API data ----
uspto_assignees <- tidyr::unnest(uspto, assignees)
table(uspto$patent_id %in% unique(uspto_assignees$patent_id))

## 1.b Look at the assignees in the TSV data ----
## How does this compare to tables downloaded?
entities <- read.csv("data/gross_sampat/ext_pv_assignees/g_assignee_not_disambiguated.tsv", sep="\t")
entities_pp <- entities[str_detect(entities$patent_id, '^PP'), ]

## Restrict to the plant patents that I am dealing with (crops)
## (df$id should be with no leading zeroes; what was recognized by the API)
entities_pp_crop <- unique(entities_pp[entities_pp$patent_id %in% df$id, ])
## The entities in above are more than what we have as assignees
table(!is.na(df$assignee[df$source == "patentR"]))
## This is because there are duplicates! there are multiple assignees...
length(unique(entities_pp_crop$patent_id)) # this is the same
entities_pp_crop$dup = duplicated(entities_pp_crop$patent_id)
multiple_assignees <- unique(entities_pp_crop$patent_id[entities_pp_crop$dup == T])
## Which of these multiple assignees include the government
table(entities_pp_crop$assignee_type[entities_pp_crop$patent_id %in% multiple_assignees])
mult_gov_assignee <- entities_pp_crop$patent_id[entities_pp_crop$assignee_type == 6 &  entities_pp_crop$patent_id %in% multiple_assignees]
## How are these classified in the API?
df$assignee_type[df$id %in% mult_gov_assignee]
df$assignee[df$id %in% mult_gov_assignee]
## Almost all are universities and so it will not make a difference
## But there is one company: Fall Creek Farm and Nursery Inc. 
## Change it up so that the assignee is the university but later add a government assignee column
df$assignee_organization[df$id == mult_gov_assignee[1]] <- "Cornell University"
df$assignee_type[df$id == mult_gov_assignee[1]] <- 9
df$assignee[df$id == mult_gov_assignee[2]]
df$assignee_organization[df$id == mult_gov_assignee[2]] <- "The Regents of the University of California"
df$assignee_type[df$id == mult_gov_assignee[2]] <- 9
df$assignee[df$id == mult_gov_assignee[3]] # already uni
df$assignee[df$id == mult_gov_assignee[4]] # already uni
df$assignee[df$id == mult_gov_assignee[5]]
df$assignee[df$id == mult_gov_assignee[6]]
df$assignee[df$id == mult_gov_assignee[7]]
df$assignee_organization[df$id == mult_gov_assignee[7]] <- "University of Georgia Research"
df$assignee_type[df$id == mult_gov_assignee[7]] <- 9
df$assignee[df$id == mult_gov_assignee[8]]
df$assignee[df$id == mult_gov_assignee[9]]
df$assignee[df$id == mult_gov_assignee[10]]
df$assignee_organization[df$id == mult_gov_assignee[10]] <- "Cornell University"
df$assignee_type[df$id == mult_gov_assignee[10]] <- 9
df$assignee[df$id == mult_gov_assignee[11]]
df$assignee[df$id == mult_gov_assignee[12]]
df$assignee_organization[df$id == mult_gov_assignee[12]] <- "The Board of Trustees of the University of Arkansas"
df$assignee_type[df$id == mult_gov_assignee[12]] <- 9
df$assignee[df$id == mult_gov_assignee[13]]
df$assignee_organization[df$id == mult_gov_assignee[13]] <- "Fall Creek Farm and Nursery Inc."
df$assignee_type[df$id == mult_gov_assignee[13]] <- 2
df$assignee[df$id == mult_gov_assignee[14]]
df$assignee_organization[df$id == mult_gov_assignee[14]] <- "The University of Florida"
df$assignee_type[df$id == mult_gov_assignee[14]] <- 9
df$assignee[df$id == mult_gov_assignee[15]]
df$assignee[df$id == mult_gov_assignee[16]]
df$assignee[df$id == mult_gov_assignee[17]]
df$assignee_organization[df$id == mult_gov_assignee[17]] <- "Florida Foundation Seed Producers Inc."
df$assignee_type[df$id == mult_gov_assignee[17]] <- 2
df$assignee[df$id == mult_gov_assignee[18]]
df$assignee[df$id == mult_gov_assignee[19]]
df$assignee_organization[df$id == mult_gov_assignee[19]] <- "NORTH CAROLINA STATE UNIVERSITY"
df$assignee_type[df$id == mult_gov_assignee[19]] <- 9
df$assignee[df$id == mult_gov_assignee[20]]
df$assignee[df$id == mult_gov_assignee[21]]
df$assignee[df$id == mult_gov_assignee[22]]

## Add a column about has university as co-assignee
df$govt_co_assignee <- ifelse(df$id %in% mult_gov_assignee, T, F)
# manually looking in historic, this one also has a government co-assignees
df$assignee[df$id == "PP3134"]
df$assignee[df$id == "PP60"]
df$govt_co_assignee[df$id == "PP60"] <- T
df$govt_co_assignee[df$id == "PP3134"] <- T
# 2. Standardize assignee types for individuals ----
## In the case of historic patents, I classified inventors AND inventors to other
## individual assignees as the 4 or 5 category (US or foreign individuals)
## For consistency, add types so that inventors without any assignees are considered
## individuals assigness, based on inventor_country
table(is.na(df$inventor_country))
test <- df[is.na(df$assignee_type) & is.na(df$inventor_country),]
table(df$inventor_country)
table(is.na(df$assignee_type))
df$assignee_type <- ifelse(is.na(df$assignee_type) & 
                             # for now this ignores inventor teams from multiple countries
                             str_detect(df$inventor_country, "United States"), 4,
                           ifelse(is.na(df$assignee_type) & !is.na(df$inventor_country), 5, 
                                  df$assignee_type))
# Still have 103 unassigned who are just missing info
# This seems like an error from patentR
table(is.na(df$assignee_type))
df$assignee_organization[is.na(df$assignee_type)]
df$id[is.na(df$assignee_type)]
# Manually assign
df$inventor[df$id == "PP4873"] <- "Allan A. Corrin"
df$inventor_country[df$id == "PP4873"] <- "United States"
df$inventor[df$id == "PP4874"] <- "Allan A. Corrin"
df$inventor_country[df$id == "PP4874"] <- "United States"
df$inventor[df$id == "PP4890"] <- "Albert B. Cook"
df$inventor_country[df$id == "PP4890"] <- "United States"
df$inventor[df$id == "PP4900"] <- "William P. Marsland"
df$inventor_country[df$id == "PP4900"] <- "United States"
df$inventor[df$id == "PP5178"] <- "John M. Garabedian"
df$inventor_country[df$id == "PP5178"] <- "United States"
df$inventor[df$id == "PP7843"] <- "Chris F. Zaiger;Leith M. Gardner;Gary N. Zaiger;Grant G. Zaiger"
df$inventor_country[df$id == "PP7843"] <- "United States"
df$inventor[df$id == "PP7975"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP7975"] <- "United States"
df$inventor[df$id == "PP7976"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP7976"] <- "United States"
df$inventor[df$id == "PP7977"] <- "Mary W. Eubanks"
df$inventor_country[df$id == "PP7977"] <- "United States"
df$inventor[df$id == "PP8002"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP8002"] <- "United States"
df$inventor[df$id == "PP8003"] <- "Chris F. Zaiger;Leith M. Gardner;Gary N. Zaiger;Grant G. Zaiger"
df$inventor_country[df$id == "PP8003"] <- "United States"
df$inventor[df$id == "PP8008"] <- "Jean-Pierre Darnaud;Jean Prim;Gabriel Tarte"
df$inventor_country[df$id == "PP8008"] <- "France"
df$inventor[df$id == "PP8034"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8034"] <- "United States"
df$inventor[df$id == "PP8037"] <- "Eric Wuhl"
df$inventor_country[df$id == "PP8037"] <- "United States"
df$inventor[df$id == "PP8038"] <- "Frank T. Matoba"
df$inventor_country[df$id == "PP8038"] <- "United States"
df$inventor[df$id == "PP8039"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8039"] <- "United States"
df$inventor[df$id == "PP8057"] <- "Michael R. Gerawan"
df$inventor_country[df$id == "PP8057"] <- "United States"
df$inventor[df$id == "PP8067"] <- "Michael R. Gerawan"
df$inventor_country[df$id == "PP8067"] <- "United States"
df$inventor[df$id == "PP8068"] <- "Michael R. Gerawan"
df$inventor_country[df$id == "PP8068"] <- "United States"
df$inventor[df$id == "PP8070"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8070"] <- "United States"
df$inventor[df$id == "PP8071"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8071"] <- "United States"
df$inventor[df$id == "PP8085"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8085"] <- "United States"
df$inventor[df$id == "PP8169"] <- "Paul J. Friday"
df$inventor_country[df$id == "PP8169"] <- "United States"
df$inventor[df$id == "PP8187"] <- "L. James Bailey"
df$inventor_country[df$id == "PP8187"] <- "United States"
df$inventor[df$id == "PP8195"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8195"] <- "United States"
df$inventor[df$id == "PP8196"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP8196"] <- "United States"
df$inventor[df$id == "PP8197"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP8197"] <- "United States"
df$inventor[df$id == "PP8211"] <- "Franklin J. Janzen"
df$inventor_country[df$id == "PP8211"] <- "United States"
df$inventor[df$id == "PP8094"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8094"] <- "United States"
df$inventor[df$id == "PP8234"] <- "August E. Sommerfeld, III"
df$inventor_country[df$id == "PP8234"] <- "United States"
df$inventor[df$id == "PP8236"] <- "William Spoto"
df$inventor_country[df$id == "PP8236"] <- "United States"
df$inventor[df$id == "PP8237"] <- "Joseph H. Tucker"
df$inventor_country[df$id == "PP8237"] <- "United States"
df$inventor[df$id == "PP8254"] <- "Percy W. Rosenbaum"
df$inventor_country[df$id == "PP8254"] <- "United States"
df$inventor[df$id == "PP8269"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP8269"] <- "United States"
df$inventor[df$id == "PP8270"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP8270"] <- "United States"
df$inventor[df$id == "PP8281"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8281"] <- "United States"
df$inventor[df$id == "PP8103"] <- "Henry G. Wong"
df$inventor_country[df$id == "PP8103"] <- "United States"
df$inventor[df$id == "PP8344"] <- "Donald A. Skelton"
df$inventor_country[df$id == "PP8344"] <- "New Zealand"
df$inventor[df$id == "PP8376"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8376"] <- "United States"
df$inventor[df$id == "PP8415"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8415"] <- "United States"
df$inventor[df$id == "PP8423"] <- "Bernard S. Douglass"
df$inventor_country[df$id == "PP8423"] <- "United States"
df$inventor[df$id == "PP8439"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8439"] <- "United States"
df$inventor[df$id == "PP8441"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8441"] <- "United States"
df$inventor[df$id == "PP8442"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8442"] <- "United States"
df$inventor[df$id == "PP8450"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8450"] <- "United States"
df$inventor[df$id == "PP8461"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP8461"] <- "United States"
df$inventor[df$id == "PP8470"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8470"] <- "United States"
df$inventor[df$id == "PP8471"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8471"] <- "United States"
df$inventor[df$id == "PP8498"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP8498"] <- "United States"
df$inventor[df$id == "PP8519"] <- "Erick Leadbeater"
df$inventor_country[df$id == "PP8519"] <- "United States"
df$inventor[df$id == "PP8164"] <- "Paul J. Friday"
df$inventor_country[df$id == "PP8164"] <- "United States"
df$inventor[df$id == "PP8702"] <- "Paul Gillespie"
df$inventor_country[df$id == "PP8702"] <- "New Zealand"
df$inventor[df$id == "PP8707"] <- "Robert Knottenbelt;Meta Knottenbelts"
df$inventor_country[df$id == "PP8707"] <- "New Zealand"
df$inventor[df$id == "PP8721"] <- "Donald A. Calder"
df$inventor_country[df$id == "PP8721"] <- "United States"
df$inventor[df$id == "PP8534"] <- "Patrick Chiamori;Stuart R. Hirasun"
df$inventor_country[df$id == "PP8534"] <- "United States"
df$inventor[df$id == "PP8744"] <- "Sarbjit Thiara"
df$inventor_country[df$id == "PP8744"] <- "United States"
df$inventor[df$id == "PP8544"] <- "Joseph H. Tucker"
df$inventor_country[df$id == "PP8544"] <- "United States"
df$inventor[df$id == "PP8557"] <- "David C. Vart"
df$inventor_country[df$id == "PP8557"] <- "United States"
df$inventor[df$id == "PP8922"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8922"] <- "United States"
df$inventor[df$id == "PP8923"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP8923"] <- "United States"
df$inventor[df$id == "PP8947"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP8947"] <- "United States"
df$inventor[df$id == "PP8948"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP8948"] <- "United States"
df$inventor[df$id == "PP8950"] <- "Paul J. Friday"
df$inventor_country[df$id == "PP8950"] <- "United States"
df$inventor[df$id == "PP8956"] <- "Ron D. Peters"
df$inventor_country[df$id == "PP8956"] <- "United States"
df$inventor[df$id == "PP8969"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP8969"] <- "United States"
df$inventor[df$id == "PP8978"] <- "Paul J. Friday"
df$inventor_country[df$id == "PP8978"] <- "United States"
df$inventor[df$id == "PP8989"] <- "Timothy A. Filter;Phillip W. Filter;Jerry P. Filter;James R. Filter"
df$inventor_country[df$id == "PP8989"] <- "United States"
df$inventor[df$id == "PP8990"] <- "Lewis B. Sherrill"
df$inventor_country[df$id == "PP8990"] <- "United States"
df$inventor[df$id == "PP8583"] <- "Chris F. Zaiger;Gary N. Zaiger;Leith M. Gardner;Grant G. Zaiger"
df$inventor_country[df$id == "PP8583"] <- "United States"
df$inventor[df$id == "PP8597"] <- "Federico E. Viscarra"
df$inventor_country[df$id == "PP8597"] <- "United States"
df$inventor[df$id == "PP10919"] <- "Chris Floyd Zaiger;Leith Marie Gardner;Gary Neil Zaiger;Grant Gene Zaiger"
df$inventor_country[df$id == "PP10919"] <- "United States"
df$inventor[df$id == "PP10924"] <- "Lowell G. Bradford;Norman G. Bradford"
df$inventor_country[df$id == "PP10924"] <- "United States"
df$inventor[df$id == "PP19588"] <- "Gary Neil Zaiger;Leith Marie Gardner;Grant Gene Zaiger"
df$inventor_country[df$id == "PP19588"] <- "United States"
df$inventor[df$id == "PP19589"] <- "Gary Neil Zaiger;Leith Marie Gardner;Grant Gene Zaiger"
df$inventor_country[df$id == "PP19589"] <- "United States"
df$inventor[df$id == "PP19591"] <- "Lowell Glen Bradford"
df$inventor_country[df$id == "PP19591"] <- "United States"
df$inventor[df$id == "PP19595"] <- "Gary Neil Zaiger;Leith Marie Gardner;Grant Gene Zaiger"
df$inventor_country[df$id == "PP19595"] <- "United States"
df$inventor[df$id == "PP27788"] <- "Kermit E. Carter"
df$inventor_country[df$id == "PP27788"] <- "United States"
df$inventor[df$id == "PP28440"] <- "Michael Neumüller"
df$inventor_country[df$id == "PP28440"] <- "Germany"
df$inventor[df$id == "PP29121"] <- "John Scott Duarte;Jeffrey Thomas Duarte"
df$inventor_country[df$id == "PP29121"] <- "United States"
df$inventor[df$id == "PP29122"] <- "John Scott Duarte;Jeffrey Thomas Duarte"
df$inventor_country[df$id == "PP29122"] <- "United States"
df$inventor[df$id == "PP29123"] <- "John Scott Duarte;Jeffrey Thomas Duarte"
df$inventor_country[df$id == "PP29123"] <- "United States"
df$inventor[df$id == "PP29124"] <- "John Scott Duarte;Jeffrey Thomas Duarte"
df$inventor_country[df$id == "PP29124"] <- "United States"
df$inventor[df$id == "PP29126"] <- "William Dodd;David Doud;John Mitchell Lynd;Gregory Miller"
df$inventor_country[df$id == "PP29126"] <- "United States"
df$inventor[df$id == "PP29127"] <- "Lowell Glen Bradford;Jon M. Quisenberry"
df$inventor_country[df$id == "PP29127"] <- "United States"
df$inventor[df$id == "PP29146"] <- "William Dodd;David Doud;John Mitchell Lynd;Gregory Miller"
df$inventor_country[df$id == "PP29146"] <- "United States"
df$inventor[df$id == "PP29147"] <- "William Dodd;David Doud;John Mitchell Lynd;Gregory Miller"
df$inventor_country[df$id == "PP29147"] <- "United States"
df$inventor[df$id == "PP29168"] <- "William Edward Howell"
df$inventor_country[df$id == "PP29168"] <- "United States"
df$inventor[df$id == "PP29215"] <- "William Edward Howell"
df$inventor_country[df$id == "PP29215"] <- "United States"
df$inventor[df$id == "PP34355"] <- "Noris Ledesma"
df$inventor_country[df$id == "PP34355"] <- "United States"
df$inventor[df$id == "PP34400"] <- "C. Richard Berryman"
df$inventor_country[df$id == "PP34400"] <- "United States"
df$inventor[df$id == "PP34402"] <- "Lowell Glen Bradford;Jon M. Quisenberry"
df$inventor_country[df$id == "PP34402"] <- "United States"
df$inventor[df$id == "PP34403"] <- "Lowell Glen Bradford;Jon M. Quisenberry"
df$inventor_country[df$id == "PP34403"] <- "United States"
df$inventor[df$id == "PP34404"] <- "Lowell Glen Bradford;Jon M. Quisenberry"
df$inventor_country[df$id == "PP34404"] <- "United States"
df$inventor[df$id == "PP34405"] <- "Lowell Glen Bradford;Jon M. Quisenberry"
df$inventor_country[df$id == "PP34405"] <- "United States"
df$inventor[df$id == "PP34416"] <- "Robert Laymon"
df$inventor_country[df$id == "PP34416"] <- "United States"
df$inventor[df$id == "PP34437"] <- "William Dodd;David Doud;John Mitchell Lynd;Gregory Miller"
df$inventor_country[df$id == "PP34437"] <- "United States"
df$inventor[df$id == "PP34489"] <- "Nich Boynton-Steele"
df$inventor_country[df$id == "PP34489"] <- "United States"
df$inventor[df$id == "PP34521"] <- "Michael Kerry Rimland"
df$inventor_country[df$id == "PP34521"] <- "United States"
df$inventor[df$id == "PP34677"] <- " Jonathan Tuite"
df$inventor_country[df$id == "PP34677"] <- "United Kingdom"
df$inventor[df$id == "PP34698"] <- "Shachar Karniel"
df$inventor_country[df$id == "PP34698"] <- "United States"
df$inventor[df$id == "PP34749"] <- "Noris Ledesma"
df$inventor_country[df$id == "PP34749"] <- "United States"
df$inventor[df$id == "PP34791"] <- "Chukichi Takahashi"
df$inventor_country[df$id == "PP34791"] <- "Japan" # unclear but guess
df$inventor[df$id == "PP34871"] <- "James F. Doyle"
df$inventor_country[df$id == "PP34871"] <- "United States"

df$assignee_type <- ifelse(is.na(df$assignee_type) & 
                             # for now this ignores inventor teams from multiple countries
                             str_detect(df$inventor_country, "United States"), 4,
                           ifelse(is.na(df$assignee_type) & !is.na(df$inventor_country), 5, 
                                  df$assignee_type))
## And get rid of partial
df$assignee_type <- ifelse(df$assignee_type == 13, 3,
                           ifelse(df$assignee_type == 12, 2,
                                  ifelse(df$assignee_type == 14, 4, df$assignee_type)))

table(is.na(df$assignee_type))

# 3. Disambiguate govt: Identify the assignees we want to disambiguate ----
# Restrict to US federal, state, county government 
## From data dictionary
## 1- Unassigned, 2 - US Company or Corporation, 3 - Foreign Company or Corporation, 
## 4 - US Individual, 5 - Foreign Individual, 6 - US Federal Government, 
## 7 - Foreign Government, 8 - US County Government, 9 - US State Government. 
## Note: A "1" appearing before any of these codes signifies part interest)

## Check for US gov that may be mis-classified
which(str_detect(tolower(df$assignee), 
                 'united states of america|secretary of agriculture') & 
        !(df$assignee_type %in% c(6,8,9,16)))
## These are all the duplicates from earlier
which(str_detect(tolower(df$assignee_organization), 
                 'united states of america|secretary of agriculture') & 
        !(df$assignee_type %in% c(6,8,9,16)))
which(str_detect(tolower(df$raw_assignee_organization), 
                 'united states of america|secretary of agriculture') & 
        !(df$assignee_type %in% c(6,8,9,16)))

## Also the reverse
unique(sort(df$assignee_organization[df$assignee_type == 6 & 
                                !is.na(df$assignee_type)]))
df$assignee_type[df$assignee_organization == "Z's Nutty Ridge, LLC" &
                   !is.na(df$assignee_type) & df$assignee_type == 6] <- 2
df$assignee_type[df$assignee_organization == "UNIVERSITY OF CONNECTICUT" &
                   !is.na(df$assignee_type) & df$assignee_type == 6] <- 9

unique(sort(df$assignee_organization[df$assignee_type == 9 & 
                                       !is.na(df$assignee_type)])) 
## Getting all government and partial government, and US universities 
df_gov <- df[(df$assignee_type %in% c(6,8,9,16,18,19) & !is.na(df$assignee_type)) |
                              (df$assignee_type == 2 & !is.na(df$assignee_type) &
                               str_detect(tolower(df$assignee_organization), 
                                          'university|research foundation|agriculture research service')),]
df_gov <- df_gov[!is.na(df_gov$id),]

## Convert to upper case
df_gov$assignee_organization <- toupper(df_gov$assignee_organization)

# Clean up strings
df_gov$assignee_organization <- cleanText(df_gov$assignee_organization)

# Ignore partial interest
table(df_gov$assignee_type)

# Collapse to entity level
entity_counts <- df_gov %>% 
  group_by(assignee_organization, assignee_type) %>% count()

## So I wrote these when using entities, and now that I have switched to API
## assignees they are mostly disambiguated. Also I did this for all PPs and so I
## did way more than I needed

# Manually clean each entity; there are less than 116
#uc = c("REGENTS OF THE UNIVERSITY OF CALIFORNIA",
#       "THE REGENTS OF THE UNIVERSITY OF CALIFORNIA",
#       "THE REAGENTS OF THE UNIVERSITY OF CALIFORNIA",
#       "UNIVERSITY OF CALIFORNIA",
#       "THE REGENTS OF THE UNIVERSITY OF CA")
uga = c("UNIVERSITY OF GEORGIA RESEARCH FOUNDATION", 
        "UNIVERSITY OF GEORGIA RESEARCH",
        "UNIVERSITY OF GEORGIA RESEARCH FOUNDATION INC",
        "THE UNIVERSITY OF GEORGIA RESEARCH FOUNDATION INC",
        "UNIVERSITY OF GEORGIA RESEARCH FOUNDATION INC",
        "THE UNIVERSITY OF GEORGIA RESEARCH FOUNDATION",
        "UNIVERSITY OF GA RESEARCH FOUNDATION INC.")
ncsu = c("NORTH CAROLINA STATE UNIVERSITY", # Has different types
         "NORTH CAROLINA AGRICULTURE RESEARCH SERVICE")
#unc = c("UNIVERSITY OF NORTH CAROLINA",
#        "UNIVERSITY OF NORTH CAROLINA AT CHAPEL HILL",
#        "UNIVERSITY OF NORTH CAROLINA AT CHARLOTTE")
#usda = c("THE UNITED STATES OF AMERICA AS REPRESENTED BY THE SECRETARY OF AGRICULTURE",
#         "THE UNITED STATES OF AMERICA AS REPRESENTED BY THE DEPARTMENT OF AGRICULTURE",
#         "THE UNITED STATES OF AMERCIA AS REPRESENTED BY THE SECRETARY OF AGRICULTURE",
#         "THE UNITED STATES OF AMERICA AS REPRESENTED BY THE SECRETARY AGRICULTURE")
cornell = c("CORNELL UNIVERSITY", 
            "CORNELL UNIVERSITY CORNELL CTR FOR TECHNOLOGY ENTERPRISE & COMMERCIALIZATION",
            "CORNELL UNIVERSITY CORNELL CENTER FOR TECHNOLOGY ENTERPRISE & COMMERCIALIZATION CCTEC",
            "CORNELL RESEARCH FOUNDATION INC")
#umn = c("REGENTS OF THE UNIVERSITY OF MINNESOTA",
#        "UNIVERSITY OF MINNESOTA",
#        "REGENTS OF THE UNIVERSITY OF MINN")
txam = c("TEXAS A&M UNIVERSITY SYSTEM", 
         "TEXAS A & M UNIVERSITY",
         "THE TEXAS A&M UNIVERSITY SYSTEM",
         "TEXAS A & M UNIVERSITY SYSTEM", "THE TEXAS A&M UNIVERSITY")
ark = c("UNIVERSITY OF ARKANSAS", "THE BOARD OF TRUSTEES OF THE UNIVERSITY OF ARKANSAS",
        "UNIVERSITY OF ARKANSAS DIVISION OF AGRICULTURE", 
        "UNIVERSITY OF ARKANSAS AGRICULTURAL EXPERIMENT STATION",
        "ARKANSAS AGRICULTURAL EXPERIMENT STATION UNIVERSITY OF ARKANSAS",
        "BOARD OF TRUSTEES OF THE UNIVERSITY OF ARKANSAS",
        "THE BOARD OF TRUSTEES OF THE UNIVERSITY OF ARKANSAS N A.",
        "UNIVERSITY OF ARKANAS")
rutgers = c("RUTGERS UNIVERSITY", "RUTGERS THE STATE UNIVERSITY OF NEW JERSEY",
             "RUTGERS THE STATE UNIVERSITY", "RUTGERS THE STATE UNIVERSITY OF NEW JERSEY",
            "NEW JERSEY STATE AGRICULTURAL EXPERIMENT STATION")
wu = c("WASHINGTON STATE UNIVERSITY", "WASHINGTON STATE UNIVERSITY RESEARCH FOUNDATION",
        "WASHINGTON STATE UNIVERSITY FOUNDATION")
#uconn = c("UNIVERSITY OF CONNECTICUT", "THE UNIVERSITY OF CONNECTICUT",
#          "UNIVERSITY OF CONNECTICUT OFFICE OF THE VICE PRESIDENT FOR RESEARCH",
#          "UNIVERSITY OF CONNECTICUT TECHNOLOGY COMMERCIALIZATION SERVICES",
#          "UNIVERSITY OF CONNECTICUT TECHNOLOGY COMMERIALIZATION SERVICES")
umich = c("MICHIGAN STATE UNIVERSITY", "BOARD OF TRUSTEES OF MICHIGAN STATE UNIVERSITY",
          "BOARD OF TRUSTEES OPERATING MICHIGAN STATE UNIVERSITY",
          "BOARD OF TRUSTEES A CONSTITUTIONAL CORP OPERATING MICHIGAN STATE UNIVERSITY",
          "BOARD OF TRUSTEES A CONSTITUTIONAL CORPORATION OPERATING MICHIGAN STATE UNIVERSITY",
          "BOARD OF TRUSTEES MICHIGAN STATE UNIVERSITY",
          "BOARD OF TRUSTESS OF MICHIGAN STATE UNIVERSITY")
#ia = c("IOWA STATE UNIVERSITY RESEARCH FOUNDATION",
#       "IOWA STATE UNIVERSITY RESEARCH FOUNDATION INC")
or = c("OREGON STATE UNIVERSITY",
       "STATE OF OREGON ACTING BY AND THROUGH THE STATE BOARD OF HIGHER EDUCATION ON BEHALF OF OREGON STATE UNIVERSITY",
       "THE STATE OF OREGON ON BEHALF OF OREGON STATE UNIVERSITY",
       "STATE BOARD OF HIGHER EDUCATION ON BEHALF OF OREGON STATE UNIVERSITY",
       "STATE OF OREGON ACTING BY AND THROUGH THE STATE BOARD OF HIGHER EDUCATION ON BEHALF OF OREGON STATE UNIVERSITY",
       "THE STATE OF OREGON ACTING BY & THROUGH THE STATE BOARD OF HIGHER EDUCATION, ORGEON STATE UNIVERSITY",
       "THE STATE OF OREGON OREGON STATE UNIVERSITY")
la = c("BOARD OF SUPERVISORS OF LOUISIANA STATE UNIVERSITY AND AGRICULTURAL AND MECHANICAL COLLEGE",
       "THE BOARD OF SUPERVISORS OF LOUISIANA STATE UNIVERSITY AND AGRICULTURAL AND MECHANICAL COLLEGE",
       "THE BOARD OF SUPERVISORS OF LOUISIANA STATE UNIVERSITY AND AGRICULTURE AND MECHANICAL COLLEGE",
       "BOARD OF SUPERVISORS OF LOUISIANA STATE UNIVERSITY AND A&M COLLEGE THROUGH THE LSU AG CENTER",
       "BOARD OF SUPERVISORS OF LOUISIANA STATE UNIVERSITY AND A&M COLLEGE THROUGH THE LSU AGCENTER",
       "BOARD OF SUPERVISORS OF LOUISIANA STATE UNIVERSITY AND AGRICULTURAL AND MECHANICAL COLLEGE THROUGH THE LSU AGCENTER",
       "BOARD OF SUPERVISORS OF LOUISIANA STATE UNIVERSITY AND AGRICULTURE AND MECHANICAL COLLEGE")
il = c("UNIVERSITY OF ILLINOIS", "BOARD OF TRUSTEES OF THE UNIVERSITY OF ILLINOIS",
       "THE BOARD OF TRUSTEES OF THE UNIVERSITY OF ILLINOIS",
       "UNIVERSITY OF ILLINOIS FOUNDATION")
#md = c("UNIVERSITY OF MARYLAND", "UNIVERSITY OF MARYLAND COLLEGE PARK")
#tn = c("UNIVERSITY OF TENNESSEE RESEARCH FOUNDATION",
#       "THE UNIVERSITY OF TENNESSEE RESEARCH CORPORATION",
#       "UNIVERSITY OF TENNESSEE RESEARCH CORPORATION")
uf = c("UNIVERSITY OF FLORIDA", "THE UNIVERSITY OF FLORIDA BOARD OF TRUSTEES",
       "UNIVERSITY OF FLORIDA RESEARCH FOUNDATION INC", "THE UNIVERSITY OF FLORIDA",
       "UNIVERSITY OF FLORIDA FOUNDATION INCORPORATED",
       "UNIVERSITY OF FLORIDA BOARD OF TRUSTEES")
fam = c("FLORIDA A&M UNIVERSITY", "FLORIDA AGRICULTURAL AND MECHANICAL UNIVERSITY", "FLORIDA AGRICULTURAL AND MECHANICAL UNIVERSITY FA")
pd = c("PURDUE RESEARCH FOUNDATION",
       "PURSUE RESEARCH FOUNDATION")
#wi = c("UNIVERSITY OF WISCONSIN",
#       "WISCONSIN ALUMNI RESEARCH FOUNDATION", "UNIVERSITY OF WISCONSIN AT RIVER FALLS")
#nb = c("BOARD OF REGENTS UNIVERSITY OF NEBRASKA LINCOLN",
#       "BOARD OF REGENTS OF THE UNIVERSITY OF NEBRASKA",
#       "THE BOARD OF REGENTS OF THE UNIVERSITY OF NEBRASKA",
#       "BOARD OF REGENTS OF THE UNIVERSITY OF NEBRASKA LINCOLN",
#       "BOARD OF REGENTS OF UNIVERSITY OF NEBRASKA")
#ok = c("THE BOARD OF REGENTS FOR OKLAHOMA STATE UNIVERSITY",
#       "OKLAHOMA STATE UNIVERSITY")
#ndsu = c("NDSU RESEARCH FOUNDATION", "NDSU -RESEARCH FOUNDATION")
#penst = c("PENN STATE RESEARCH FOUNDATION", "THE PENN STATE RESEARCH FOUNDATION")
#suny = c("THE RESEARCH FOUNDATION OF STATE UNIVERSITY OF NEW YORK",
#         "THE RESEARCH FOUNDATION OF STATE UNIVSERSITY OF NEW YORK",
#         "SUNY RESEARCH FOUNDATION")
#aust = c("STEPHEN F AUSTIN STATE UNIVERSITY", "STEPHEN R AUSTIN STATE UNIVERSITY")

private_uni = c("THE TRUSTEES OF THE UNIVERSITY OF PENNSYLVANIA",
                "VANDERBILT UNIVERSITY")
df_gov <- df_gov %>% 
  mutate(assignee_organization = case_when(
    assignee_organization %in% ark ~ ark[1],
    assignee_organization %in% cornell ~ cornell[1],
    assignee_organization %in% fam ~ fam[1],
    assignee_organization %in% il ~ il[1],
    assignee_organization %in% la ~ la[1],
    assignee_organization %in% ncsu ~ ncsu[1],
    assignee_organization %in% or ~ or[1],
    assignee_organization %in% pd ~ pd[1],
    assignee_organization %in% rutgers ~ rutgers[1],
    assignee_organization %in% txam ~ txam[1],
    assignee_organization %in% uf ~ uf[1],
    assignee_organization %in% uga ~ uga[1],
    assignee_organization %in% umich ~ umich[1],
    assignee_organization %in% wu ~ wu[1],
    T ~ assignee_organization
  )) %>% 
  mutate(assignee_type = case_when(
    assignee_organization %in% private_uni ~ 2,
    assignee_type == 6 ~ 6,
    T ~ 9
  ))

entity_counts <- df_gov %>% 
  group_by(assignee_organization, assignee_type) %>% 
  count()

df_gov <- select(df_gov, id, assignee_organization, assignee_type,
                 govt_co_assignee) %>% 
  mutate(assignee_type = as.numeric(assignee_type))

# 4. Disambiguate private ----
df_sh <- select(df, id, assignee_organization, assignee_type, 
                govt_co_assignee) %>% 
  mutate(assignee_type = as.numeric(assignee_type))
table(df_sh$assignee_type)

# Add back the individuals
df_nogov <- df_sh[!(df_sh$id %in% df_gov$id),]

# Collapse to entity level
entity_counts <- df_nogov %>% 
  group_by(assignee_organization, assignee_type) %>% count()
drisc <- c("DRISCOLL STRAWBERRY ASSOCIATES, INC.",
           "Driscoll's, Inc.", "Driscoll Strawberry Assoc., Inc.")
stark <- c("Stark Brothers Nurseries and Orchards Company",
           "STARK BRO'S NURSERIES & ORCHARDS CO.",
           "Stark Bro's Wholesale Co.")
flfo <- c("Florida Foundation Seed Producers, Inc.",
          "Florida Foundation Seed Products, Inc.")
agro_sel <- c("AGRO SELECTIONS FRUITS",
              "S.A.R.L. Agro Selection Fruits")
pnav <- c("PLANTAS DE NAVARRA, S.A.", 
          "Plantas de Navarra, S.A. Sociedad Unipersonal",
          "Plantas de Navarra, S.A. Sociedad Universal")
viv <- c("C.I.V.—CONSORZIO ITALIANO VIVAISTI—SOCIETÀ CONSORTILE A R.L.",
         "C.I.V. Consorzio Italiano Vivaisti",
         "Consorzio Italiano Vivaisti")
df_nogov <- df_nogov %>% 
  mutate(assignee_organization = case_when(
    assignee_organization %in% drisc ~ drisc[1],
    assignee_organization %in% stark ~ stark[1],
    assignee_organization %in% flfo ~ flfo[1],
    assignee_organization %in% agro_sel ~ agro_sel[1],
    assignee_organization %in% pnav ~ pnav[1],
    assignee_organization %in% viv ~ viv[1],
    T ~ assignee_organization))

entity_counts <- df_nogov %>% 
  group_by(assignee_organization, assignee_type) %>% count()

# 5. Combine and save ----
table(df_nogov$assignee_type)
table(df_gov$assignee_type)
df_clean <- rbind(df_gov, df_nogov) %>% 
  filter(!is.na(id)) # there was one row with no data

df_clean$assignee_type_agg <- ifelse(df_clean$assignee_type %in% c(2,3), 'Company',
                              ifelse(df_clean$assignee_type %in% c(4,5), 'Individual',
                              ifelse(df_clean$assignee_type %in% c(6,9) |
                                    df_clean$govt_co_assignee == T, 'Public',
                                     'Other')))
saveRDS(df_clean, 'data/assignees_classified.RDS')

  