library(stringr)
assignees <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_assignees_disambiguated.RDS')

# 1. Missing data ----
## A. Missing location ----
table(is.na(assignees$assignee_lastknown_country))
assignees$assignee_lastknown_country <- ifelse(is.na(assignees$assignee_lastknown_country) &
                                                 assignees$assignee_type %in% c(2, 4, 6, 8, 9, 12, 14, 16, 18, 19), "US", assignees$assignee_lastknown_country)
table(is.na(assignees$assignee_lastknown_country))
assignees$assignee_type[is.na(assignees$assignee_lastknown_country)]
assignees$assignee_organization[is.na(assignees$assignee_lastknown_country)]

assignees$assignee_lastknown_country[assignees$assignee_organization == 'DAVIS, INC.'] <- "GB"
assignees$assignee_lastknown_country[assignees$assignee_organization == 'SINOBIOWAY BIO-AGRICULTURE GROUP CO LTD PIONEER OVERSEAS CORPORATION'] <- "CN"
assignees$assignee_lastknown_country[assignees$assignee_organization == 'W. Weibull AB'] <- "SE"
assignees$assignee_lastknown_country[assignees$assignee_organization == 'Fleur License Service'] <- "FR"
assignees$assignee_lastknown_country[assignees$assignee_organization == 'Vivai Attilio Sonnoli Societa Agricola Semplice'] <- "IT"
assignees$assignee_lastknown_country[assignees$assignee_organization == "Parga Partners"] <- "US"
assignees$assignee_lastknown_state[assignees$assignee_organization == "Parga Partners"] <- "CA"
assignees$assignee_lastknown_country[assignees$assignee_organization == "J&P Ten Haue B.V."] <- 'NL'
assignees$assignee_lastknown_country[assignees$assignee_organization == "Investigacion y Tecnologia de Uva de Mesa S.L."] <- 'ES'
assignees$assignee_lastknown_country[assignees$assignee_organization == "Hochberg Ornamental Export Plants Ltd"] <- 'IL'
assignees$assignee_lastknown_country[assignees$assignee_organization == "Blooms Nurseries Limited"] <- 'GB'
assignees$assignee_lastknown_country[assignees$assignee_organization == "Perennial Green GMBH"] <- 'DE'
assignees$assignee_lastknown_country[assignees$assignee_organization == "Gestion Ecosistemas Agricolas S.L."] <- 'ES'
assignees$assignee_lastknown_country[assignees$assignee_organization == 'Sapho'] <- "FR"
assignees$assignee_lastknown_country[assignees$assignee_organization == 'Guangzhou Architecture & Landscape Co., Ltd'] <- "CN"
assignees$assignee_lastknown_country[assignees$assignee_organization == 'De Vries Succulenten B.V.'] <- "NL"
assignees$assignee_lastknown_country[assignees$assignee_organization == 'Gebroeders Rotteveel VOF'] <- "NL"
assignees$assignee_lastknown_country[assignees$assignee_organization == 'SICAMUS'] <- "FR"
assignees$assignee_lastknown_country[assignees$assignee_organization == 'Agromillora Catalan S.A.'] <- "ES"
assignees$assignee_lastknown_country[assignees$assignee_organization == 'Creston Aquaponic Spring Farm Inc.'] <- "US"
assignees$assignee_lastknown_state[assignees$assignee_organization == 'Creston Aquaponic Spring Farm Inc.'] <- "CA"
assignees$assignee_lastknown_country[assignees$assignee_organization == 'Agrifood Research and Technology Center of Aragon'] <- "ES"

assignees[is.na(assignees$assignee_lastknown_country) & !is.na(assignees$assignee_individual_name_last),
          c('assignee_individual_name_first',
                                                         'assignee_individual_name_last')]
assignees$assignee_lastknown_country[is.na(assignees$assignee_organization) & assignees$assignee_individual_name_last == 'Waterer'] <- "GB"
assignees$assignee_lastknown_country[is.na(assignees$assignee_organization) & assignees$assignee_individual_name_last == 'de Maistre'] <- "FR"

if(length(assignees$assignee_lastknown_country[is.na(assignees$assignee_lastknown_country)]) == 0){
  print("GOOD TO GO: All locations edited")
} else {
  print("STOP! Check your NA locations")
}

## B. Missing type ----
table(is.na(assignees$assignee_type))
assignees$assignee_organization[is.na(assignees$assignee_type)]

# First using the classic assigenments, will change later
assignees$assignee_type[assignees$assignee_organization == "North Dakota State University"] <- "2"
assignees$assignee_type[assignees$assignee_organization == "Inland Empire Foods"] <- "2"
assignees$assignee_type[assignees$assignee_organization == "TERRA NIGRA HOLDING B.V."] <- "3"
assignees$assignee_type[assignees$assignee_organization == "GARTNERIET HJORTEBJERG I/S"] <- "3"

if(length(assignees$assignee_type[is.na(assignees$assignee_type)]) == 0){
  print("GOOD TO GO: All types edited")
} else {
  print("STOP! Check your NA types")
}

# C. Clean types ----
## Change type for university to 9 ---
# https://patentsview.org/forum/7/topic/280
#01 Unassigned
#02 United States company or corporation
#03 Foreign company or corporation
#04 United States individual
#05 Foreign individual
#06 U.S. Federal government
#07 Foreign government
#08 U.S. county government
#09 U.S. state government


## Universities and Public Research Institute ----
## Creating a new type, 10, for public research
table(assignees$assignee_type)
assignees$assignee_organization <- toupper(assignees$assignee_organization)
assignees$assignee_type_clean <- assignees$assignee_type

## FOr the US:
assignees$assignee_type_clean[str_detect(assignees$assignee_organization, "UNIVERSITY|UNIVERSITA|UNIVERSITET|UNIVERSIDAD|UNIVERSITÄT|UNIVERSITÀ|UNIVERSITEIT|UNIVERSITE") & 
                                !str_detect(assignees$assignee_organization, "LLC$|INC$|LTD$|LIMITED$|COMPANY$|INCORPORATED$") &
                                !is.na(assignees$assignee_organization)] <- "10"

other_uni <- c("THE PENN STATE RESEARCH FOUNDATION", "PURDUE RESEARCH FOUNDATION",
               "CORNELL RESEARCH FOUNDATION, INC.", "WISCONSIN ALUMNI RESEARCH FOUNDATION", 
               "IDAHO RESEARCH FOUNDATION", "VIRGINIA TECH INTELLECTUAL PROPERTIES, INC.",
               "MASSACHUSETTS INSTITUTE OF TECHNOLOGY")
assignees$assignee_type_clean[str_detect(assignees$assignee_organization, 
                                         paste(other_uni, collapse = "|")) & 
                                !is.na(assignees$assignee_organization)] <- "10"

## Outside the US
assignees$assignee_type_clean[str_detect(assignees$assignee_organization, "INSTITUTE|INSTITUTO|INSTITUT\\b") &
                                !str_detect(assignees$assignee_organization, "LLC$|INC$|LTD$|LIMITED$|COMPANY$|INCORPORATED$") &
                                !is.na(assignees$assignee_organization)] <- "10"

table(assignees$assignee_type_clean)

## City, State ---
assignees$assignee_type_clean[str_detect(assignees$assignee_organization, "^CITY OF ") & 
                                !is.na(assignees$assignee_organization)&
                                assignees$assignee_lastknown_country == "US"] <- "9"

## National governments ---
## Agency

## Canada agri food and her majesty
assignees$assignee_type_clean[assignees$assignee_id_disambiguated == "a76fcb6b-ebf6-42fc-996a-533c3ed854b2"] <- "7"
assignees$assignee_type_clean[assignees$assignee_id_disambiguated == "0dc75267-3a66-45d3-935b-760ed2f1c284"] <- "7"
## Commonwealth OF PR 
assignees$assignee_type_clean[assignees$assignee_id_disambiguated == "81da85ed-e7a5-4e36-902c-e7c8fc8a664a"] <- "6"

## Department
assignees$assignee_type_clean[assignees$assignee_id_disambiguated == "1b33197f-f3b0-4402-b814-dd654cf8aa7e"] <- "7"
assignees$assignee_type_clean[assignees$assignee_id_disambiguated == "f4a979ff-d664-45b5-b9f7-084e8dc43372"] <- "7"
## Prefecture
assignees$assignee_type_clean[str_detect(assignees$assignee_organization, "PREFECTURE") & !is.na(assignees$assignee_organization)] <- "7"
## Ministry
assignees$assignee_type_clean[assignees$assignee_id_disambiguated == "f5f930bf-8bef-4137-9c7a-93afaa7529b0"] <- "7"
assignees$assignee_type_clean[assignees$assignee_id_disambiguated == "def5f6f8-08b7-4aba-8084-5f9291826d07"] <- "7"
assignees$assignee_type_clean[assignees$assignee_id_disambiguated == "88fda345-78d8-474d-92d0-13309518830c"] <- "7"
assignees$assignee_type_clean[assignees$assignee_id_disambiguated == "4e2467cd-2c03-4d0f-a945-414dacb05fe8"] <- "7"
assignees$assignee_type_clean[assignees$assignee_id_disambiguated == "22deed2f-4489-41c9-a64a-ce8364d01442"] <- "7"

### Partial interest ----
table(assignees$assignee_type_clean)
assignees$assignee_type_clean[assignees$assignee_type_clean == 12] <- 2
assignees$assignee_type_clean[assignees$assignee_type_clean == 13] <- 3
assignees$assignee_type_clean[assignees$assignee_type_clean == 14] <- 4
assignees$assignee_type_clean[assignees$assignee_type_clean == 15] <- 5

saveRDS(assignees, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_assignees_clean.RDS')


