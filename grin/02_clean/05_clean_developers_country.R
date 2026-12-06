library(data.table)
jpr_identified <- readRDS('~/OneDrive - University of Exeter/data/grin/developed_deposits_jpr_identified.RDS')
authors <- tidyr::unnest(jpr_identified, author_add)
authors <- unique(authors[,c('first_name', 'last_name', 'country', 'full_address')])

coop_list <- readRDS("~/OneDrive - University of Exeter/data/grin/grin_db_l_cooperators.RDS")
dat <- rbindlist(coop_list)
colnames(dat)[2] <- "coop_id"

dat$unknown <- str_detect(dat$`#MainContent_lblCoopInfo`, 'Unknown')
table(dat$unknown) # 925 have Unknown affiliation

# Need to recombine with developed accessions and identify those with two contributors...
dat$country <- str_extract(dat$`#MainContent_lblCoopInfo`, 'United States$')
table(dat$country)
country <- countries::country_reference_list
countries <- paste(country$simple[!is.na(country$ISO_code)], collapse = "$|")
countries <- paste0("United States$|", countries, "$")
extras <- paste0(c("Czech Republic", "Korea, South", "Côte D'Ivoire", "Tanzania"),
                 collapse = "$|")
countries <- paste0(countries, "|", extras, "$")
dat$country <- str_extract(dat$`#MainContent_lblCoopInfo`, countries)

# Manual country assignment
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "University of Guelph"),
                      "Canada", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Tennessee Agr\\. Exp\\. Sta\\."),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Clemson University"),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Ann Koehler University of NebraskaPanhandle Research \\& Extension Center4502 Avenue I"),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Agricultural Research Service\\-USDA|Crop Plant Breeding\\-USDA|Plant Introduction, USDA|U\\.S\\.D\\.A\\."),
                      "United States", dat$country)

# https://cgspace.cgiar.org/items/70aa3aa9-033f-4ef3-966a-faa053c5786c
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "C\\.G\\. Yallou INRABPlant Breeding"),
                      "Benin", dat$country)
#https://www.seedquest.com/forum/roundtable/industryCEOs/nunza.htm
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Nunza B\\.V\\."),
                      "Netherlands", dat$country)
# https://www.crunchbase.com/organization/malteurop
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Malteurop Group"),
                      "France", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Syngenta Seeds, Inc\\."),
                      "United States", dat$country)

# Easy
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Czechoslovakia"),
                      "Czech Republic", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`,
                                 "Moldova"),
                      "Republic of Moldova", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Former Soviet Union"),
                      "Russian Federation", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Cameroon"),
                      "Cameroon", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Reunion$"),
                      "France", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "CIMMYT"),
                      "Mexico", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Hampton Pkwy\\. A\\-BEvanston"),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "AE 09803\\-1306"),
                      "United Arab Emirates", dat$country)


dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, 
                                 "(Washington|California|Montana|New Jersey) Agr\\. Exp\\. Sta\\."),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "University of Missouri|Missouri State University|Southern Illinois University"),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Beltsville\\, MD"),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Iowa Agric\\. and Home Econ\\. Exp\\. Station"),
                      "United States", dat$country)

dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, 
                                 "Dept\\. of Agriculture Experiment StationCentral Experiment Farm"),
                      "Canada", dat$country)

# https://beetsugardevelopment.org/
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Beet Sugar Development Foundation"),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Crackerjack Popcorn Company"),
                      "United States", dat$country)

# Maybe
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Bureau of Plant Introduction"),
                      "United States", dat$country)
# https://bestfoodimporters.com/company/gomei-shoji-kaisha-ltd/
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Gomei Soji Company, Inc\\."),
                      "Japan", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Nagano Prefecture Agr\\. Exp\\. Sta\\."),
                      "United States", dat$country)
# https://www.encyclopedia.com/books/politics-and-business-magazines/okura-co-ltd
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Okura and Company, Inc\\."),
                      "United States", dat$country)
# https://www.holmesseed.com/
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Holmes Seed Co"),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Tomato Genetics Resource Center"),
                      "United States", dat$country)
# https://trec.ifas.ufl.edu/
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Trop\\. Res\\. and Education Center"),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Univ\\. of Natal"),
                      "South Africa", dat$country)
# https://brothertonseed.com/
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "W\\. Brotherton Seed Company"),
                      "United States", dat$country)

## Individuals manual ----
## Start with the not unknowns
manual_country <- dat[is.na(dat$country) & !is.na(dat$`#MainContent_lblCoopInfo`) &
                        dat$unknown != T,]
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
# Consult journal affiliations
# https://upload.wikimedia.org/wikipedia/commons/1/1c/Directory_of_activities_of_the_Bureau_of_Plant_Industry%2C_Soils%2C_and_Agricultural_Engineering%2C_1947_%28IA_directoryofactiv645unit%29.pdf
# Public
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "A\\.E\\. Gross"),
                      "United States", dat$country)
# https://portal.nifa.usda.gov/web/crisprojectpages/0012887-genetics-breeding-and-evaluation-of-winter-small-grains-crops-for-nebraska.html
# Public
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "A\\.F\\. Dreier"),
                      "United States", dat$country)
# https://acsess.onlinelibrary.wiley.com/doi/abs/10.2135/cropsci1981.0011183X002100050054x
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "A.H. Baumhover"),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, ""),
                      "United States", dat$country)
# https://oregondigital.org/concern/images/kp78h918p
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "George F\\. Waldo"),
                      "United States", dat$country)
# https://portal.nifa.usda.gov/web/crisprojectpages/0077869-vaccinium-breeding-and-genetics.html
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "E\\.B\\. Morrow"),
                      "United States", dat$country)
# https://link.springer.com/content/pdf/10.1007/BF02852509.pdf
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Curtis H\\. Dearborn"),
                      "United States", dat$country)
# https://link.springer.com/article/10.1007/BF00329527
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "J\\.H\\. Lonnquist"),
                      "United States", dat$country)
# https://www.pubhort.org/aps/31/v31_n4_a3.htm
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "R\\.C\\. Blake"),
                      "United States", dat$country)
# https://www.isasunflower.org/fileadmin/documents/Proceedings/8thISC1978/T1978BRE11_004.pdf
# Unclear, he publishes with Lonnquit
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "N\\.E\\. Williams"),
                      "Canada", dat$country)
# https://news.usask.ca/articles/colleges/2021/celebrating-100-years-of-horticulture-at-usask.php
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Dr\\. C\\.F\\. Patterson"),
                      "Canada", dat$country)
# https://sagrainmag.co.za/2017/06/16/news-snippets-nuusbrokkies/
dat$country <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`, "Sydney Walter Nelson ,"),
                      "South Africa", dat$country)



table(dat$country)
table(is.na(dat$country))

manual_country <- dat[is.na(dat$country) & dat$unknown != T,]




dat$coop_info_clean <- str_remove_all(dat$`#MainContent_lblCoopInfo`, '\\.')
uni <- "University|Unversity|Univ(\\b|[A-Z0-9])|Virginia Tech|Virginia Polytechnic Institute|Texas A\\&M|WSU Bread Lab|Board of Regents|Center for Applied Genetic Technologies|NDSU Research Foundation|Virginia Bioinformatics Institute|Oklahoma A\\&M College"
govt <- "USDA|DBNRRC|U\\s?S Department of Agriculture|Agric Exp Station|Agricultural Experiment Station|US Army|Bureau of Plant Introduction"
stategovt <- "Research & Extension Center|Alaska Plant Materials Center|Tidewater Agricultural Research and Ext|Piedmont Agricultural Res and Ext|Virginia Agricultural Res and Ext|Texas Agricultural Experiment Station|Virginia Agric Research and Extension Center|VA Ag Res \\& Ext Center"
forgovt <- "Agriculture \\& Agri\\-Food Canada|Agriculture and Agri\\-Food Canada|Alberta Agriculture \\& ForestryField Crop Development Centre|Agriculture CanadaResearch Station|National Research Institute|International Center for Agric Research|Agriculture and Agri\\_food Canada|Sugarcane Breeding Station|Wheat Breeding & Genetics SectionCereal Crops Research Institute|Institute of Agriculture|Cotton Research Institute|Alberta Agriculture \\& Rural Development|Instituto Agronomico \\- Compinas|Alberta AgricultureField Crop|Central Research Institute for Field Crops|National Institute for Biotechnology \\& Genetic Engineering|Lacombe Research Centre|Plant Gene Resource of Canada|Alberta AgricultureFood and Rural|Alberta AgricultureFood \\& Rural|Agriculture CanadaMorden Research Station|Nakhon Sawan Field Crops Center"
co <- "\\bInc(\\b|[A-Z0-9])|Company|Co(\\b|[A-Z0-9])|Corporation|Corp(\\b|[A-Z0-9])|LLC(\\b|[A-Z0-9])|AgriPro|Albert Lea Seeds|Highland Specialty Grains|Nutrien Ag Solutions|Syngenta Crop Protection|Texas AgriScience|KWS Lochow GMBH|KWS Cereals USA|Especialistas En Papayas, SA|Sakata Seed America|Kan\\-Do Plant Breeding Services|Admiral Maltings|RAGT|McKee, Voorhees \\& Sease|Tom Wagner Seeds|Seminis Vegetable Seeds|Rijk Zwaan|ProGene Plant Research|Limagrain Cereal Seeds|Nunhems"
nonprofit <- "Virginia Foundation Seed Stocks Farm|Crop Improvement Assoc|Colorado Wheat Research Foundation|Frank J Kutka|Seed We Need|CIMMYT"
dat$type <- NA
# US company = 2, includes uni...
# Foreign company = 3
# Domestic indvl = 4
# For indvl = 5
# US govt = 6
# For govt = 7
# 08 U.S. county government
# 09 U.S. state government
# 10, nonprofit domestic
# 11, nonprofit foreign
# 12, uni
# 12, foreign uni
dat$type <- ifelse(str_detect(dat$coop_info_clean,
                              co) & dat$country == "United States", 2, dat$type)
dat$type <- ifelse(str_detect(dat$coop_info_clean,
                              co) & dat$country != "United States", 3, dat$type)
dat$type <- ifelse(str_detect(dat$coop_info_clean,
                        uni) & dat$country == "United States", 12, dat$type)
dat$type <- ifelse(str_detect(dat$coop_info_clean,
                              uni) & dat$country != "United States", 13, dat$type)
dat$type <- ifelse(str_detect(dat$coop_info_clean,
                              govt), 6, dat$type)
dat$type <- ifelse(str_detect(dat$coop_info_clean,
                              stategovt) & dat$country == "United States", 9, dat$type)
dat$type <- ifelse(str_detect(dat$coop_info_clean,
                              forgovt) & dat$country != "United States", 7, dat$type)
dat$type <- ifelse(str_detect(dat$coop_info_clean,
                              nonprofit) & dat$country == "United States", 10, dat$type)
dat$type <- ifelse(str_detect(dat$coop_info_clean,
                              nonprofit) & dat$country != "United States", 11, dat$type)
dat$type <- ifelse(str_detect(dat$coop_info_clean, 'Unknown') & 
                    is.na(dat$country) & is.na(dat$type), 'X', dat$type)
table(is.na(dat$type))
dat$type <- ifelse(is.na(dat$type) & dat$country == "United States", 4, dat$type)
dat$type <- ifelse(is.na(dat$type) & dat$country != "United States", 5, dat$type)

table(is.na(dat$type))

dat$country <- ifelse(is.na(dat$country), "Unknown", dat$country)
dat$type <- ifelse(is.na(dat$type), "Unknown", dat$type)

check <- dat[dat$country %in% c("United States", "Unknown") &
               dat$type == "Unknown",]

usmap <- usmapdata::us_map()
statenames <- usmap$full
statenames <- c(statenames, "Puerto Rico")
dat$state <- NA
for(i in 1:nrow(dat)){
  if(dat$country[i] == "United States" & !is.na(dat$country[i])){
    for(j in 1:length(statenames)){
      dat$state[i] <- ifelse(str_detect(dat$`#MainContent_lblCoopInfo`[i],
                                        statenames[j]), statenames[j], dat$state[i])
    }
  }
}

dat$state <- ifelse(is.na(dat$state), "Unknown", dat$state)

saveRDS(dat, '~/OneDrive - University of Exeter/data/grin/cooperators.RDS')
