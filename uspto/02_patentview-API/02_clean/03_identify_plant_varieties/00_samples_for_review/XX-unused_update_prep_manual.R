library(stringr)
library(dplyr)
## Bin patents into categories
source('code/01_get_data/uspto/02_patent-search-API/02_clean/00_incorrect-ids.R')
crops <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_crop_clean.RDS')
claims <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_claims.RDS')
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')
uspto <- uspto[!(uspto$patent_id %in% incorrect_ids),]
uspto <- uspto[, c("patent_id", "patent_title", "patent_abstract", "patent_type")]
table(uspto$patent_type)
uspto <- left_join(uspto, crops[c('patent_id', 'cpc_group_id', 'fao_crop_common', 'has_A01H134')])

# 0. Pre-coded ----
## Read in what Julie and Paulina have already classified and add to manual binning
manual <- googlesheets4::read_sheet('https://docs.google.com/spreadsheets/d/1dPk_3FStxn6mQ6MRdzZUUdcQjtClOmGcBYUYplv_x1I/edit?gid=1942650492#gid=1942650492')
manual_df <- manual[!is.na(manual$patent_id) &
                      manual$is_plant_variety_TF %in% c("T", "F"), c('patent_id', 'is_plant_variety_TF')]

manual_variety <- googlesheets4::read_sheet('https://docs.google.com/spreadsheets/d/1U-A201oDWtTGaDz0ngj08842r7cOw20JbYV1DaJsIKE/edit?gid=0#gid=0')
manual_variety <- manual_variety[manual_variety$notes != "Duplicate" | is.na(manual_variety$notes),]
table(manual_variety$valid_variety)
manual_variety$valid_variety <- unlist(manual_variety$valid_variety)
manual_variety$valid_variety <- ifelse(manual_variety$valid_variety == "TRUE", "VARIETY",
                                       ifelse(manual_variety$valid_variety == "FALSE", "UNCERTAIN",
                                              manual_variety$valid_variety))
colnames(manual_variety)[which(colnames(manual_variety) == "valid_variety")] <- 'valid'

manual_ge <- googlesheets4::read_sheet('https://docs.google.com/spreadsheets/d/1YUJQnLen05x9N8pd7rKjaXAmj8_1KS2HpDVz07sa6mg/edit?gid=0#gid=0')
manual_ge <- manual_ge[manual_ge$notes != "Duplicate" | is.na(manual_ge$notes),]
manual_ge$valid_GE <- unlist(manual_ge$valid_GE)
table(manual_ge$valid_GE)
manual_ge$valid_GE <- ifelse(manual_ge$valid_GE == "TRUE", "GE",
                                       ifelse(manual_ge$valid_GE == "FALSE", "UNCERTAIN",
                                              manual_ge$valid_GE))
colnames(manual_ge)[which(colnames(manual_ge) == "valid_GE")] <- 'valid'

manual_method <- googlesheets4::read_sheet('https://docs.google.com/spreadsheets/d/14uLQwAm8jVlhbpOilytQs7vZURiBNjjFQzKxouXc_eU/edit?gid=0#gid=0')
manual_method <- manual_method[manual_method$notes != "Duplicate" | is.na(manual_method$notes),]
manual_method$valid_method <- unlist(manual_method$valid_method)
table(manual_method$valid_method)
manual_method$valid_method <- ifelse(manual_method$valid_method == "TRUE", "METHOD",
                             ifelse(manual_method$valid_method == "FALSE", "UNCERTAIN",
                                    manual_method$valid_method))
colnames(manual_method)[which(colnames(manual_method) == "valid_method")] <- 'valid'
manual_df2 <- rbind(manual_variety[,1:16], manual_ge[,1:16], manual_method[,1:16])
# Reassigne
manual_df2$accession <- str_detect(manual_df2$all_claims, '[Aa]ccession|\\bATCC\\b|\\b[Dd]eposit')
# 1. Explore the manual coding ----
table(manual_df2$valid)

table(manual_df2$has_A01H134[manual_df2$valid == "METHOD"])
table(manual_df2$accession[manual_df2$valid == "METHOD"])
table(manual_df2$accession[manual_df2$valid == "METHOD"], 
      manual_df2$has_A01H134[manual_df2$valid == "METHOD"])

table(manual_df2$has_A01H134[manual_df2$valid == "VARIETY"])
table(manual_df2$accession[manual_df2$valid == "VARIETY"])
table(manual_df2$accession[manual_df2$valid == "VARIETY"], 
      manual_df2$has_A01H134[manual_df2$valid == "VARIETY"])


# 2. Set up claims ----
## Changes: If missing claim 0, I am putting in the first claim, not all claims
claims <- claims[claims$patent_id %in% uspto$patent_id,]

for(i in 1:nrow(uspto)){
  all_claims <- claims[claims$patent_id == uspto$patent_id[i],]
  all_claims <- arrange(all_claims, claim_sequence)
  
  if(nrow(all_claims) > 0){
    claims1 <- all_claims[all_claims$claim_sequence == 0,]
    if(nrow(claims1) > 0){
      uspto$claim1_text[i] <- trimws(str_remove_all(claims1$claim_text, '^1\\s\\.|^1\\.'))
      ##Mostly want to look only at the first 7 words
      uspto$first_seven_words[i] <- word(uspto$claim1_text[i], 1, 7)
    } else if(nrow(all_claims) > 0){
      uspto$claim1_text[i] <- trimws(str_remove_all(all_claims$claim_text[1], '^1\\s\\.|^1\\.'))
      uspto$first_seven_words[i] <- word(uspto$claim1_text[i], 1, 7)
    } 
    
    all_claims <- paste(str_remove_all(all_claims$claim_text, '^\\d{1,2}\\.\\s?'), 
                        collapse = ";; ")
    uspto$all_claims[i] <- all_claims
  } else {
    uspto$claim1_text[i] <- NA
    uspto$first_seven_words[i] <- NA
  }
}


saveRDS(manual_df2, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/variety_classification_manual.RDS')


########################################################################
# ------------------------ IGNORING ------------------------------
########################################################################
# 29 have no claim text
table(uspto$claim1_text == "")

# 2. Accession as a gut check ----
uspto$accession_claim1 <- str_detect(uspto$claim1_text, '[Aa]ccession|\\bATCC\\b|\\b[Dd]eposit')
uspto$accession_allclaims <- str_detect(uspto$all_claims, '[Aa]ccession|\\bATCC\\b|\\b[Dd]eposit')

# 3. GE ---- 
## Do this before method 

manual_ge_ids <- manual_df2$patent_id[manual_df2$valid == "GE"]

ge_terms <- paste0(c("[Rr]eductase", "[Ss]ynthase", "[Oo]xidase", 
                     "[Tt]ransferase", "[Hh]ydrolase", "[Ii]somerase",
                     "[Hh]eterologous", '[Ee]xpression vector', '[Ee]xpression cassette',
                     #"CRISPR", 
                     "[Ii]solated polynucleotide", '[Cc]himeric',
                     "[Nn]ucleic acid construct", "[Nn]ucleic acid isolate", 
                     "[Pp]olynucleotide encoding", '[Nn]ucleaic acids? encoding',
                     "[Kk]nocked out", "[Kk]nocking out", "(^|\\s)[Tt]ransgen", "[Gg]ene edit",
                     "[Rr]ecombinant", "[Aa]grobacterium", "[Ee]vent "), collapse = "|")
ge_ids <- uspto$patent_id[str_detect(uspto$claim1_text, ge_terms)] 

# These patents got picked up based on the broad brush of the previous patterns, and now we want to scale back a little bit
bad_synthase <- c("resistance to acetohydroxyacid synthase",
                  "and a polyphenol oxidase activity is significantly lower")
patenting_transgenes <- c('one or more traits transgenes', 'one or more transgenes', 
                          'one or more transgenic',
                          'one or more backcross conversion traits or transgenes', 
                          'one or more genes or transgenes', "methods? for introducing transgenes",
                          'containing at least one mutant gene or a transgene with at least one other corn line',
                          "methods for introgressing a transgenic (or mutant )?trait", 
                          "methods for introgressing a transgenic, mutant trait", 
                          "methods for producing a transgenic potato",
                          "methods for producing plants, and to methods for producing other tomato rootstock lines, cultivars, transgenic plants",
                          'through the introduction of a transgene or by breeding',
                          'such as gene\\-edited plants, transgenically\\-modified plants',
                          'parts may be used for breeding or creating transgenic plants',
                          'through the introduction of a transgene, through mutagenesis',
                          "methods of producing transgenic plants using the plants",
                          'further comprising transgenic genes and mutant genes',
                          'further relates to transgenic (corn|soubean|soybean) plants [Pp]roduced', 
                          'also relates to maize plants of inbred line NP2315 containing a transgene',
                          'into which one or more specific, single gene traits, for example, transgenes, have been transformed', 
                          'relates to methods for introducing (a transgene|transgenic transgenes)',
                          'relates to methods of producing non-transgenic and transgenic glyphosate tolerant grass plants',
                          'transformed plants produced by these methods, progeny transgenic plants, and seed derived therefrom',
                          'transformation utilizing transgenes are disclosed',
                          'methods for introducing another transgenic trait',
                          'as well as to transgenic cotton plants and seeds produced by transformation of this new variety')
exceptions <- paste0(unique(c(bad_synthase, patenting_transgenes)), collapse = "|")
exceptions_ids <- uspto$patent_id[str_detect(uspto$claim1_text, exceptions) & !is.na(uspto$claim1_text)] 

# Now filter
uspto$GE <- ifelse(uspto$patent_id %in% c(ge_ids, manual_ge_ids) & 
                     !uspto$patent_id %in% exceptions_ids, T, F)
table(uspto$GE)

# 3. Methods ----
manual_method_ids <- manual_df2$patent_id[manual_df2$valid == "METHOD"]

method_ids <- c( "6046391", #"10113181", "10329549", "10329574",
                 "10398099", "10772274", #"10822614", 
                 "10905060", #"10920235",
                 "11045670", "11129337", "11166421", "11166422", #"11427833",
                 #"11542514", 
                 "11602107", "11812750",
                 "11814661", "11844321", "11917959",
                 "11930752", "11985932")

method_pattern_title <- '^Method|^Preparation|^Control of|^Constructs for|^Compositions and method|^Apparatus for|^Apparatus and method'

uspto$method <- ifelse((str_detect(uspto$claim1_text, 
                                  "An? (novel |improved |breeding |soybean genetic transformation )?(method|process)") &
                          !is.na(uspto$claim1_text) &
                          (uspto$accession_allclaims == F & uspto$has_A01H134 == T)) |
                         uspto$cpc_group_id %in% c('multiple with no determination', 
                                                   'generic with no determination') |
                         uspto$patent_id %in% c(manual_method_ids, method_ids),
                       T, F)
table(uspto$method)

# 1. Varieties by default ----
## Start with all of them as NA
uspto$variety <- ifelse(uspto$patent_type == "plant", T, F)
uspto$variety <- ifelse(uspto$accession_allclaims == T & uspto$has_A01H134 == F, T, uspto$variety)
table(uspto$variety)

# Divide into bins for checking ----
## Varieties
varieties <- uspto[uspto$variety == T & uspto$patent_type == "utility",]

### Check with previous: Are there any obvious mistakes?
table(varieties$patent_id %in% manual_df$patent_id[manual_df$is_plant_variety_TF == "F"]) # MISTAKES
table(varieties$patent_id %in% manual_df$patent_id[manual_df$is_plant_variety_TF == "T"]) # MISTAKES

table(varieties$patent_id %in% manual_df2$patent_id[manual_df2$valid == "VARIETY"]) # MISTAKES
table(varieties$patent_id %in% manual_df2$patent_id[manual_df2$valid != "VARIETY"]) # MISTAKES


varieties <- arrange(varieties, patent_title)


## GE ----
### Check with previous: Are there any obvious mistakes?
table(ge$patent_id %in% manual_df$patent_id[manual_df$is_plant_variety_TF == "F"]) # No mistakes
table(ge$patent_id %in% manual_df$patent_id[manual_df$is_plant_variety_TF == "T"]) # No mistakes
ge <- uspto[uspto$GE == T & uspto$patent_type == "utility",]
ge <- arrange(ge, patent_title)
prop.table(table(ge$accession)) 


## Method ----
method <- uspto[uspto$method == T & uspto$patent_type == "utility",]
### Check with previous: Are there any obvious mistakes?
table(method$patent_id %in% manual_df$patent_id[manual_df$is_plant_variety_TF == "F"]) # Okay
table(method$patent_id %in% manual_df$patent_id[manual_df$is_plant_variety_TF == "T"]) # No
which(method$patent_id %in% manual_df$patent_id[manual_df$is_plant_variety_TF == "T"])
method$patent_title[457]
method$patent_id[457]
method <- arrange(method, patent_title)
prop.table(table(method$accession)) 


## Unclear ----
unclear <- uspto[uspto$variety == F & uspto$GE == F & uspto$method == F,]
prop.table(table(unclear$accession))






# 1. Varieties ----
## Start with all of them as NA
uspto$variety <- ifelse(uspto$patent_type == "plant", T, NA)
uspto$variety <- ifelse(uspto$accession_allclaims == T, T, uspto$variety)

variety_pattern_claim7 <- '[Vv]ariety|[Cc]ultivar\\b|[Cc]ultivated variety| designated|^\\S+\\s+line\\b|new and distinct'
variety_pattern_title <- '[Vv]ariety|[Cc]ultivar\\b|[Cc]ultivated variety|\\b[Ll]ine|^\\S+\\s+hybrid\\b|^\\S+\\s+inbred\\b| plant named '
variety_pattern_abstract <- 'new and distinct| designated'
uspto$variety <- ifelse(is.na(uspto$variety) &
                          ((!is.na(uspto$first_seven_words) &
                              str_detect(uspto$first_seven_words, variety_pattern_claim7))), #| str_detect(uspto$patent_title, variety_pattern_title) |
                             #(!is.na(uspto$patent_abstract) &
                               # str_detect(uspto$patent_abstract, variety_pattern_abstract)))
                            T, uspto$variety)
table(is.na(uspto$variety))

# These I looked through 
manual_titles <- c('Downy Mildew resistant cucumber plants', 
                   'High stability peanut', 'No-heat Jalapenos',
                   'Lettuce named', 'Sweet corn hybrid named', 'Garden bean named',
                   'Glyphosate tolerant perennial ryegrass named',
                   'Brassica rapa var nipposinica named ',
                   'Sweet corn hybrid', 'Dent corn hybrid', 'Dent corn inbred',
                   'Synthetic corn hybrid', 'Wild rocket varieties',
                   'Sweet pepper hybrid', 'Tomato rootstock', 'Melon cultivars',
                   'Inbred corn plant', 'Hybrid rice ', 'Hybrid corn')
uspto$variety <- ifelse(is.na(uspto$variety) &
                          !is.na(uspto$patent_title) &
                          str_detect(uspto$patent_title, 
                                     paste(manual_titles, collapse = "|")), T,
                        uspto$variety)

uspto$variety <- ifelse(is.na(uspto$variety), F, uspto$variety)
table(uspto$variety) # 1953 are not clear cases





# Temporary
saveRDS(uspto, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_varieties_binned_temporary.RDS')


unclear <- arrange(unclear, patent_title)
saveRDS(unclear, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_unclear_varieties.RDS')
write.csv(unclear, '~/Google Drive/My Drive/patent-bargain-data/patents_unsure_classification.csv', row.names = F)


# SHOULD NOT BE CONSIDERED VARIETY ACCORDING TO MANUAL CHECKS
# 11566257, 11553659, 11844323, 11827893, 11697822

# SHOUDL BE CONSIDERED A VARIETY ACCORDING TO MANUAL CHECKS
# 11785908

# UNCLEAR
# 11690339


