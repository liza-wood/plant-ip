library(stringr)
library(dplyr)
## Bin patents into categories
source('code/01_get_data/uspto/02_patent-search-API/02_clean/00_incorrect-ids.R')
uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_claims_clean.RDS')


# 0. Accession as a gut check ----
uspto$accession <- str_detect(uspto$claim1_text, '[Aa]ccession|\\bATCC\\b|\\b[Dd]eposit')

# 1. Varieties ----
## Start with all of them as NA
uspto$variety <- ifelse(uspto$patent_type == "plant", T, NA)

variety_pattern_title <- '[Vv]ariety|[Cc]ultivar\\b|[Cc]ultivated variety|\\b[Ll]ine|^\\S+\\s+hybrid\\b|^\\S+\\s+inbred\\b| plant named '
variety_pattern_claim7 <- '[Vv]ariety|[Cc]ultivar\\b|[Cc]ultivated variety| designated|^\\S+\\s+line\\b'
variety_pattern_abstract <- 'new and distinct| designated'
uspto$variety <- ifelse(is.na(uspto$variety) &
                            ((!is.na(uspto$first_seven_words) &
                                str_detect(uspto$first_seven_words, variety_pattern_claim7)) | str_detect(uspto$patent_title, variety_pattern_title) |
                               (!is.na(uspto$patent_abstract) &
                                  str_detect(uspto$patent_abstract, variety_pattern_abstract))), T, uspto$variety)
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

# 2. GE -- do this before method
ge_terms <- paste0(c("[Rr]eductase", "[Ss]ynthase", "[Oo]xidase", 
              "[Tt]ransferase", "[Hh]ydrolase", "[Ii]somerase",
              "[Hh]eterologous", '[Ee]xpression vector', '[Ee]xpression cassette',
              #"CRISPR", 
              "[Ii]solated polynucleotide", '[Cc]himeric',
              "[Nn]ucleic acid construct", "[Nn]ucleic acid isolate", 
              "[Pp]olynucleotide encoding", '[Nn]ucleaic acids? encoding',
              "[Kk]nocked out", "[Kk]nocking out", "(^|\\s)[Tt]ransgen", "[Gg]ene edit",
              "[Rr]ecombinant", "[Aa]grobacterium"), collapse = "|")
ge_ids <- uspto$patent_id[str_detect(uspto$patent_abstract, ge_terms) |
                           str_detect(uspto$patent_title, ge_terms)] 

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
exceptions_ids <- uspto$patent_id[str_detect(uspto$patent_abstract, exceptions)] 

# Now filter
uspto$GE <- ifelse(uspto$patent_id %in% ge_ids & 
                     !uspto$patent_id %in% exceptions_ids, T, F)
table(uspto$GE)

# 3. Methods ----
method_ids <- c( "6046391", #"10113181", "10329549", "10329574",
                 "10398099", "10772274", #"10822614", 
                 "10905060", #"10920235",
                 "11045670", "11129337", "11166421", "11166422", #"11427833",
                 #"11542514", 
                 "11602107", "11812750",
                 "11814661", "11844321", "11917959",
                 "11930752", "11985932")

method_pattern_title <- '^Method|^Preparation|^Control of|^Constructs for|^Compositions and method|^Apparatus for|^Apparatus and method'

uspto$method <- ifelse(str_detect(uspto$patent_title, method_pattern_title) |
                         uspto$cpc_group_id %in% c('multiple with no determination', 
                                                   'generic with no determination') |
                         uspto$patent_id %in% method_ids,
                       T, F)
table(uspto$method)

# Temporary
saveRDS(uspto, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_varieties_binned_temporary.RDS')

# Divide into bins for checking ----

## Read in what Julie and Paulina have already classified and add to manual binning
manual <- googlesheets4::read_sheet('https://docs.google.com/spreadsheets/d/1dPk_3FStxn6mQ6MRdzZUUdcQjtClOmGcBYUYplv_x1I/edit?gid=1942650492#gid=1942650492')
manual_df <- manual[!is.na(manual$patent_id) &
                      manual$is_plant_variety_TF %in% c("T", "F"), c('patent_id', 'is_plant_variety_TF')]

## Varieties
varieties <- uspto[uspto$variety == T & uspto$patent_type == "utility",]
### Check with previous: Are there any obvious mistakes?
table(varieties$patent_id %in% manual_df$patent_id[manual_df$is_plant_variety_TF == "F"]) # No mistakes
table(varieties$patent_id %in% manual_df$patent_id[manual_df$is_plant_variety_TF == "T"]) # No mistakes

table(varieties$GE)
table(varieties$method)

prop.table(table(varieties$accession)) 
table(varieties$has_A01H134, varieties$accession)
varieties <- arrange(varieties, patent_title)

### How many to look at?
sample_n <- nrow(varieties) * .05

## Take varieties that are overlapping with method and GE
overlap <- varieties[varieties$GE == T | varieties$method == T,]
acc <- varieties[varieties$accession == F,]
sample_n <- sample_n-(nrow(overlap)+nrow(acc))
set.seed(22)
variety_sample <- varieties[varieties$patent_id %in% 
                                     sample(varieties$patent_id, sample_n),]
variety_sample <- rbind(overlap, acc, variety_sample)
variety_sample$valid_variety <- NA
variety_sample <- arrange(variety_sample, patent_title)

write.csv(variety_sample, '~/Google Drive/My Drive/patent-bargain-data/varieties_sample.csv', row.names = F)

## GE ----
### Check with previous: Are there any obvious mistakes?
table(ge$patent_id %in% manual_df$patent_id[manual_df$is_plant_variety_TF == "F"]) # No mistakes
table(ge$patent_id %in% manual_df$patent_id[manual_df$is_plant_variety_TF == "T"]) # No mistakes
ge <- uspto[uspto$GE == T & uspto$patent_type == "utility",]
ge <- arrange(ge, patent_title)
prop.table(table(ge$accession)) 

### How many to look at?
sample_n <- nrow(ge) * .25

## inlcude GE that have accession for doible check 
acc <- ge[ge$accession == T,]
sample_n <- sample_n-nrow(acc)
set.seed(22)
ge_sample <- ge[ge$patent_id %in% 
                          sample(ge$patent_id[!(ge$patent_id %in% varieties$patent_id)], sample_n),]
ge_sample <- rbind(acc, ge_sample)
ge_sample <- arrange(ge_sample, patent_title)

ge_sample$valid_GE <- NA

write.csv(ge_sample, '~/Google Drive/My Drive/patent-bargain-data/ge_sample.csv', row.names = F)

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

### How many to look at?
sample_n <- nrow(method) * .25

## inlcude method that have accession for doible check 
acc <- method[method$accession == T,]
sample_n <- sample_n-nrow(acc)
set.seed(22)
method_sample <- method[method$patent_id %in% 
                        sample(method$patent_id[!(method$patent_id %in% varieties$patent_id)], sample_n),]
method_sample <- rbind(acc, method_sample)
method_sample <- arrange(method_sample, patent_title)

method_sample$valid_method <- NA

write.csv(method_sample, '~/Google Drive/My Drive/patent-bargain-data/method_sample.csv', row.names = F)


## Unclear ----
unclear <- uspto[uspto$variety == F & uspto$GE == F & uspto$method == F,]
prop.table(table(unclear$accession))

unclear <- arrange(unclear, patent_title)
saveRDS(unclear, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_unclear_varieties.RDS')
write.csv(unclear, '~/Google Drive/My Drive/patent-bargain-data/patents_unsure_classification.csv', row.names = F)


# SHOULD NOT BE CONSIDERED VARIETY ACCORDING TO MANUAL CHECKS
# 11566257, 11553659, 11844323, 11827893, 11697822

# SHOUDL BE CONSIDERED A VARIETY ACCORDING TO MANUAL CHECKS
# 11785908

# UNCLEAR
# 11690339

