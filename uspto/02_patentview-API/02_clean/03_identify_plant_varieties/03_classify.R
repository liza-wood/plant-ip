# Testing with the API
library(dplyr)
library(httr)
library(jsonlite)
library(stringr)
source('code/01_get_data/uspto/02_patent-search-API/02_clean/00_incorrect-ids.R')
source('~/rproj/plants/climate_mission/keys.R')
source('~/rproj/plants/climate_mission/code/02_classify_abstracts/functions.R')
uspto_raw <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')
uspto_raw <- uspto_raw[!(uspto_raw$patent_id %in% incorrect_ids),]
uspto_claims <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_claims_clean.RDS')
uspto_raw <- left_join(uspto_raw, uspto_claims[,c('patent_id', 'claim1_text')])
utility <- uspto_raw[uspto_raw$patent_type == "utility",]

instructions <- "For each patent claim related to plants, classify it as one of the following categories based on the claim language:

Variety: Claims directed to a specific cultivated plant or hybrid variety with a designated name or deposit (e.g., 'a corn line designated DK554' or a plant with a seed deposit accession number). Claims to a specific variety supersede process claims if both are present.

Trait: Claims directed to isolated genetic elements, polynucleotides, proteins, transgenic events, or other traits that can be introduced into multiple varieties without specifying a particular plant line.

Process: Claims directed to methods or processes related to breeding, selection, screening, or production of plants.

Broad Plant: Claims that recite any plant of a species meeting defined phenotypic or genotypic criteria (such as oil content thresholds, presence of a mutation or allele), but do not reference a specific named or deposited variety, and are not solely directed to isolated genetic elements or processes. This category also includes claims that describe plants broadly comprising a defined genetic introgression or trait and include a deposit as an example or reference, but where the claim language is broad enough to cover any plant containing that introgression or trait regardless of variety identity. Such claims may cover multiple different varieties or germplasm meeting the trait criteria.

Uncertain: Use this category when it is unclear which classification fits best.

Respond only with the 1-2 words required to classify the patent: 'variety', 'trait', 'process', 'broad plant', or 'uncertain'. 
"

test_results = readRDS('~/OneDrive - University of Exeter/data/patent_bargain/test_gpt_class_results_prompt4_oct72025.RDS')
class_results <- vector("list", nrow(utility))

class_results <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/gpt_variety_class_results_total_Oct72025.RDS')

null_items <- c()
for(i in 1:length(class_results)){
  null_items <- c(null_items, is.null(class_results[[i]]))
}
table(null_items) 

table(lubridate::year(utility$patent_date))
run_ids <- utility$patent_id[lubridate::year(utility$patent_date) %in% c(1977:2024)]
# Can do like 2600 per day
# Tuesday: 1977:~2001
# Wednesday: 2001:~2011 
# 2855 requests, 10 cents ; 2915 requests, 15 cents ; 3054 requests, 25 cents -- this price rockets up after 1 million tokens 
# R: 2011:~2014 # 2675 requests
# F: 2014:~2016 # 2634 requests
# S: 2016:~2019 # 2452 requests
# Su: 2019:~2021 # 2655
# M: 2022-2024

for(i in 1:nrow(utility)){ 
  # Only run those designated this time
  if(!(utility$patent_id[i] %in% run_ids)){ next }
  if(utility$patent_id[i] %in% names(class_results)){ next }
  if(is.na(utility$claim1_text[i]) | utility$claim1_text[i] == ""){ next }
  if(utility$patent_id[i] %in% names(test_results)) { 
    test_id = which(names(test_results) == utility$patent_id[i])
    class_results[[i]] = test_results[[test_id]]
    names(class_results)[i] <- utility$patent_id[i]
    #print(paste("Check i=", i, "for test replacement"))
    next
    }
  class_results[[i]] <- chatGPT_classify(utility$claim1_text[i], 
                                         temperature = 0.1, 
                                         top_p = 0.5,
                                         modelName = "gpt-4.1")
  names(class_results)[i] <- utility$patent_id[i]
  if(i %in% seq(300, nrow(utility), by = 300)){
    # chatgpt has a tokens per minute max (10,000 per min), so approx every 5 runs
    # 10,000 was when I was tier 1 (so i skipped by = 5)
    # I was upgraded to tier 3 so now it is 80,000 per min, so skip by = 40
    # Upgraded again to tier 4, so now 300,000 per min, so skip by = 120
    # Now 2,000,000 per min, so could do way more but I like the pauses
    print("Taking a pause")
    Sys.sleep(60)
  }
}

saveRDS(class_results, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/gpt_variety_class_results_total_Oct72025.RDS')

