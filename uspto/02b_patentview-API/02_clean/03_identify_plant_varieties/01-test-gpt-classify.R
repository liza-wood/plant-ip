# Testing with the API
library(httr)
library(jsonlite)
library(stringr)
source('00_config.R')
source('uspto/02_LEGACY-patentview-API/02_clean/03_identify_plant_varieties/functions.R')

manual_df2 <- readRDS(paste0(DATA_DIR, 'data_clean/uspto/variety_classification_manual.RDS'))
uspto <- readRDS(paste0(DATA_DIR, 'data_clean/uspto/uspto_claims_clean.RDS'))

# Prompt 4  -- see below for other trialed prompts
instructions <- "For each patent claim related to plants, classify it as one of the following categories based on the claim language:

Variety: Claims directed to a specific cultivated plant or hybrid variety with a designated name or deposit (e.g., 'a corn line designated DK554' or a plant with a seed deposit accession number). Claims to a specific variety supersede process claims if both are present.

Trait: Claims directed to isolated genetic elements, polynucleotides, proteins, transgenic events, or other traits that can be introduced into multiple varieties without specifying a particular plant line.

Process: Claims directed to methods or processes related to breeding, selection, screening, or production of plants.

Broad Plant: Claims that recite any plant of a species meeting defined phenotypic or genotypic criteria (such as oil content thresholds, presence of a mutation or allele), but do not reference a specific named or deposited variety, and are not solely directed to isolated genetic elements or processes. This category also includes claims that describe plants broadly comprising a defined genetic introgression or trait and include a deposit as an example or reference, but where the claim language is broad enough to cover any plant containing that introgression or trait regardless of variety identity. Such claims may cover multiple different varieties or germplasm meeting the trait criteria.

Uncertain: Use this category when it is unclear which classification fits best.

Respond only with the 1-2 words required to classify the patent: 'variety', 'trait', 'process', 'broad plant', or 'uncertain'. 
"

## This process takes ~409116 tokens with 4.1
test <- uspto[uspto$patent_id %in% manual_df2$patent_id,]
class_results <- list()
for(i in 1:nrow(test)){ 
  if(test$patent_id[i] %in% names(class_results)){ next }
    if(is.na(test$claim1_text[i]) | test$claim1_text[i] == ""){ next }
  class_results[[i]] <- chatGPT_classify(instructions = instructions, 
                                         prompt = test$claim1_text[i], 
                                         temperature = 0.1, 
                                         top_p = 0.5,
                                         modelName = "gpt-4.1")
  names(class_results)[i] <- test$patent_id[i]
  if(i %in% seq(200, nrow(test), by = 200)){
    # chatgpt has a tokens per minute max (10,000 per min), so approx every 5 runs
    # 10,000 was when I was tier 1 (so i skipped by = 5)
    # I was upgraded to tier 3 so now it is 80,000 per min, so skip by = 40
    # Upgraded again to tier 4, so now 300,000 per min, so skip by = 120
    Sys.sleep(60)
  }
}

saveRDS(class_results, paste0(DATA_DIR, 'data_gpt/test_gpt_class_results_prompt4_oct72025.RDS'))

### ------------------------------------------
# Prompt 1-3 was with all claims, prompt 4 is with claim1

# Prompt1
instructions <- "These are the claims listed for a patent related to plants (each claim is separated by ;;). Based on reading the claim text, you have two tasks. First is to determine whether the patent is for a *specific cultivated variety* or *processes or methods* related to plant breeding and/or production. For example, a corn line with a designated name would be a 'variety', while a breeding method of a disease-resistant trait would be a 'process'. 

Your second task is to determine whether the patent involved the use of genetic engineering techniques, which you will classify as either 'TRUE' or 'FALSE'

Respond by reporting only the word 'variety' or 'process' for your response to Task 1 and then 'TRUE' or 'FALSE' for your response to Task 2. Separate these responses by a semi-colon. For exmaple, for a patent that is about a breeding method that does not use genetic engineering techniques, your response would be: 'process; FALSE'
"

# Prompt2
instructions <- "These are the claims listed for a patent related to plants (each claim is separated by ;;). Based on reading the claim text, you have two tasks. First is to determine whether the patent is for a *specific cultivated variety* or *processes or methods* related to plant breeding and/or production. For example, a corn line with a designated name would be a 'variety', while a breeding method of a disease-resistant trait would be a 'process'. 

Your second task is to determine whether the patent involved the use of genetic engineering techniques, which you will classify as either 'TRUE' or 'FALSE'

Respond by reporting only the word 'variety' or 'process' for your response to Task 1. Some patents may claim both a specific variety and the process for creating it, in which cases 'variety' supercedes 'process'. Then respond with either 'TRUE' or 'FALSE' for your response to Task 2. Separate these responses by a semi-colon. For exmaple, for a patent that is about a breeding method that does not use genetic engineering techniques, your response would be: 'process; FALSE'
"

# Prompt3
instructions <- "These are the claims listed for a patent related to plants (each claim is separated by ;;). Based on reading the claim text, you have two tasks. First is to determine whether the patent is for a *specific cultivated variety* or *processes or methods* related to plant breeding and/or production. For example, a corn line with a designated name would be a 'variety', while a breeding method of a disease-resistant trait would be a 'process'. 

Your second task is to determine whether the patent involved the use of genetic engineering techniques, which you will classify as either 'TRUE' or 'FALSE'

Respond by reporting either the word 'variety' or 'process' for your response to Task 1. Some patents may claim both a specific variety and the process for creating it, in which cases 'variety' supercedes 'process'. In cases where it is not clear, you can answer 'uncertain'. Then respond with either 'TRUE' or 'FALSE' for your response to Task 2. In cases where it is not clear, you can answer 'uncertain'. Separate these responses by a semi-colon. For example, for a patent that is about a breeding method that does not use genetic engineering techniques, your response would be: 'process; FALSE'. For another example, if there is a patent that is not clearly variety or process, but does seem to use genetic engineering, your response would be: 'uncertain; TRUE'
"
