library(stringr)
library(dplyr)
source('00_config.R')
## Bin patents into categories
source('uspto/02_patentview-API/02_clean/00_incorrect-ids.R')
crops <- readRDS(paste0(DATA_DIR, 'data_clean/uspto/uspto_crop_clean.RDS'))
claims <- readRDS(paste0(DATA_DIR, 'data_raw/uspto/uspto_claims.RDS'))
uspto <- readRDS(paste0(DATA_DIR, 'data_raw/uspto/uspto_raw.RDS'))
uspto <- uspto[!(uspto$patent_id %in% incorrect_ids),]
uspto <- uspto[, c("patent_id", "patent_title", "patent_abstract", "patent_type")]
table(uspto$patent_type)
uspto <- left_join(uspto, crops[c('patent_id', 'cpc_group_id', 'fao_crop_common', 'has_A01H134')])

claims <- data.frame(claims[claims$patent_id %in% uspto$patent_id,])

# Check for missing claims

# 00. Set up claims ----
no_claim_atall <- c()
no_claim1 <- c()
missing_some_claims <- c()
for(i in 1:nrow(uspto)){
  all_claims <- claims[claims$patent_id == uspto$patent_id[i],]
  all_claims <- arrange(all_claims, claim_sequence)
  
  ## There seem to be plenty where the last claim is duplicated
  seq_col = which(colnames(all_claims) == "claim_sequence")
  duplicate_row = which(duplicated(all_claims[,-(seq_col)]))
  if(length(duplicate_row) > 0){
    all_claims = all_claims[-duplicate_row,]
  }
  
  claims_in_order = as.numeric(sort(str_pad(all_claims$claim_number, 3, pad = "0")))
  if(F %in% unique(claims_in_order == 1:nrow(all_claims))){
    # These are patents that don't have every claim number
    missing_some_claims <- c(missing_some_claims, uspto$patent_id[i])
  }
  if(nrow(all_claims) > 0){
    
    claims1 <- all_claims[all_claims$claim_sequence == 0,]
    if(nrow(claims1) > 0){
      uspto$claim1_text[i] <- trimws(str_remove_all(claims1$claim_text, '^1\\s\\.|^1\\.'))
      ##Mostly want to look only at the first 7 words
      uspto$first_seven_words[i] <- word(uspto$claim1_text[i], 1, 7)
    } else {
      no_claim1 <- c(no_claim1, uspto$patent_id[i])
      uspto$claim1_text[i] <- NA
      uspto$first_seven_words[i] <- NA
    }
    
    all_claims <- paste(str_remove_all(all_claims$claim_text, '^\\d{1,2}\\.\\s?'), 
                        collapse = ";; ")
    uspto$all_claims[i] <- all_claims
  } else {
    no_claim_atall <- c(no_claim_atall, uspto$patent_id[i])
  }
  
  # 87 do not have claim text, but in many cases they just don't have a claim 0
  uspto$first_seven_words[i] <- ifelse(is.na(uspto$first_seven_words[i]), 
                                       word(uspto$all_claims[i], 1, 7), uspto$first_seven_words[i])
  uspto$claim1_text[i] <- ifelse(is.na(uspto$claim1_text[i]), 
                                 all_claims, uspto$claim1_text[i])
}

no_claim_atall # some 320 PPs, but only using utility patents for next cleaning step
no_claim1 
missing_some_claims 

# 01. Manually add claims based on missing vectors below ----
## Missing all claims ----
# Only one was missing all of the claims 
claim1 = c("5354942", 0, "1. Inbred corn seed designated PHEM9 and having ATCC Accession No. 75642.", NA, 1, 0)
claim2 = c("5354942", 1, "2. A corn plant produced by the seed of claim 1.", NA, 2, 0)
claim3 = c("5354942", 2, "3. A tissue culture of regenerable cells of a plant according to claim 2 wherein the tissue regenerates plants having all of the physiological and morphological characteristics of PHEM9.", NA, 3, 0)
claim4 = c("5354942", 3, "4. A corn plant regenerated from the tissue culture of claim 3.", NA, 4, 0)
claim5 = c("5354942", 4, "5. A tissue culture according to claim 3, the tissue culture initiated from the group consisting of leaves, pollen, embryos, roots, root tips, anthers, silk, flowers, kernels, ears, cobs, husks, stalks, or cells thereof.", NA, 5, 0)
claim6 = c("5354942", 5, "6. A tissue culture according to claim 3, the tissue culture comprising protoplasts.", NA, 6, 0)

claims <- rbind(claims, claim1, claim2, claim3, claim4, claim5, claim6)

## Missing claim 1 ----
# ID, sequence, text, dependent, number, exemplary
add_claim = c("6169230", 0, "1. The inbred corn seed designated 29MIFI2, a sample of said seed having been deposited under ATCC Accession No. 209896.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6169234", 0, "1. Hybrid maize seed designated 36B08, representative seed of said hybrid 36B08 having been deposited under ATCC accession number PTA-1297.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6172280", 0, "1. A method for providing resistance to Agrobacterium vitis which infects a grapevine or grapevine component, said method comprising the steps of:
(a) transforming grape plant cells with a vir gene or an anti-pathogenic fragment thereof which is expressed in said grape plant cells;
(b) regenerating a transgenic grapevine or transgenic grapevine component from said grape plant cells; and
(c) selecting a transgenic grapevine or transgenic grapevine component which expresses said vir gene or said anti-pathogenic fragment thereof, wherein expression of said vir gene or said anti-pathogenic fragment provides resistance to said Agrobacterium vitis, wherein said vir gene or said anti-pathogenic fragment thereof is derived from Agrobacterium vitis or Agrobacterium tumefaciens and is selected from the group consisting of virE2, virD2, virE2 deletion B, virE2 deletion C, and virE2 deletion D.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6172283", 0, "1. A soybean seed designated 61647481, wherein a sample of said seed has been deposited under ATCC Accession No. PTA-2126.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6172284", 0, "1. Inbred corn seed designated ZS02461, some of said seed deposited in the ATCC and carries patent deposit designation PTA-942.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6175062", 0, "1. A soybean seed designated 739860, wherein a sample of said seed has been deposited under ATCC Accession No. PTA-2279.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6175063", 0, "1. Inbred corn seed designated 3DHA9, a sample of said seed having been deposited under accession number PTA-1256.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6175064", 0, "1. An inbred corn seed designated LH200Bt810, wherein a sample of said seed has been deposited under ATCC Accession No. PTA-170.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6177617", 0, "1. A soybean seed designated 89248009206 deposited as ATCC Accession Number 209208.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6177618", 0, "1. A soybean seed designated 943465628996 and having ATCC Accession No. PTA-97.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6180856", 0, "1. Hybrid maize seed designated 38N40, representative seed of said hybrid 38N40 having been deposited under ATCC accession number PTA-1251.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6180857", 0, "1. Hybrid maize seed designated 33P66, representative seed of said hybrid 33P66 having been deposited under ATCC accession number PTA-1522.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6184446", 0, "1. An inbred corn seed designated GSC3, wherein a sample of said seed has been deposited under ATCC Accession No. PTA-2375.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6184447", 0, "1. An inbred corn seed designated GSC1, wherein a sample of said seed has been deposited under ATCC Accession No. PTA-2373.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6184448", 0, "1. Seed of sunflower inbred line designated C9607CM, representative samples having been deposited under ATCC Accession No. PTA-2423.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6188000", 0, "1. Hybrid maize seed designated 34V98, representative seed of said hybrid 34V98 having been deposited under ATCC accession number PTA-1515.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6188001", 0, "1. Seed of maize inbred line designated PH1W0, representative seed of said line having been deposited under ATCC Accession No. PTA-1835.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6188002", 0, "1. Inbred corn seed of the corn plant 01IZB2, a sample of said seed having been deposited under ATCC Accession No. 209836.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6194641", 0, "1. A soybean seed designated 61623474, a sample of said seed deposited under ATCC Accession No. PTA-2510.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6198027", 0, "1. A soybean seed designated 943180610333 and having ATCC Accession No. PTA-876.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6198028", 0, "1. A soybean seed designated 932311329511218, wherein a sample of said seed has been deposited under ATCC Accession No. PTA-2576.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6211438", 0, "1. A monocotyledonous seed from which a plant can be grown, the growth of which plant is resistant to inhibition by a 2-(2-imidazolin-2-yl)pyridine herbicide, or an herbicidal derivative thereof, at levels which normally inhibit the growth of that species of plant by inhibiting the activity of acetohydroxyacid synthase, wherein said resistance is conferred by an altered acetohydroxyacid synthase whose activity is resistant to inhibition by said herbicide or derivative at levels of said herbicide or derivative which normally inhibit the activity of an unaltered acetohydroxyacid synthase, and wherein the plant is of a species in which fertile plants can be regenerated from tissue culture.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6211442", 0, "1. A soybean seed designated 9317709521997, wherein a sample of said seed has been deposited under ATCC Accession No. PTA-2888.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6211444", 0, "1. A Phaseolus vulgaris garden bean seed designated `10417`, wherein a sample of said seed has been deposited under ATCC Accession No. PTA-2774.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6211445", 0, "1. Hybrid maize seed designated 34W67, representative seed of said hybrid 34W67 having been deposited under ATCC accession number PTA-2228.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6211447", 0, "1. Inbred corn seed of the corn plant 22DHQ3, a sample of said seed having been deposited under ATCC Accession No. PTA-2120.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6215046", 0, "1. A soybean seed designated 952057703252, wherein a sample of said seed has been deposited under ATCC Accession No. PTA-2967.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6222101", 0, "1. A canola seed designated 45A51 having been deposited under ATCC Accession No. PTA-2118.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6222102", 0, "1. Hybrid maize seed designated 38K06, representative seed of said hybrid 38K06 having been deposited under ATCC accession number PTA-1252.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6222103", 0, "1. Seed of maize inbred line designated PH45A, representative samples having been deposited under ATCC Accession No. PTA-2122.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6222105", 0, "1. Inbred corn seed of the corn plant 86ISI26, a sample of said seed having been deposited under ATCC Accession No. PTA-1792.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6222106", 0, "1. Inbred corn seed of the corn plant 01IUL6, a sample of said seed having been deposited under ATCC Accession No. PTA-1752.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6225534", 0, "1. A soybean seed designated 9521427112273, wherein a sample of said seed has been deposited under ATCC Accession No. PTA-2968.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6225535", 0, "1. A soybean seed designated 952125710238, wherein a sample of said has been deposited under ATCC Accession No. PTA-2969.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6225538", 0, "1. Inbred corn seed of the corn plant 89AHD11, a sample of said seed having been deposited under ATCC Accession No. PTA-1751.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6229077", 0, "1. Seed of sunflower inbred line designated PHA283, representative samples having been deposited under ATCC Accession No. PTA-2325.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6229078", 0, "1. Seed of sunflower inbred line designated PHA305, representative samples having been deposited under ATCC Accession No. PTA-2326.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6232531", 0, "1. A soybean seed designated 60211960, a sample of said seed deposited under ATCC Accession No. PTA-3039.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6232535", 0, "1. Inbred corn seed of the corn plant 16IUL2, a sample of said seed having been deposited under ATCC Accession No. PTA-1576.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6235978", 0, "1. A soybean seed designated 02322470, a sample of said seed deposited under ATCC Accession No. PTA-3036.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6242670", 0, "1. A soybean seed designated 6163049318, a sample of said seed deposited under ATCC Accession No. PTA-3037.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6242672", 0, "1. Hybrid maize seed designated 36M28, representative seed of said hybrid 36M28 having been deposited under ATCC accession number PTA-1299.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6245971", 0, "1. A soybean seed designated 73764382, a sample of said seed deposited under ATCC Accession No. PTA-3118.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6245972", 0, "1. A soybean seed designated 03422310, a sample of said seed deposited under ATCC Accession No. PTA-3041.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6248940", 0, "1. A synthetic hybrid corn seed designated P67, a representative sample of which has been deposited with the ATCC under Deposit No. PTA-173.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6252147", 0, "1. An inbred corn seed designated LH279, a sample of said seed having been deposited under ATCC Accession No. PTA-1172.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6252148", 0, "1. An inbred corn seed designated LH244, a sample of said seed having been deposited under ATCC Accession No. PTA-1173.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6259000", 0, "1. A soybean seed designated 03622590, a sample of said seed deposited under ATCC Accession No. PTA-3211.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6259001", 0, "1. A soybean seed designated 02222230, a sample of said seed deposited under ATCC Accession No. PTA-3212.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6259004", 0, "1. Seed of maize inbred line designated PH2VE, representative seed of said line having been deposited under ATCC Accession No. PTA-3057.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6262350", 0, "1. A soybean seed designated 02122510, a sample of said seed deposited under ATCC Accession No. PTA-3213.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6262351", 0, "1. A soybean seed designated 708990, a sample of said seed deposited under ATCC Accession No. PTA-3112.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6265642", 0, "1. A soybean seed designated 03422410, a sample of said seed deposited under ATCC Accession No. PTA-3113.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6265643", 0, "1. A soybean seed designated 409620T, a sample of said seed deposited under ATCC Accession No. PTA-3210.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6265644", 0, "1. A soybean seed designated 04622810, a sample of said seed deposited under ATCC Accession No. PTA-3245.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6268551", 0, "1. A soybean seed designated 02222450, a sample of said seed deposited under ATCC Accession No. PTA-3280.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6271446", 0, "1. A soybean seed designated 01022550, a sample of said seed deposited under ATCC Accession No. PTA-3209.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6274794", 0, "1. A soybean seed designated 02322680, a sample of said seed deposited under ATCC Accession No. PTA-3351.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6274796", 0, "1. A process for controlling weeds in the vicinity of a rice plant, said process comprising applying a herbicide to the weeds and to the rice plant, wherein the herbicide normally inhibits acetohydroxyacid synthase, at levels of the herbicide that would normally inhibit the growth of a rice plant, and wherein:
(a) the growth of the rice plant is resistant to inhibition by the herbicide at levels of the herbicide that would normally inhibit the growth of a rice plant; and
(b) the rice plant is a derivative of the plant with ATCC accession number 97523; and
(c) the rice plant has the herbicide resistance characteristics of the plant with ATCC accession number 97523.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6281414", 0, "1. An inbred corn seed designated LH287, a sample of said seed having been deposited under ATCC Accession No. PTA-1174.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6284951", 0, "1. A soybean seed designated 500366, a sample of said seed deposited under ATCC Accession No. PTA-3374.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6284953", 0, "1. Hybrid maize seed designated 32Y52, representative of said hybrid 32Y52 having been deposited under ATCC accession number PTA-1707.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6284954", 0, "1. A hybrid corn line designated P725, for which a representative sample of seeds has been deposited under ATCC Accession No. PTA-2977.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6288307", 0, "1. A canola seed designated 44A89 having been deposited under ATCC Accession No. PTA-3289.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6288310", 0, "1. Hybrid maize seed designated 36D14, representative seed of said hybrid 36D14 having been deposited under ATCC accession number PTA-1725.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6288311", 0, "1. A synthetic hybrid corn line designated P723, for which a representative sample of seeds has been deposited under ATCC Accession No. PTA-2975.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6291746", 0, "1. A diploid seed propagatable Pelargonium peltatum plant whose petals express at least one of the anthocyanidins pelargonidin or paeonidin.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6297432", 0, "1. Hybrid maize see designated 39A26, representative seed of said hybrid 39A26 having been deposited under ATCC accession number PTA-3352.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6297433", 0, "1. Hybrid maize seed designated 35H53, representative seed of said hybrid 35H53 having been deposited under ATCC accession number PTA-3185.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6300546", 0, "1. A pumpkin having a mass and a weight at maturity the weight being less than 492 grams and having a color of 158A or whiter as measured with reference to fan 4 of The Royal Horticultural Society Colour Chart.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6303849", 0, "1. Progeny of Brassica juncea parent lines 'J90-3450' and 'J90-4316,' deposited as ATCC Accession Nos. 203389 and 203390, respectively, wherein the progeny produce oilseed bearing an endogenous oil having an oleic acid content of at least 55% by weight, a linoleic acid content of less than 25% by weight, a linolenic acid content of less than 14% by weight, an erucic acid content of less than 1% by weight, a palmitic acid content of less than 6% by weight, a stearic acid content of less than 2.5% by weight, a total saturated fatty acid content of less than 7.1% by weight and having a total glucosinolate content of less than 30 umoles per gram of oil-free meal and less than 3 umoles of allyl glucosinolate per gram of oil-free meal, wherein the oil is genetically derived from the parent lines.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6303850", 0, "1. Inbred corn seed of the corn plant 09DSS1, a sample of said seed having been deposited under ATCC Accession No. 203921.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6307131", 0, "1. A soybean seed designated 93B66, representative seed of said soybean variety 93B66 having been deposited under ATCC Accession No. PTA-3539.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6307132", 0, "1. Hybrid maize seed designated 34T38, representative seed of said hybrid 34T38 having been deposited under ATCC accession number PTA-1.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6310274", 0, "1. Seed of maize inbred line designated PH36E, representative seed of said line having been deposited under ATCC Accession No. PTA-3503.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6313380", 0, "1. A soybean seed designated 9431836328643, a sample of said seed deposited under ATCC Accession No. PTA-3597.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6316704", 0, "1. Seed of maize inbred line designated PH5D6, representative seed of claim line having been deposited under ATCC Accession No. PTA-3502.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6320105", 0, "1. A soybean seed designated 90A07, representative seed of said soybean variety 90A07 having been deposited under ATCC Accession No. PTA-3578.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6320106", 0, "1. Seed of maize synthetic population designated PH9K0, representative samples having been deposited under ATCC Accession No. PTA-3443.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6323399", 0, "1. A soybean seed designated 92B37, representative seed of said soybean variety 92B37 having been deposited under ATCC Accession No. PTA-3536.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6323400", 0, "1. A soybean seed designated 97B62, representative seed of said soybean variety 97B62 having been deposited under ATCC Accession No. PTA-3538.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6323401", 0, "1. A soybean seed designated 93B08, representative seed of said soybean variety 93B08 having been deposited under ATCC Accession No. PTA-3535.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6323402", 0, "1. A soybean seed designated 93B46, representative seed of said soybean variety 93B46 having been deposited under ATCC Accession No. PTA-3534.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6323403", 0, "1. Inbred corn seed of the corn plant GF6150, a sample of said seed having been deposited under ATCC Accession No. PTA-1995.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6329577", 0, "1. A soybean seed designated 51367771, a sample of said seed deposited under ATCC Accession No. PTA-3756.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6329578", 0, "1. Inbred corn seed designated ZS02433, seed of that has been deposited in the ATCC and carries deposit PTA-941.", NA, 1, 0)
claims <- rbind(claims, add_claim)
add_claim = c("6333452", 0, "1. Hybrid maize seed designated 31G98, representative seed of said hybrid 31G98 having been deposited under ATCC accession number PTA-3658.", NA, 1, 0)
claims <- rbind(claims, add_claim)

# 2. Run again and keep iterating until clean ----
no_claim_atall <- c()
no_claim1 <- c()
missing_some_claims <- c()
for(i in 1:nrow(uspto)){
  all_claims <- claims[claims$patent_id == uspto$patent_id[i],]
  all_claims <- arrange(all_claims, claim_sequence)
  
  ## There seem to be plenty where the last claim is duplicated
  seq_col = which(colnames(all_claims) == "claim_sequence")
  duplicate_row = which(duplicated(all_claims[,-(seq_col)]))
  if(length(duplicate_row) > 0){
   all_claims = all_claims[-duplicate_row,]
  }
  
  claims_in_order = as.numeric(sort(str_pad(all_claims$claim_number, 3, pad = "0")))
  if(F %in% unique(claims_in_order == 1:nrow(all_claims))){
    # These are patents that don't have every claim number
    missing_some_claims <- c(missing_some_claims, uspto$patent_id[i])
  }
  if(nrow(all_claims) > 0){
    
    claims1 <- all_claims[all_claims$claim_sequence == 0,]
    if(nrow(claims1) > 0){
      uspto$claim1_text[i] <- trimws(str_remove_all(claims1$claim_text, '^1\\s\\.|^1\\.'))
      ##Mostly want to look only at the first 7 words
      uspto$first_seven_words[i] <- word(uspto$claim1_text[i], 1, 7)
    } else {
      no_claim1 <- c(no_claim1, uspto$patent_id[i])
      uspto$claim1_text[i] <- NA
      uspto$first_seven_words[i] <- NA
    }
    
    all_claims <- paste(str_remove_all(all_claims$claim_text, '^\\d{1,2}\\.\\s?'), 
                        collapse = ";; ")
    uspto$all_claims[i] <- all_claims
  } else {
    no_claim_atall <- c(no_claim_atall, uspto$patent_id[i])
  }
  
  # 87 do not have claim text, but in many cases they just don't have a claim 0
  uspto$first_seven_words[i] <- ifelse(is.na(uspto$first_seven_words[i]), 
                                       word(uspto$all_claims[i], 1, 7), uspto$first_seven_words[i])
  uspto$claim1_text[i] <- ifelse(is.na(uspto$claim1_text[i]), 
                                 all_claims, uspto$claim1_text[i])
}

no_claim_atall
no_claim1 
missing_some_claims 

## Do some checks  ----
missing_some_claims[!str_detect(missing_some_claims, '^PP')]

all_claims <- claims[claims$patent_id == 6169190,]
as.numeric(sort(str_pad(all_claims$claim_number, 3, pad = "0")))


saveRDS(uspto, paste0(DATA_DIR, 'data_clean/uspto/uspto_claims_clean.RDS'))
