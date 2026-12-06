library(stringr)
source('00_config.R')
source('uspto/02_patentview-API/02_clean/00_incorrect-ids.R')
classes <- readRDS(paste0(DATA_DIR, 'data_clean/uspto/uspto_cpc_groups_clean.RDS'))
uspto <- readRDS(paste0(DATA_DIR, 'data_raw/uspto/uspto_raw.RDS'))
uspto <- uspto[uspto$patent_type == "utility",] # This prints it down to UPs
uspto <- uspto[!(uspto$patent_id %in% incorrect_ids),]

# 0. Later down the line, making networks, I manually find this mistake:
# 9763416 should be corn, not soy
uspto$cpc_current[uspto$patent_id == 9763416][[1]][1,] <-
  c('https://search.patentsview.org/api/v1/cpc_group/A01H6:4684/',
    'A01H6/4684')

# 1. Clean up nested classes: decision tree ----
## A01H5 first ----
## Because these don't link to crop types, need to do it manually
h5_only <- which(str_detect(uspto$cpc_current, "A01H5") & !str_detect(uspto$cpc_current, "A01H6"))
# Looking at these suggest that A01H5 is worth exploring and tells me which plants to extract from titles
sort(unique(uspto$patent_title[h5_only]))

# Pseudomonas aeruginosa is a bacterium
a01h5_crops <- tolower(c("alfalfa", "artichoke",
                 "barley", "Barely",
                  "Brassica", "Broccoli", "cabbage",
                 "carrot", 
                 "cannabis", "canola", "capsicum", "coriander", "corn", 
                 "cotton", "cucumber", "cucurbita", "Cucumis melo",
                 "field bean", "flax", "green bean", "grain",
                 "lettuce", "lucerne",
                 "maize", "\\bmelon", "mint", "millet", 
                 "Nicotiana",
                 "onion", "oregano",  "pea\\b", "peanut", "pepper",
                 "potato",
                 "radish",   "rapeseed","rice", "rucola", 
                 "sesame",  "sorghum", "soybean",  
                 "spinach", 
                 "tomato", "tobacco", "triticale", 
                 "wheat", "stevia", "watermelon",
                 # Manual later
                 "avocado",
                 "banana", "cacao",
                 "ginseng", "kiwi", "papaya",
                 "rubber"))
a01h5_ornamental <- tolower(c("Aechmea fasciata", "Agrostis palustris",
                         "Big bend bluebonnet", 
                         "Calibrachoa",
                         "catharanthus","chlorella", # algae
                          "Gerbera jamesonii",
                         "Ginkgo biloba",  "Guzmania",
                         "\\bGrass cultivar", # This is Zoysia grass but only says so in abstract; will change later
                         "lavender", 
                         "Lobularia", "Lobelia", "Lepidium", 
                         "marigold", "marigold - tagetes erecta",
                         "momordica", 
                          "paspalum",
                         "pentas", "petunia",  "poinsettia", 
                         "Pseudomonas aeruginosa", #bacteria, so not ornamental, but...
                         "ryegrass",
                         "Sinapis alba",  "sunflower", "switchgrass",
                         "Tagetes erecta", "Tall fescue", "Tillandsia",
                         "turfgrass", "Vriesea", "zoysiagrass",
                         # manual later
                         "buglossoides", "borage", "cleome", "docks and sorrels",
                         "Kadsura coccinea", "Monolena", "Populus deltoides", 
                         "rumex", "sorrel", "Scabiosa atropurpurea", "Scaevola",
                         "Spathiphyllum", "Syngonanthus", "violaceae"))
a01h5_combo <- c(a01h5_crops, a01h5_ornamental)

## Now reduce nestedness for common combinations ----
uspto$cpc_a01h56 <- uspto$cpc_current
for(i in 1:nrow(uspto)){
  # Isolate the data frame of cpc codes
  cpcdf_start <- uspto[['cpc_current']][[i]]
  if(is.null(nrow(cpcdf_start))) { next }
  # If there are any codes that are not A01H6, remove
  has_A01H134 <- str_detect(paste( cpcdf_start$cpc_group_id, collapse = " "), 'A01H1|A01H3|A01H4')
  uspto$has_A01H134[i] <- has_A01H134
  cpcdf <-  cpcdf_start[(which(str_detect( cpcdf_start$cpc_group_id, 'A01H6'))),]
  if(nrow(cpcdf) == 0){
    # Only take A01H5 if there is no A01H6
    cpcdf <-  cpcdf_start[(which(str_detect( cpcdf_start$cpc_group_id, 'A01H5'))),]
  }
  uspto[['cpc_a01h56']][[i]] <- cpcdf
  # First look at A01H5a
  if(TRUE %in% str_detect(uspto[['cpc_a01h56']][[i]]$cpc_group_id, "A01H5")){
    for(j in 1:length(a01h5_combo)){
      # If the A01H5 crops are found in the titles, paste that onto their A01H5 class
      uspto[['cpc_a01h56']][[i]]$cpc_group_id <- ifelse(str_detect(tolower(uspto$patent_title[i]), a01h5_combo[j]),
                        paste(uspto[['cpc_a01h56']][[i]]$cpc_group_id, a01h5_combo[j], sep = " - "), uspto[['cpc_a01h56']][[i]]$cpc_group_id)          
    }
  }
  # Now the nestedness, manually selecting the more specific
  if(nrow(uspto[['cpc_a01h56']][[i]]) == 3){
    ## These are those with many nested plant types, to choose from
    # Calibrocha (821) over 82 (Generic Solanaceous) and 824 (Petunia)
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/821', 'A01H6/82', 'A01H6/824')))){
      cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/821', ]
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
  }else if(nrow(uspto[['cpc_a01h56']][[i]]) == 2){
    # Alfalfa (544) over alfalfa group (54) 
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/54', 'A01H6/544')))){
      cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/544', ]
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Safflower (1416) or sunflower (1464) or Artichoke (1432) or Stevia (1488) or marigold (1496) over their group (14)
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/14', 'A01H6/1416'))) |
       identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/14', 'A01H6/1464'))) |
       identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/14', 'A01H6/1432'))) |
       identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/14', 'A01H6/1496'))) |
       identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/14', 'A01H6/1488')))){
      cpcdf <- cpcdf[cpcdf$cpc_group_id != 'A01H6/14', ]
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Soybean (542) over their group generic (00), soybean alfalfa peanut group (54) or canola broccoli and rucola group (20) or ryegrass rice wheat maize group (46)
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/00', 'A01H6/542'))) |
       identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/54', 'A01H6/542'))) |
       identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/20', 'A01H6/542'))) |
       identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/46', 'A01H6/542')))){
      cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/542', ]
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Maize (4684) over their group generic (00), soybean alfalfa peanut group (54) or canola broccoli and rucola group (20) or ryegrass rice wheat maize group (46)
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/00', 'A01H6/4684'))) |
       identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/54', 'A01H6/4684'))) |
       identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/20', 'A01H6/4684'))) |
       identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/46', 'A01H6/4684')))){
      cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/4684', ]
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Between soy (542) and maize (4684) - decide based on title
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/542', 'A01H6/4684')))){
      title <- uspto[['patent_title']][[i]]
      if(str_detect(title, '[Ss]oy\\s?bean')){
        cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/542', ]
      } else if(str_detect(title, '[Mm]aize|[Cc]orn')){
        cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/4684', ]
      }
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Between soy (542) and wheat (4678) - decide based on title
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/542', 'A01H6/4678')))){
      title <- uspto[['patent_title']][[i]]
      if(str_detect(title, '[Ss]oy\\s?bean')){
        cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/542', ]
      } else if(str_detect(title, '[Ww]heat')){
        cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/4678', ]
      }
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Between soy (542) and cotton (604) - decide based on title 
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/542', 'A01H6/604')))){
      title <- uspto[['patent_title']][[i]]
      if(str_detect(title, '[Ss]oy\\s?bean')){
        cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/542', ]
      } else if(str_detect(title, '[Cc]otton')){
        cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/604', ]
      }
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Between soy (542) and Bean (545) - decide based on title 
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/542', 'A01H6/545')))){
      title <- uspto[['patent_title']][[i]]
      if(str_detect(title, '[Ss]oy\\s?bean')){
        cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/542', ]
      } else if(str_detect(title, '[Bb]ean')){
        cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/545', ]
      }
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Between maize (4684) and wheat (4678) - decide based on title 
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/4684', 'A01H6/4678')))){
      title <- uspto[['patent_title']][[i]]
      if(str_detect(title, '[Mm]aize|[Cc]orn')){
        cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/4684', ]
      } else if(str_detect(title, '[Ww]heat')){
        cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/4678', ]
      }
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Between brassica rapa (204) and brassica napus (202) - decide based on title 
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/204', 'A01H6/202')))){
      title <- uspto[['patent_title']][[i]]
      if(str_detect(title, '[Cc]anola')){
        cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/202', ]
      } 
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Pepper (822) over wider group (82)
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/822', 'A01H6/82')))){
      cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/822', ]
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Bean (545) over wider group (54)
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/545', 'A01H6/54')))){
      cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/545', ]
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Two begonias (18) and (185) - choose 18
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/18', 'A01H6/185')))){
      cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/18', ]
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Two petunias (821) and (824) - choose 821
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/821', 'A01H6/824')))){
      cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/821', ]
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Two geraniums (42) and (425) - choose 425
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/425', 'A01H6/42')))){
      cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/425', ]
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
    # Generic (00) and rice (4636) - choose rice
    if(identical(sort(cpcdf$cpc_group_id), sort(c('A01H6/00', 'A01H6/4636')))){
      cpcdf <- cpcdf[cpcdf$cpc_group_id == 'A01H6/4636', ]
      uspto[['cpc_a01h56']][[i]] <- cpcdf
    }
  }
}

# So now I will unnest and see how many of these still have duplicates
cpc <- tidyr::unnest(uspto, cpc_a01h56, keep_empty = T)
cpc <- cpc[,-c(which(colnames(cpc) == 'cpc_group'))]
cpc <- unique(cpc)

# Change so that grass cultivar == 'zoysia grass'
cpc$cpc_group_id[cpc$cpc_group_id == "A01H5/12 - \\bgrass cultivar"] <- "A01H5/12 - zoysiagrass"

# 2. Manual cleaning ----
## Unnest multiples ----
## Now I will go through the ones that still have multiple A01H6 classes
has_many_cpc <- unique(cpc$patent_id[which(duplicated(cpc$patent_id))])
length(has_many_cpc) # currently 97, want this to be zero, no duplicates

# Ran to show the manual decisions that need made
for(i in 1:length(has_many_cpc)){
  mult_classes <- classes$crop[classes$cpc_group_id %in% cpc$cpc_group_id[cpc$patent_id == has_many_cpc[i]]]
  mult_codes <- cpc$cpc_group_id[cpc$patent_id == has_many_cpc[i]]
  print(paste("ID", has_many_cpc[i],
              "is classified as", paste(mult_classes, collapse = " AND "), 
              "which are", paste(mult_codes, collapse = " AND "),
              "and has the following title:",
              uspto$patent_title[uspto$patent_id == has_many_cpc[i]]))
}

# Manually choose the one we DONT want, going with what is closer to description
# Cruciferous plant
cpc <- cpc[!(cpc$patent_id == "5710364" & cpc$cpc_group_id %in% c("A01H6/202", 
                                                                  "A01H6/203", "A01H6/206")),]
# Canola and generic, drop generic A01H6/20, keep 202
cpc <- cpc[!(cpc$patent_id == "10563218" & cpc$cpc_group_id %in% c("A01H6/20")),]
# For onion, Allium cepa [onion] is is 045
cpc <- cpc[!(cpc$patent_id == "7671255" & cpc$cpc_group_id %in% c("A01H6/56","A01H6/04")),]
cpc <- cpc[!(cpc$patent_id == "9320213" & cpc$cpc_group_id %in% c("A01H6/56","A01H6/04")),]
# 344 is melon
cpc <- cpc[!(cpc$patent_id == "9433163" & cpc$cpc_group_id %in% c("A01H6/7499")),]
# Both are pointsettia, going with A01H6/38
cpc <- cpc[!(cpc$patent_id == "9462766" & cpc$cpc_group_id %in% c("A01H6/385")),]
# Leek is either onion generic or allium cepa (045), make generic (04)
cpc <- cpc[!(cpc$patent_id == "10206354" & cpc$cpc_group_id %in% c("A01H6/045")),]
cpc <- cpc[!(cpc$patent_id == "10219465" & cpc$cpc_group_id %in% c("A01H6/045")),]
# This bean goes three ways, want bean (545) not soy (542) or soybean, alfalfa or peanut (54)
cpc <- cpc[!(cpc$patent_id == "10334813" & cpc$cpc_group_id %in% c("A01H6/542", "A01H6/54")),]
# Lemons or limes (78) and cit. lanatus [watermelon] (342)
cpc <- cpc[!(cpc$patent_id == "10517249" & cpc$cpc_group_id %in% c("A01H6/78")),]
# Petunia, cali, pepper, choosing cali 821 -- only 2, keep 824, 821 is not option
cpc <- cpc[!(cpc$patent_id == "10624308" & cpc$cpc_group_id %in% c("A01H6/82")),]
# Cucumber 346 keep, rid of 344
cpc <- cpc[!(cpc$patent_id == "10709089" & cpc$cpc_group_id %in% c("A01H6/344")),]
# Ryegrass (463) not group (46)
cpc <- cpc[!(cpc$patent_id == "10721879" & cpc$cpc_group_id %in% c("A01H6/46")),]
# Keep rucola (205) not wider group (20)
cpc <- cpc[!(cpc$patent_id == "10765079" & cpc$cpc_group_id %in% c("A01H6/20")),]
# This one is fescue but takes from ryegrass
cpc <- cpc[!(cpc$patent_id == "10813323" & cpc$cpc_group_id %in% c("A01H6/463")),]
# This is kalanchoe, keep specific (324)
cpc <- cpc[!(cpc$patent_id == "10815466" & cpc$cpc_group_id %in% c("A01H6/32")),]
# Impatiens specific 165, not generic 16
cpc <- cpc[!(cpc$patent_id == "10856486" & cpc$cpc_group_id %in% c("A01H6/16")),]
# Maize versus rice, rice (4636)
cpc <- cpc[!(cpc$patent_id == "11006600" & cpc$cpc_group_id %in% c("A01H6/4684")),]
# Maize versus papsalum, maize (4684)
cpc <- cpc[!(cpc$patent_id == "11937565" & cpc$cpc_group_id %in% c("A01H6/4648")),]
# Millet versus papsalum, millet (4654)
cpc <- cpc[!(cpc$patent_id == "12016285" & cpc$cpc_group_id %in% c("A01H6/4642")),]
# It is for generic solanacae (82), drop eggplat (825)
cpc <- cpc[!(cpc$patent_id == "12052971" & cpc$cpc_group_id %in% c("A01H6/825")),]
# Cotton (604) or cotton or hibiscus (60), choose 604 when cotton
cpc <- cpc[!(cpc$patent_id == "11032984" & cpc$cpc_group_id %in% c("A01H6/60")),]
# Rice (4636) not its wider group (46)
cpc <- cpc[!(cpc$patent_id == "11039587" & cpc$cpc_group_id %in% c("A01H6/46")),]
# Rucola (205) not its wider group (14)
cpc <- cpc[!(cpc$patent_id == "12137652" & cpc$cpc_group_id %in% c("A01H6/14")),]
# Probably a method, because several different flowers, but for now going simple
cpc <- cpc[!(cpc$patent_id == "11072796" & cpc$cpc_group_id %in% c("A01H6/1448","A01H6/324")),]
# Watermelon
cpc <- cpc[!(cpc$patent_id == "11072800" & cpc$cpc_group_id %in% c("A01H6/324")),]
# Melon 344 not 34
cpc <- cpc[!(cpc$patent_id == "11089749" & cpc$cpc_group_id %in% c("A01H6/34")),]
# Keeping it vague with brassicas
cpc <- cpc[!(cpc$patent_id == "11229174" & cpc$cpc_group_id %in% c("A01H6/202")),]
# Echinacae not 14
cpc <- cpc[!(cpc$patent_id == "11297788" & cpc$cpc_group_id %in% c("A01H6/14")),]
# picking a flower
cpc <- cpc[!(cpc$patent_id == "11299742" & cpc$cpc_group_id %in% c("A01H6/305", "A01H6/749")),]
# Hyrbid cerals
cpc <- cpc[!(cpc$patent_id == "11312967" & cpc$cpc_group_id %in% c("A01H6/4624", "A01H6/4672")),]
# Choose soy
cpc <- cpc[!(cpc$patent_id == "11330777" & cpc$cpc_group_id %in% c("A01H6/088")),]
# Hybrid cereals
cpc <- cpc[!(cpc$patent_id == "11365420" & cpc$cpc_group_id %in% c("A01H6/4678")),]
# Cucumber sativas
cpc <- cpc[!(cpc$patent_id == "11412677" & cpc$cpc_group_id %in% c("A01H6/344")),]
# African violet
#cpc <- cpc[!(cpc$patent_id == "11553657" & cpc$cpc_group_id %in% c("A01H6/084")),]
# Maise not papsalum
cpc <- cpc[!(cpc$patent_id == "11712009" & cpc$cpc_group_id == "A01H6/4648"),]
# Brassica generally
cpc <- cpc[!(cpc$patent_id == "11713466" & cpc$cpc_group_id %in% c("A01H6/202")),]
# Wheat
cpc <- cpc[!(cpc$patent_id == "11739343" & cpc$cpc_group_id %in% c("A01H6/4624")),]
# less generic
cpc <- cpc[!(cpc$patent_id == "11758863" & cpc$cpc_group_id == "A01H6/00"),]
# Melon not watermelon
cpc <- cpc[!(cpc$patent_id == "11793140" & cpc$cpc_group_id == "A01H6/342"),]
# Ryegrass, not generic
cpc <- cpc[!(cpc$patent_id == "11800837" & cpc$cpc_group_id == "A01H6/46"),]
# ""
cpc <- cpc[!(cpc$patent_id == "11812702" & cpc$cpc_group_id == "A01H6/46"),]
# Tomato, not generic
cpc <- cpc[!(cpc$patent_id == "11814639" & cpc$cpc_group_id == "A01H6/82"),]
# "
cpc <- cpc[!(cpc$patent_id == "11839195" & cpc$cpc_group_id == "A01H6/82"),]
# "
cpc <- cpc[!(cpc$patent_id == "12157895" & cpc$cpc_group_id == "A01H6/82"),]
# Restorer plant, hybrid cereals, keep generic
cpc <- cpc[!(cpc$patent_id == "11840693" & cpc$cpc_group_id %in% c("A01H6/4624", "A01H6/4672")),] # this could be barley or wheat
# Probably a method, because several different flowers, but for now going simple
cpc <- cpc[!(cpc$patent_id == "11845941" & cpc$cpc_group_id %in% c("A01H6/324", "A01H6/1448")),] # Wheat
cpc <- cpc[!(cpc$patent_id == "11849686" & cpc$cpc_group_id %in% c("A01H6/1464", "A01H6/202",  "A01H6/4624", "A01H6/4636",  "A01H6/4684", "A01H6/542")),]


has_many_cpc <- unique(cpc$patent_id[which(duplicated(cpc$patent_id))])
length(has_many_cpc) # want this to be zero, no duplicates, but this goes to 50 now without reducing methods
# These are all A01H6s
sort(cpc$cpc_group_id[cpc$patent_id %in% has_many_cpc]) 

# These are now likely methods left, so I will tag as multiple
cpc$cpc_group_id[cpc$patent_id %in% has_many_cpc] <- 'multiple with no determination'
cpc <- unique(cpc)
has_many_cpc <- unique(cpc$patent_id[which(duplicated(cpc$patent_id))])
length(has_many_cpc) # want this to be zero, no duplicates

# So now we don't have any more duplicate CPCs, but we do have generics and we have A01H5s that don't have crop names.

## Generic ----
## 36 that are generic for A01H6
length(unique(cpc$patent_id[cpc$cpc_group_id == "A01H6/00"]))
sort(cpc$patent_title[cpc$cpc_group_id == "A01H5/00"])

### First add only those that have an actual cpcp group id ----
## Guzmania
cpc$cpc_group_id[str_detect(cpc$patent_title, '[Gg]uzmania') &
                   cpc$cpc_group_id == "A01H6/00"] <- "A01H6/225"
## Adonis palaestina
cpc$cpc_group_id[str_detect(cpc$patent_title, '[Aa]donis palaestina') &
                   cpc$cpc_group_id == "A01H6/00"] <- "A01H6/72"

## Zoysia
cpc$cpc_group_id[str_detect(cpc$patent_title, 'genetically modified grass having infertileness') &
                   cpc$cpc_group_id == "A01H6/00"] <- "A01H6/469"

## Most of them do not have existing classes though, so I add after I join with classes, next
cpc <- dplyr::left_join(cpc, classes)

cpc_store <- cpc

## Again, check
length(unique(cpc$patent_id[cpc$cpc_group_id == "A01H6/00"]))
sort(cpc$patent_title[cpc$cpc_group_id == "A01H6/00"])

### Then Manually clean the patents where there are just generic ----

## Avocado
cpc$plant_family[str_detect(cpc$patent_title, 'avocado') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Persea"
cpc$crop_desc[str_detect(cpc$patent_title, 'avocado') &
                cpc$cpc_group_id == "A01H6/00"] <- "manual - avocado"
cpc$crop[str_detect(cpc$patent_title, 'avocado') &
           cpc$cpc_group_id == "A01H6/00"] <- "Avocado"
cpc$ornamental[str_detect(cpc$patent_title, 'avocado') &
                 cpc$cpc_group_id == "A01H6/00"] <- F
cpc$cpc_group_id[str_detect(cpc$patent_title, 'avocado') &
                   cpc$cpc_group_id == "A01H6/00"] <- 'manual - avocado'

## Banana
cpc$plant_family[str_detect(cpc$patent_title, 'banana plants') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Musa"
cpc$crop_desc[str_detect(cpc$patent_title, 'banana plants') &
                cpc$cpc_group_id == "A01H6/00"] <- "manual - banana"
cpc$crop[str_detect(cpc$patent_title, 'banana plants') &
           cpc$cpc_group_id == "A01H6/00"] <- "Banana"
cpc$ornamental[str_detect(cpc$patent_title, 'banana plants') &
                 cpc$cpc_group_id == "A01H6/00"] <- F
cpc$cpc_group_id[str_detect(cpc$patent_title, 'banana plants') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - banana"

## Borage
cpc$plant_family[str_detect(cpc$patent_title, 'Buglossoides') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Boraginaceae"
cpc$crop_desc[str_detect(cpc$patent_title, 'Buglossoides') &
                       cpc$cpc_group_id == "A01H6/00"] <- "manual - borage"
cpc$crop[str_detect(cpc$patent_title, 'Buglossoides') &
           cpc$cpc_group_id == "A01H6/00"] <- "Borage"
cpc$ornamental[str_detect(cpc$patent_title, 'Buglossoides') &
                 cpc$cpc_group_id == "A01H6/00"] <- T
cpc$cpc_group_id[str_detect(cpc$patent_title, 'Buglossoides') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - borage"


## Cacao
cpc$plant_family[str_detect(cpc$patent_title, '[Cc]acao') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Theobroma"
cpc$crop_desc[str_detect(cpc$patent_title, '[Cc]acao') &
                cpc$cpc_group_id == "A01H6/00"] <- "manual - cacao"
cpc$crop[str_detect(cpc$patent_title, '[Cc]acao') &
           cpc$cpc_group_id == "A01H6/00"] <- "Cacao"
cpc$ornamental[str_detect(cpc$patent_title, '[Cc]acao') &
                 cpc$cpc_group_id == "A01H6/00"] <- F
cpc$cpc_group_id[str_detect(cpc$patent_title, '[Cc]acao') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - cacao"

## Cleome
cpc$plant_family[str_detect(cpc$patent_title, '[Cc]leome') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Cleomaceae"
cpc$crop_desc[str_detect(cpc$patent_title, '[Cc]leome') &
                       cpc$cpc_group_id == "A01H6/00"] <- "manual - spider plants"
cpc$crop[str_detect(cpc$patent_title, '[Cc]leome') &
           cpc$cpc_group_id == "A01H6/00"] <- "Spider plants"
cpc$ornamental[str_detect(cpc$patent_title, '[Cc]leome') &
                 cpc$cpc_group_id == "A01H6/00"] <- T
cpc$cpc_group_id[str_detect(cpc$patent_title, '[Cc]leome') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - spider plants"

## Ginseng
cpc$plant_family[str_detect(cpc$patent_title, 'ginseng') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Panax"
cpc$crop_desc[str_detect(cpc$patent_title, 'ginseng') &
                cpc$cpc_group_id == "A01H6/00"] <- "manual - ginseng"
cpc$crop[str_detect(cpc$patent_title, 'ginseng') &
           cpc$cpc_group_id == "A01H6/00"] <- "Ginseng"
cpc$ornamental[str_detect(cpc$patent_title, 'ginseng') &
                 cpc$cpc_group_id == "A01H6/00"] <- F
cpc$cpc_group_id[str_detect(cpc$patent_title, 'ginseng') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - ginseng"

## Guzmania
#cpc$plant_family[str_detect(cpc$patent_title, 'Guzmania') &
#                   cpc$cpc_group_id == "A01H6/00"] <- "Guzmania"
#cpc$crop_desc[str_detect(cpc$patent_title, 'Guzmania') &
#                cpc$cpc_group_id == "A01H6/00"] <- "manual - guzmania"
#cpc$crop[str_detect(cpc$patent_title, 'Guzmania') &
#           cpc$cpc_group_id == "A01H6/00"] <- "Guzmania"
#cpc$ornamental[str_detect(cpc$patent_title, 'Guzmania') &
#                 cpc$cpc_group_id == "A01H6/00"] <- T

## Kadsura coccinea
cpc$plant_family[str_detect(cpc$patent_title, 'Kadsura coccinea') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Kadsura"
cpc$crop_desc[str_detect(cpc$patent_title, 'Kadsura coccinea') &
                cpc$cpc_group_id == "A01H6/00"] <- "manual - kadsura coccinea"
cpc$crop[str_detect(cpc$patent_title, 'Kadsura coccinea') &
           cpc$cpc_group_id == "A01H6/00"] <- "Kadsura coccinea"
cpc$ornamental[str_detect(cpc$patent_title, 'Kadsura coccinea') &
                 cpc$cpc_group_id == "A01H6/00"] <- T
cpc$cpc_group_id[str_detect(cpc$patent_title, 'Kadsura coccinea') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - kadsura coccinea"

## Kiwi
cpc$plant_family[str_detect(cpc$patent_title, 'Kiwifruit') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Actinidiaceae"
cpc$crop_desc[str_detect(cpc$patent_title, 'Kiwifruit') &
                       cpc$cpc_group_id == "A01H6/00"] <- "manual - kiwi"
cpc$crop[str_detect(cpc$patent_title, 'Kiwifruit') &
           cpc$cpc_group_id == "A01H6/00"] <- "Kiwi"
cpc$ornamental[str_detect(cpc$patent_title, 'Kiwifruit') &
                 cpc$cpc_group_id == "A01H6/00"] <- F
cpc$cpc_group_id[str_detect(cpc$patent_title, 'Kiwifruit') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - kiwi"

## Menolena
cpc$plant_family[str_detect(cpc$patent_title, 'Monolena') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Melastomataceae"
cpc$crop_desc[str_detect(cpc$patent_title, 'Monolena') &
                       cpc$cpc_group_id == "A01H6/00"] <- "manual - monolena"
cpc$crop[str_detect(cpc$patent_title, 'Monolena') &
           cpc$cpc_group_id == "A01H6/00"] <- "Monolena"
cpc$ornamental[str_detect(cpc$patent_title, 'Monolena') &
                 cpc$cpc_group_id == "A01H6/00"] <- T
cpc$cpc_group_id[str_detect(cpc$patent_title, 'Monolena') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - monolena"
## Papaya
cpc$plant_family[str_detect(cpc$patent_title, 'Papaya') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Caricaceae"
cpc$crop_desc[str_detect(cpc$patent_title, 'Papaya') &
                       cpc$cpc_group_id == "A01H6/00"] <- "manual - papaya"
cpc$crop[str_detect(cpc$patent_title, 'Papaya') &
           cpc$cpc_group_id == "A01H6/00"] <- "Papaya"
cpc$ornamental[str_detect(cpc$patent_title, 'Papaya') &
                 cpc$cpc_group_id == "A01H6/00"] <- F
cpc$cpc_group_id[str_detect(cpc$patent_title, 'Papaya') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - papaya"

## Eastern cottonwood
cpc$plant_family[str_detect(cpc$patent_title, 'Populus deltoides') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Populus"
cpc$crop_desc[str_detect(cpc$patent_title, 'Populus deltoides') &
                cpc$cpc_group_id == "A01H6/00"] <- "manual - cottonwood"
cpc$crop[str_detect(cpc$patent_title, 'Populus deltoides') &
           cpc$cpc_group_id == "A01H6/00"] <- "Eastern cottonwood"
cpc$ornamental[str_detect(cpc$patent_title, 'Populus deltoides') &
                 cpc$cpc_group_id == "A01H6/00"] <- T
cpc$cpc_group_id[str_detect(cpc$patent_title, 'Populus deltoides') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - cottonwood"

## Rubber (Hevea brasiliensis)
cpc$plant_family[str_detect(cpc$patent_title, '\\brubber') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Hevea"
cpc$crop_desc[str_detect(cpc$patent_title, '\\brubber') &
                cpc$cpc_group_id == "A01H6/00"] <- "manual - rubber"
cpc$crop[str_detect(cpc$patent_title, '\\brubber') &
           cpc$cpc_group_id == "A01H6/00"] <- "Rubber"
cpc$ornamental[str_detect(cpc$patent_title, '\\brubber') &
                 cpc$cpc_group_id == "A01H6/00"] <- F # Considering this a non-food crop
cpc$cpc_group_id[str_detect(cpc$patent_title, '\\brubber') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - rubber"

## Rumex and sorrel
cpc$plant_family[str_detect(cpc$patent_title, 'Rumex|[Ss]orrel') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Polygonaceae"
cpc$crop_desc[str_detect(cpc$patent_title, 'Rumex|[Ss]orrel') &
                       cpc$cpc_group_id == "A01H6/00"] <- "manual - docks and sorrels"
cpc$crop[str_detect(cpc$patent_title, 'Rumex|[Ss]orrel') &
           cpc$cpc_group_id == "A01H6/00"] <- "Docks and sorrels"
cpc$ornamental[str_detect(cpc$patent_title, 'Rumex|[Ss]orrel') &
                 cpc$cpc_group_id == "A01H6/00"] <- T
cpc$cpc_group_id[str_detect(cpc$patent_title, 'Rumex|[Ss]orrel') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - docks and sorrels"

## Scabiosa
cpc$plant_family[str_detect(cpc$patent_title, 'Scabiosa atropurpurea') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Scabiosa"
cpc$crop_desc[str_detect(cpc$patent_title, 'Scabiosa atropurpurea') &
                cpc$cpc_group_id == "A01H6/00"] <- "manual - pincushion flower"
cpc$crop[str_detect(cpc$patent_title, 'Scabiosa atropurpurea') &
           cpc$cpc_group_id == "A01H6/00"] <- "Pincushion flower"
cpc$ornamental[str_detect(cpc$patent_title, 'Scabiosa atropurpurea') &
                 cpc$cpc_group_id == "A01H6/00"] <- T
cpc$cpc_group_id[str_detect(cpc$patent_title, 'Scabiosa atropurpurea') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - pincushion flower"

## Scaevola
cpc$plant_family[str_detect(cpc$patent_title, 'Scaevola') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Goodeniaceae"
cpc$crop_desc[str_detect(cpc$patent_title, 'Scaevola') &
                       cpc$cpc_group_id == "A01H6/00"] <- "manual - scaevolas"
cpc$crop[str_detect(cpc$patent_title, 'Scaevola') &
           cpc$cpc_group_id == "A01H6/00"] <- "Scaevolas"
cpc$ornamental[str_detect(cpc$patent_title, 'Scaevola') &
                 cpc$cpc_group_id == "A01H6/00"] <- T
cpc$cpc_group_id[str_detect(cpc$patent_title, 'Scaevola') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - scaevolas"


## Spathiphyllum
cpc$plant_family[str_detect(cpc$patent_title, 'Spathiphyllum') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Araceae"
cpc$crop_desc[str_detect(cpc$patent_title, 'Spathiphyllum') &
                       cpc$cpc_group_id == "A01H6/00"] <- "manual - peace lilies"
cpc$crop[str_detect(cpc$patent_title, 'Spathiphyllum') &
           cpc$cpc_group_id == "A01H6/00"] <- "Peace lilies"
cpc$ornamental[str_detect(cpc$patent_title, 'Spathiphyllum') &
                 cpc$cpc_group_id == "A01H6/00"] <- T
cpc$cpc_group_id[str_detect(cpc$patent_title, 'Spathiphyllum') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - peace lilies"

## Syngonanthus
cpc$plant_family[str_detect(cpc$patent_title, 'Syngonanthus') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Eriocaulaceae"
cpc$crop_desc[str_detect(cpc$patent_title, 'Syngonanthus') &
                       cpc$cpc_group_id == "A01H6/00"] <- "manual - syngonanthus"
cpc$crop[str_detect(cpc$patent_title, 'Syngonanthus') &
           cpc$cpc_group_id == "A01H6/00"] <- "Syngonanthus"
cpc$ornamental[str_detect(cpc$patent_title, 'Syngonanthus') &
                 cpc$cpc_group_id == "A01H6/00"] <- T
cpc$cpc_group_id[str_detect(cpc$patent_title, 'Syngonanthus') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - syngonanthus"

## Violaceae
cpc$plant_family[str_detect(cpc$patent_title, '[Vv]iolaceae') &
                   cpc$cpc_group_id == "A01H6/00"] <- "Violaceae"
cpc$crop_desc[str_detect(cpc$patent_title, '[Vv]iolaceae') &
                       cpc$cpc_group_id == "A01H6/00"] <- "manual - viola"
cpc$crop[str_detect(cpc$patent_title, '[Vv]iolaceae') &
           cpc$cpc_group_id == "A01H6/00"] <- "Viola"
cpc$ornamental[str_detect(cpc$patent_title, '[Vv]iolaceae') &
                 cpc$cpc_group_id == "A01H6/00"] <- T
cpc$cpc_group_id[str_detect(cpc$patent_title, '[Vv]iolaceae') &
                   cpc$cpc_group_id == "A01H6/00"] <- "manual - viola"


# This should be zero now
# Now I include is.na ornamental to see what hasn't been assigned
# But it is 8 because some are not identifiable
length(unique(cpc$patent_id[cpc$cpc_group_id == "A01H6/00" &
                              is.na(cpc$ornamental)]))
sort(cpc$patent_title[cpc$cpc_group_id == "A01H6/00" &
                        is.na(cpc$ornamental)])

# Assign what is left with another vague catch
cpc$cpc_group_id[cpc$cpc_group_id == "A01H6/00"] <- 'generic with no determination'

### A01H5 manually assigned ----
# And now cycle through the A01H5 to line up names with FAO index 
sort(unique(str_extract(cpc$cpc_group_id[which(str_detect(cpc$cpc_group_id, "A01H5"))], "(?<=\\- ).*")))
# These are the ag crops that do not match the FAO index exactly, so adjust the match
change <- c("barely", "brassica", "canola", "capsicum", "cucumis melo", 
            '\\bmelon',
            "cucurbita", "field bean", "flax", "green bean", "grain",
            "lucerne", "maize", 
            "millet", "nicotiana", "pea\\b", "watermelon", 
            "avocado",
            "banana", "cacao",
            "ginseng", "kiwi", "papaya",
            "rubber")
for(i in 1:nrow(cpc)){
  plant <- str_extract(cpc$cpc_group_id[i], "(?<=\\- ).*")
  # Use this condition to make this something we run only on these A01H5s
  if(!is.na(plant)){
    cpc$ornamental[i] <- ifelse(plant %in% tolower(a01h5_crops), F,
                                ifelse(plant %in% tolower(a01h5_ornamental), T,
                                       cpc$ornamental[i]))
    if(plant %in% change){
          plant[plant == "barely"] <- "barley"
          plant[plant %in% c("canola", "brassica")] <- "rapeseed"
          plant[plant == "capsicum"] <- "pepper"
          plant[plant == "cucumis melo"] <- "melon"
          plant[plant == "\\bmelon"] <- "melon"
          plant[plant == "cucurbita"] <- "pumpkin"
          plant[plant == "field bean"] <- "faba bean"
          plant[plant == "green bean"] <- "dry bean"
          plant[plant == "flax"] <- "linseed"
          plant[plant == "lucerne"] <- "alfalfa"
          plant[plant == "maize"] <- "corn"
          plant[plant == "millet"] <- "pearl millet"
          plant[plant == "nicotiana"] <- "tobacco"
          plant[plant == "pea\\b"] <- "pea"
          plant[plant == "watermelon"] <- "melon"
       } 
        cpc$crop[i] <- plant
      }
}

# If just A01H5 with no plant specified, then likely a method, since I manually specified all the mentioned crops above
table(str_detect(cpc$cpc_group_id, "A01H5") &
        !str_detect(cpc$cpc_group_id, "\\-"))
missing_ids <- which(str_detect(cpc$cpc_group_id, "A01H5") &
        !str_detect(cpc$cpc_group_id, "\\-"))
cpc$patent_title[missing_ids ]

cpc$cpc_group_id <- ifelse(str_detect(cpc$cpc_group_id, "A01H5") &
                             !str_detect(cpc$cpc_group_id, "\\-"),
                           "generic with no determination",  cpc$cpc_group_id)

cpc <- unique(cpc)

# 3. Check the work ----

# This is the same as missing ids, those with generic with no determination
table(is.na(cpc$ornamental)) # 172
table(cpc$cpc_group_id) # 50 + 122 = 172
check <- which(is.na(cpc$ornamental) & !cpc$cpc_group_id %in% c("generic with no determination",
                                                       "multiple with no determination"))
length(check) # This should be zero
check <- which(!is.na(cpc$ornamental) & cpc$cpc_group_id %in% c("generic with no determination",
                                                                "multiple with no determination"))
length(check) # This should be zero
cpc$patent_title[check]

# 172
table(cpc$cpc_group_id %in% c("generic with no determination",
                              "multiple with no determination"), is.na(cpc$ornamental))
table(is.na(cpc$crop)) # 223; 172 are the ornamental NAs (methods) but the others are ornamental == T and A01H6
cpc$crop <- ifelse(is.na(cpc$crop) & cpc$ornamental == T & 
                     str_detect(cpc$cpc_group_id, 'A01H6') &
                     !is.na(cpc$plant_family), cpc$plant_family, cpc$crop)
table(is.na(cpc$crop))

# Do these look good? -- these are unique
sort(unique(cpc$patent_title[cpc$cpc_group_id %in% 
                               c("generic with no determination",
                                 "multiple with no determination")]))
saveRDS(cpc, paste0(DATA_DIR, 'data_clean/uspto/uspto_up_cpc_clean.RDS'))
