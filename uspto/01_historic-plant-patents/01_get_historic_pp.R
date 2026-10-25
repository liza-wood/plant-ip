# Get all historic plant patent data 1930-1076
## Source: Maryland image database: https://digital.lib.umd.edu/plantpatents/search?facets_query=
## And they link to resources: https://digital.lib.umd.edu/plantpatents/additional-resources-plant-patents
## Which include this guy's list: https://historicip.com/patents/plants/plants.htm
## And OCR or images, which give us abstract: https://historicip.com/patents/plants/search.php

library(dplyr)
library(stringr)
library(rvest)
library(xml2)

# 1. Identify the names based on lists (not including descriptions) ----
url <- "https://historicip.com/patents/plants/plants.htm"
df_pp <- data.frame()
pages <- 3986/100
for (i in 1:round(pages)){
  if(i != 1){
    url <- paste0("https://historicip.com/patents/plants/plants", i-1, ".htm")
  }
  page <- read_html(url)
  tbl <- xml_find_all(page, '//td') %>% 
    html_text()
  rows <- seq(1, length(tbl), by = 6)
  df <- data.frame("id" = tbl[rows],
                   "issue_date" = tbl[rows+1],
                   "filing_date" = tbl[rows+2],
                   "title" = tbl[rows+3],
                   "classifications" = tbl[rows+4],
                   "class_description" = tbl[rows+5])
  df_pp <- rbind(df_pp, df)
}
df_pp <- df_pp[lubridate::year(df_pp$issue_date) <= 1976, ]
df_pp$id <- str_remove(df_pp$id, ',')
edible <- df_pp[str_detect(df_pp$class_description, "fruit|nut|vegetable"),]
edible$title[edible$title == "Plant"] <- "Peach"
edible$title <- str_remove_all(edible$title, "[Pp]lants?|[Tt]rees?")
edible$title <- str_squish(trimws(tools::toTitleCase(edible$title)))
sort(unique(edible$title))

saveRDS(edible, 'data/historic_crop_list.RDS')

# 2. Get descriptions for all of them manually ----
# https://historicip.com/patents/plants/search.php
# To get all reported:
# Favorable words: (156) fruit|PLT/(152) nut
# Sort by patent number!

man <- read.csv("data/manual_pp_copy_paste.csv", header = F)
# then I had manually compared the manual list to the list from above and grabbed these
missing <- read.csv("data/manual_pp_copy_paste_missing.csv", header = F)
man <- rbind(man, missing)
rows <- seq(1, nrow(man), by = 5)
df <- data.frame("id" = man$V1[rows],
                 "issue_date" = man$V1[rows+1],
                 "class" = man$V1[rows+2],
                 "link" = man$V1[rows+3],
                 "abstract" = man$V1[rows+4])

df$id <- trimws(str_remove_all(df$id, "Patent number\\:\\s"))
df$issue_date <- trimws(str_remove_all(df$issue_date, "Issue date\\:|online gazette"))
df <- df[lubridate::year(df$issue_date) <= 1976, ]
edible$id[!(edible$id %in% df$id)] # this check was before adding the 'missing' csv
# now it should be empty
df_crop <- df[df$id %in% edible$id,]

# 3. Identify crops with UPSC ----
# Reading in data from the us patent classification used here
# https://www.uspto.gov/web/patents/classification/uspcplt/defsplt.htm#CPLTS258000
# I manually created this
upsc <- read.csv("~/Box/lgu/data_indices/uspc_patent_codes.csv")
df_crop$uspc <- as.numeric(str_extract(df_crop$class, '(?<=uspc\\: PLT\\/)\\d{3}'))
upsc_sp <- upsc[is.na(upsc$generic),]
df_crop <- left_join(df_crop, upsc_sp, by = c("uspc" = "code"))

# Get rid of ornamental
df_crop <- df_crop[is.na(df_crop$ornamental),]

# Add title
df_crop <- left_join(df_crop, edible[,c('id', 'title')])
# Assign missing
df_crop$title[is.na(df_crop$crop_name)]
df_crop$crop_name[df_crop$title == "Colored Seedless Grapefruit"] <- "Grapefruit"
df_crop$crop_name[df_crop$title == "Sport of Citrus Fruit"] <- "Orange"
df_crop$crop_name[df_crop$title == "Lemon"] <- "Lemon"
df_crop$crop_name[df_crop$title == "Lime"] <- "Lime"
df_crop$crop_name[df_crop$title == "Cherimoya"] <- "Cherimoya"
df_crop$crop_name[df_crop$title == "Tangerine"] <- "Tangerine"
df_crop$crop_name[df_crop$title == "Grapefruit"] <- "Grapefruit"
df_crop$crop_name[df_crop$title == "Macadamia"] <- "Macadamia"
df_crop$crop_name[df_crop$title == "Pineapple"] <- "Pineapple"
df_crop$crop_name[df_crop$title == "Tangelo"] <- "Tangelo"
df_crop$crop_name[df_crop$title == "Pistacia Chinensis"] <- "Chinese pistache"
df_crop$crop_name[df_crop$title == "Loquat"] <- "Loquat"
df_crop$crop_name[df_crop$title == "Mandarin Orange"] <- "Mandarin"
df_crop$crop_name[df_crop$title == "Grapefruit"] <- "Grapefruit"
df_crop$crop_name[df_crop$title == "Lemon-Lime"] <- "Lime"
df_crop$crop_name[df_crop$title == "Cherry"] <- "Cherry"
df_crop$crop_name[df_crop$title == "Pear"] <- "Pear"
df_crop$crop_name[df_crop$title == "Mulberry"] <- "Mulberry"
df_crop$crop_name[df_crop$title == "Ornamental Pear"] <- "Ornamental Pear"
df_crop$crop_name[df_crop$title == "Artichoke"] <- "Artichoke"
df_crop$crop_name[df_crop$title == "Hican"] <- "Hican"

df_crop$crop_name[df_crop$title == "Plum"] <- "Prune Plum"
df_crop$crop_name[df_crop$title == "Prune"] <- "Prune Plum"
df_crop$crop_name[df_crop$crop_name == "Plum"] <- "Prune Plum"
df_crop$crop_name[df_crop$crop_name == "Prune"] <- "Prune Plum"

# Misspellings
df_crop$crop_name[df_crop$crop_name == "Pomengranate"] <- "Pomegranate"

# Get rid fo ornamental pear and chinese pistache
df_crop <- df_crop[!(df_crop$crop_name %in% c("Chinese pistache", "Ornamental Pear")),]
df_crop <- df_crop[!(df_crop$title %in% c("Ornamental Plum")),]
df_crop$crop_name <- tools::toTitleCase(df_crop$crop_name)
df_crop <- select(df_crop, -c(generic, ornamental))

# Join with crop list
crops <- read.csv("~/Box/lgu/data_indices/crop.csv")
df_crop$crop_name[df_crop$crop_name == "Pomengranate"] <- "Pomegranate"
df_crop <- left_join(df_crop, crops, by = c("crop_name" = "crop_name_common"))

# Drop ficus and flowering quince
df_crop <- df_crop[!(df_crop$crop_name %in% c("Flowering Quince", "Ficus")),]

# Organize
df_crop <- select(df_crop, id, issue_date, title, crop_name, crop_name_scientific, 
                  fao_class1, fao_class2, class, uspc, abstract)

# 4. Extract claims only ----
# Try to pull out just the claim, which is what seems to be in the abstract after 1976
df_crop$abstract[850:855]
short_pattern <- paste(c("I [Cc]laim\\s?\\.?[\\:\\;]", "[Ww]e claim\\s?[\\:\\;]", "What we claim is\\s?[\\:\\;]", "What is claimed\\s?[\\:\\;]", "is claimed is\\s?[\\:\\;]", "claime?d? as new is\\s?[\\:\\;]", "The following is claimed[\\:\\;]", "I claim is\\s?[\\:\\;]", "to secure by Letters? Patent is\\s?[\\:\\;]", "secured by Letters Patent is\\s?[\\:\\;]", "T claim\\: j", "I claim as my invention\\s?[\\:\\;]", "to secure by Letters Pat\\- 30 ent is\\:", "The following is clalmed", "we desire to claim is\\s?[\\:\\;]", "1 claim\\s?[\\:\\;]", "The invention claimed is\\s?[\\:\\;]", "I\\-claim\\s?[\\:\\;]", "The claim\\s?[\\:\\;]", "Lclaim\\s?[\\:\\;]", "L claim\\s?[\\:\\;]", "T\\-?\\s?claim\\s?[\\:\\;]", "desire to protect by Letters Patent of the United States\\s?[\\:\\;]", "desired to be secured by Letters Patent is\\s?[\\:\\;]", "I claim as my invention or discovery\\s?[\\:\\;]", "X claim\\s?[\\:\\;]", "I claim\\. A new and distinct variety", "He claims\\:", "The followmg is clalmed A new and distinct", "The follpwmg is claimed\\:", "our invention, we clam\\]\\.", "I\\:claim\\: «A", "Iclaim\\s?[\\:\\;]", "What we claim is\\s?[\\:\\;]", "\\-I\\.\\.claim\\:", 'desire\\-to secure by Letters \"Patent is\\:', "the most important points which distinguish my variety from Haden and other varieties\\.", "I claim as new and ask for Letters Patent\\:", "It is claimed\\s?[\\:\\;]", "I clalm A new and distinct", "what we claim is\\:", "Having thus disclosed the claimed\\:"), collapse = "|")
df_crop$claim <- ifelse(str_detect(df_crop$abstract, short_pattern), 
                       str_extract(df_crop$abstract, paste0('(?<=', short_pattern, ').*')),
                       NA)
table(is.na(df_crop$claim))
# Do the last handful manually since there seemed to be major issues
# 3965, 3796, 2713, 2486, 1329, 388, 435, 710

df_crop$claim[df_crop$id == "PP3965"] <- "A new and distinct variety of peach tree substantially as shown and described characterized particularly as to novelty by fruit. having the combination of an early ripen- ing season 7-10 days before the Loring peach, a most attractive form being slightly elongated from apex to cavity, having a bright red cheek and bright golden ground color diffused with red, asmooth suture line and having less tendency to ?atten an'the Rio Oso Gem peach, a most: delicious fiavor . sub-acid with slight indication of soluble tannin: tendmg to lead full bodled flavor, and tendency to non-browning of the flesh"

df_crop$claim[df_crop$id == "PP3796"] <- "A new and distinct variety of nectarine tree substantially as herein shown and described having yellow-fleshed cling fruit characterized particularly as to novelty by ripening concurrently with its parent Gold King (U.S. int Pat. No. 1,424) but having a dark red skin with only minor fleck-like appearance of yellow background coloration"

df_crop$claim[df_crop$id == "PP2486"] <- "A new and distinct variety of apple tree, substantially as shown and described, particularly characterized as to novelty by the very high percentage of total solids solids and sugar in its fruit, the ability of the fruit to keep well in open storage without refrigeration and its good cooking qualities, the high fruit production characteristic of the tree, and the persistance of the fruit to stay on the tree after ripening."

df_crop$claim[df_crop$id == "PP1329"] <- "A new and distinct variety of peach tree of the yellow-fleshed freestone class, substantially as herein shown and described, characterized particularly as to novelty by the relatively early ripening and slow softening habits of its fruit, by the superior handling and shipping qualities of its ruit, and by its superior disease resistance."

df_crop$claim[df_crop$id == "PP710"] <- "A new variety of apple tree substantially as herein disclosed characterized by the size and shape of its fruit, which is comparable with the Baldwin, with flesh almost white and unusually tender, juicy, and crisp."

df_crop$claim[df_crop$id == "PP435"] <- "A new and distinct variety of pear tree substantially as shown and described characterized by the shape of the leaves of its foliage, and by the roundness of shape of its fruit, and by the generally red coloring of the flesh of the fruit and the yellow and white veins and the early ripening"

df_crop$claim[df_crop$id == "PP388"] <- "A new and distinct variety of apple three characterized as to novelty by its early ripening and annual bearing habits; the large size, unusual shape, and clear distinct green color of its fruit; the splendid cooking and eating qualities, and the excellent shipping quality of said fruit."

# 5. Clean claims ----

# Generally squish
df_crop$claim <- str_squish(df_crop$claim)
# Remove this and everything after
closers <- paste(c("In testimony whereof", "In witness whereof",
             "References [Cc]ited", "No references cited"), collapse = ".*|")
df_crop$claim <- str_remove(df_crop$claim, paste0(closers, ".*"))

## Remove when references made like
df_crop$claim <- str_remove_all(df_crop$claim, c("\\([Uu]npatented\\)"))

## Remove Some characters
punc <- paste(c("~", "^\\.", "^\\,", '\\"', "\\'", "\\:", ">", "\\|",
                "«", "^\\-"),
              collapse = "|")
df_crop$claim <- str_remove_all(df_crop$claim, punc)
df_crop$claim <- str_squish(df_crop$claim)

# 6. Get inventors ----
# Now add inventor
df$id_um <- ifelse(nchar(df$id) == 3, str_replace(df$id, "(\\D)(\\d+)", "\\10000\\2"),
             ifelse(nchar(df$id) == 4, str_replace(df$id, "(\\D)(\\d+)", "\\1000\\2"),
             ifelse(nchar(df$id) == 5, str_replace(df$id, "(\\D)(\\d+)", "\\100\\2"),
             ifelse(nchar(df$id) == 6, str_replace(df$id, "(\\D)(\\d+)", "\\10\\2"),
                                        df$id))))


base_url <- 'https://digital.lib.umd.edu/plantpatents/id/'

df_pp <- data.frame()
for (i in 1:nrow(df)){
  url <- paste0(base_url, df$id_um[i])
  page <- read_html(url)
  check <- html_text(html_nodes(page, css = 
                                  '.views-field-inventor .field-content'))
  if(length(check) == 0){ 
    dft <- data.frame("id" = df$id[i],
                      "inventor" = NA,
                      "city" = NA,
                      "country" = NA)}
  else {
    dft <- data.frame("id" = df$id[i],
                      "inventor" = html_text(html_nodes(page, css = 
                                                          '.views-field-inventor .field-content')),
                      "city" = html_text(html_nodes(page, css = 
                                                      '.views-field-city .field-content')),
                      "country" = html_text(html_nodes(page, css = 
                                                         '.views-field-country .field-content')))
  }
  df_pp <- rbind(df_pp, dft)
}

# Has Jr or Sr 95, 214, 218, 256, 258, 304, 338, 362, 420, 456
# lines 1-462 are in reverse order, as are 960-989, 1010-1015
df_pp$inventor[95] <- c("Horace B. Faber;John A.C. Ziegler Jr.")
df_pp$inventor[214] <- c("Thomas Burton Stribling Jr.")
df_pp$inventor[218] <- c("William T. Kirkman Jr.")
df_pp$inventor[256] <- c("Thomas B. Stribling Jr.")
df_pp$inventor[258] <- c("Thomas Burton Stribling Jr.")
df_pp$inventor[304] <- c("Robert O. Rubel Jr.")
df_pp$inventor[338] <- c("J. M. Allred Jr.")
df_pp$inventor[362] <- c("William Stephen Sawle Jr.")
df_pp$inventor[420] <- c("John Duncan Hamilton Sr.")
df_pp$inventor[456] <- c("Oron T. Bolding Sr.")

inventor_hold <- df_pp$inventor
n_names <- str_extract_all(df_pp$inventor, ',')
reverse_names <- c(1:462,960:989, 1010:1015)
table(lengths(n_names))
which(lengths(n_names) == 2)
df_pp$inventor[594]
for(i in 1:nrow(df_pp)){
  if(!(i %in% reverse_names)){
    df_pp$inventor[i] <- df_pp$inventor[i]
  }
  if(length(n_names[[i]]) == 1){
    df_pp$inventor[i] <- paste(str_extract(df_pp$inventor[i], '(?<=,).*'),
                               str_extract(df_pp$inventor[i], '.*(?=,)'))
  } else if(length(n_names[[i]]) == 3){
    first_name <- str_extract(df_pp$inventor[i], "^[^,]+,[^,]+")
    first_name <- paste(str_extract(first_name, '(?<=,).*'),
          str_extract(first_name, '.*(?=,)'))
    second_name <- str_replace(df_pp$inventor[i], "^[^,]+,[^,]+, ", "")
    second_name <- paste(str_extract(second_name, '(?<=,).*'),
                        str_extract(second_name, '.*(?=,)'))
    df_pp$inventor[i] <- paste(trimws(first_name), trimws(second_name), sep = ";")
  } else if(length(n_names[[i]]) == 5){
    first_name <- str_extract(df_pp$inventor[i], "^[^,]+,[^,]+")
    first_name <- paste(str_extract(first_name, '(?<=,).*'),
                        str_extract(first_name, '.*(?=,)'))
    remaining_names <- str_replace(df_pp$inventor[i], "^[^,]+,[^,]+, ", "")
    second_name <- str_extract(remaining_names, "^[^,]+,[^,]+")
    second_name <- paste(str_extract(second_name, '(?<=,).*'),
                         str_extract(second_name, '.*(?=,)'))
    third_name <- str_replace(remaining_names, "^[^,]+,[^,]+, ", "")
    third_name <- paste(str_extract(third_name, '(?<=,).*'),
                         str_extract(third_name, '.*(?=,)'))
    df_pp$inventor[i] <- paste(trimws(first_name), trimws(second_name), 
                               trimws(third_name), sep = ";")
  } else if(length(n_names[[i]]) == 7){
    first_name <- str_extract(df_pp$inventor[i], "^[^,]+,[^,]+")
    first_name <- paste(str_extract(first_name, '(?<=,).*'),
                        str_extract(first_name, '.*(?=,)'))
    remaining_names <- str_replace(df_pp$inventor[i], "^[^,]+,[^,]+, ", "")
    second_name <- str_extract(remaining_names, "^[^,]+,[^,]+")
    second_name <- paste(str_extract(second_name, '(?<=,).*'),
                         str_extract(second_name, '.*(?=,)'))
    remaining_names <- str_replace(remaining_names, "^[^,]+,[^,]+, ", "")
    third_name <- str_extract(remaining_names, "^[^,]+,[^,]+")
    third_name <- paste(str_extract(third_name, '(?<=,).*'),
                        str_extract(third_name, '.*(?=,)'))
    fourth_name <- str_replace(remaining_names, "^[^,]+,[^,]+, ", "")
    fourth_name <- paste(str_extract(fourth_name, '(?<=,).*'),
                        str_extract(fourth_name, '.*(?=,)'))
    df_pp$inventor[i] <- paste(trimws(first_name), trimws(second_name), 
                               trimws(third_name), sep = ";")
  } else {
    df_pp$inventor[i] <- df_pp$inventor[i]
  }
}

# Now for those that have a comma separated, replace all commas with semicolons unless it is ', Jr' (Example 810)
# First, there is an incorrect comma at the end
df_pp$inventor <- str_remove(df_pp$inventor, ',$')
df_pp$inventor[100:125]
df_pp$inventor[500:525]
df_pp$inventor[800:825]
df_pp$inventor[1000:1019]
df_pp$inventor <- str_replace_all(df_pp$inventor, ",(?![[:space:]]*(Jr|Sr)\\.)", ";")
# This didn't work but I will just manually clean...

df_pp$inventor <- str_squish(df_pp$inventor)
colnames(df_pp)[3:4] <- c("inventor_city", "inventor_country")
df_crop <- left_join(df_crop, df_pp)


# 7. Save historic data ----
# Save all historic crop plant patents
write.csv(df_crop, 'data/historic_pp_crop.csv', row.names = F)

# Manual changes directly for some names and missing cities...
# And 2 have no claims, mising pages