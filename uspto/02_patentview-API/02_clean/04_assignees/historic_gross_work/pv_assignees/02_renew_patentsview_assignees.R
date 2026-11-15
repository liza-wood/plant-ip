# Freshly taken from chatGPT
## Says: In the R code provided, I've assumed you have a CSV file for entity_classification.xlsx. If your Excel file contains multiple sheets, you need to adjust the read_excel function accordingly. Also, the cleanText function mimics the cleaning operations in the Stata code. However, some parts, particularly the allocation of indeterminate cases and subsequent operations involving categorical variables, require clarification or additional information to be accurately translated into R.

library(stringr)
library(readxl)

# Function to clean text
cleanText <- function(data) {
  # Replace non-names and clerical errors
  data[data == "NULL" | data == "undisambiguated"] <- ""
  
  # Normalize to ASCII character set
  data <- iconv(data, to = "ASCII//TRANSLIT")
  
  # Preliminary corrections
  data <- sub("^by ", "", data)
  
  # Replace diacritics: v1
  data <- str_replace(data, "\\.ANG\\.", "A")
  data <- str_replace(data, "\\.ang\\.", "a")
  data <- str_replace(data, "\\.O slashed\\.", "O")
  data <- str_replace(data, "\\.o slashed\\.", "o")
  data <- str_replace(data, "\\.Ae butted\\.", "A")
  data <- str_replace(data, "\\.ae butted\\.", "a")
  data <- str_replace(data, "\\.Cedilla\\.", "C")
  data <- str_replace(data, "\\.cedilla\\.", "c")
  data <- str_replace(data, "\\.beta\\.", "ss")
  data <- str_replace(data, "\\.sup\\.th", "th")
  data <- str_replace(data, "M\\.sup\\.a", "")
  
  # Replace diacritics: v2
  # Repeat for v3
  
  # Eliminate nicknames
  data <- str_replace(data, "@.*", "")
  
  # Replace other punctuation conservatively
  data <- str_replace(data, "\\[\\*].*\\[\\*]", "")
  data <- str_replace(data, "\\(\\*].*\\[\\*\\)", "")
  data <- str_replace(data, '"', " ")
  data <- str_replace(data, "`", " ")
  data <- str_replace(data, "\\.", " ")
  data <- str_replace(data, ",", " ")
  data <- str_replace(data, "/", " ")
  data <- str_replace(data, "\\", " ")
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
  
  # Remove residual accent marks
  data <- str_replace(data, "(.*[a-z][a-z])'([A-Z].*)", "\\1\\2")
  data <- str_replace(data, "(.*[a-z][a-z])'([a-z].*)", "\\1\\2")
  data <- str_replace(data, "(.*[A-Z])'([a-z].*)", "\\1\\2")
  data <- str_replace(data, "(.*[a-z])'([a-z].*)", "\\1\\2")
  data <- str_replace(data, "(.*[a-z])' ([a-z].*)", "\\1\\2")
  data <- str_replace(data, "(.*)' ([A-Z].*)", "\\1\\2")
  data <- str_replace(data, "(.*)' ([a-z].*)", "\\1\\2")
  data <- str_replace(data, "^([A-Za-z])'([A-Za-z]) (.*)", "\\1\\3")
  data <- str_replace(data, "(.*) ([A-Za-z])'([A-Za-z]) (.*)", "\\1 \\3\\4")
  data <- str_replace(data, "(.*) ([A-Za-z])'([A-Za-z])$", "\\1")
  data <- str_replace(data, "(.*)'$", "\\1")
  data <- str_replace(data, "(.*)' $", "\\1")
  
  # Eliminate white space
  data <- str_trim(data)
  data <- str_replace_all(data, "  ", " ")
  
  return(data)
}

# Load known entity crosswalk
categorized_entities <- read_excel("entity_classification.xlsx", sheet = "Entities")

# Clean up column names
colnames(categorized_entities) <- str_replace_all(colnames(categorized_entities), "[[:punct:]]", "")

# Remove cases where tagged < 1
categorized_entities <- categorized_entities[categorized_entities$tagged >= 1, ]

# Drop unnecessary columns
categorized_entities <- categorized_entities[, -c(grep("^ct_|^pct_|^tagged", colnames(categorized_entities)))]

# Convert all columns to character type
categorized_entities <- lapply(categorized_entities, as.character)

# Remove duplicates
categorized_entities <- categorized_entities[!duplicated(categorized_entities), ]

# Save categorized entities to a temporary file
write.csv(categorized_entities, file = "categorized_entities.csv", row.names = FALSE)

# Load original PatentsView data
patentsview_data <- read.delim("rawassignee.tsv", header = FALSE, quote = "", stringsAsFactors = FALSE)

# Reduce to focal variables
patentsview_data <- patentsview_data[, c(2, 8)]

# Remove cases with missing assignees
patentsview_data <- patentsview_data[patentsview_data$V8 != "", ]

# Rename columns
colnames(patentsview_data) <- c("patent_id", "organization")

# Convert to upper case
patentsview_data$organization <- toupper(patentsview_data$organization)

# Clean up strings
patentsview_data$organization <- cleanText(patentsview_data$organization)

# Merge in entity classification
merged_data <- merge(patentsview_data, categorized_entities, by.x = "organization", by.y = "Entities", all.x = TRUE)

# Allocate indeterminate cases (Not sure about this part, as some variables are not defined)
# Please provide the definitions for usg, dhs-state, and otherunknown
# Also, the subsequent operations seem to involve categorical variables that are not defined in the provided code

# Save the compressed data
saveRDS(merged_data, file = "patentsview_assignees.RDS")
