library(httr)
library(jsonlite)
# Documentation: https://data.uspto.gov/apis/patent-file-wrapper
source('00_config.R')
library(dplyr)
# Download USPTO PDFs ----
#df <- readRDS(paste0(DATA_DIR, 'data_raw/uspto/uspto_raw.RDS'))
#df <- tidyr::unnest(df, application, keep_empty = T)
#df <- df[, c('patent_id', 'application_id')]
# Limits run from Sunday at midnight UTC
# Wrapper documents API is 1,200,000 / week

continuity_list <- readRDS(paste0(DATA_DIR,
                                  'data_raw/uspto/continuity_list.RDS'))
length(which(continuity_list == 'no record'))
table(lengths(continuity_list))

no_records <- names(continuity_list[which(continuity_list == 'no record')])

continuity_list_records <- continuity_list[-which(continuity_list == 'no record')]

#df$has_odp_record <- ifelse(df$patent_id %in% no_records, F, T)
#write.csv(df, paste0(DATA_DIR, 
#                     'data_clean/uspto/patent_has_odp_record.csv', 
#                     row.names = F))

record_no_family <- c()
parents <- list()
children <- list()
for(i in 1:length(continuity_list_records)){
  databag <- continuity_list_records[[i]][['patentFileWrapperDataBag']]
  if(length(databag) == 1){
    record_no_family <- c(record_no_family, databag$applicationNumberText)
  } else {
    if("parentContinuityBag" %in% colnames(databag)){
      temp_df = data.frame(databag$parentContinuityBag)
      temp_df$source_app_id = databag$applicationNumberText
      parents[[i]] <- temp_df
    } else if ("childContinuityBag" %in% colnames(databag) ){
      temp_df = data.frame(databag$childContinuityBag)
      temp_df$source_app_id = databag$applicationNumberText
      children[[i]] <- temp_df
    } else {
      print(paste0("Something off in i=", i))
    }
  }
}

parents_df = dplyr::bind_rows(parents)
children_df = dplyr::bind_rows(children)

# Create a network
# In parents, source is child
el1 <- parents_df[,c('parentApplicationNumberText', 'childApplicationNumberText')]
# In child, source is parent
el2 <- children_df[,c('parentApplicationNumberText', 'childApplicationNumberText')]
el <- rbind(el1, el2)
# has 513 duplicates
el <- unique(el)
colnames(el) <- c('application_id_parent', 'application_id_child')

library(stringr)
el_patents <- el[el$application_id_parent %in% str_remove(df$application_id, "\\/") &
                   el$application_id_child %in% str_remove(df$application_id, "\\/"),]
which(el_patents$application_id_parent %in% el_patents$application_id_child)
el_patents$application_id_parent[144]
nl <- unique(tidyr::pivot_longer(el_patents, 1:2, names_to = 'family_role',
                                 values_to = 'application_id'))
nl$family_role[nl$family_role == "application_id_parent"] <- "Parent"
nl$family_role[nl$family_role == "application_id_child"] <- "Child"

library(igraph)
g <- graph_from_edgelist(as.matrix(el_patents))
c <- components(g)
family_df <- data.frame(c$membership)
family_df$application_id <- rownames(family_df)

# Some are both parents and children
family_df2 <- left_join(family_df, nl)
family_df2$application_id[which(duplicated(family_df2$application_id))]

saveRDS(family_df, paste0(DATA_DIR, 
                          'data_clean/uspto/continuity_families.RDS'))
saveRDS(nl, paste0(DATA_DIR, 
                   'data_clean/uspto/family_nodelist.RDS'))