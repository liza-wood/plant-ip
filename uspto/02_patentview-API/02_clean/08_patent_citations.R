library(dplyr)
patent_citations <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_patent_citations.RDS')

patent_citations <- patent_citations %>% 
  select(-citation_date) %>% 
  group_by(patent_id) %>% 
  summarize(citation_patent_id = paste0(citation_patent_id, collapse = ";"))

saveRDS(patent_citations, '~/OneDrive - University of Exeter/data/plant_ip/data_clean/uspto/uspto_patent_citations_compiled.RDS')
