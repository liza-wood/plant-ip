uspto <- readRDS('~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_raw.RDS')
patents_mult_examiner <- tidyr::unnest(uspto, examiners, keep_empty = T)
table(duplicated(patents_mult_examiner$patent_id)) # Some patents have multiple examiners

# Looking at the examiner IDs, these IDs are not tagged to people
unique_examiners <- unique(patents_mult_examiner$examiner_id[!is.na(patents_mult_examiner$examiner_id)])
length(unique_examiners)
nrow(patents_mult_examiner)

# Can I get their names?
patents_mult_examiner$examiner_first_init <- str_extract(patents_mult_examiner$examiner_first_name,
                                                         '^\\w')
patents_mult_examiner$examiner_full_name <- paste(patents_mult_examiner$examiner_first_init,
                                                  patents_mult_examiner$examiner_last_name)    
unique_examiners <- unique(patents_mult_examiner[,c('examiner_id', 'examiner_first_name',
                                             'examiner_last_name', 'examiner_first_init',
                                             'examiner_full_name')])
saveRDS(unique_examiners, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/uspto_examiners.RDS')
