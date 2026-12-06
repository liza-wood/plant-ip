# PVP Data, in the form of an Excel spreadsheet, was downloaded from:
# https://www.ams.usda.gov/services/plant-variety-protection/application-status

source('00_config.R')

#df <- readRDS(paste0(DATA_DIR, 'data_raw/uspto/uspto_raw.RDS'))
DATE <- Sys.Date()

download.file(url = 'https://www.ams.usda.gov/sites/default/files/media/USPVPApplicationStatusReport.xlsx',
              paste0(DATA_DIR, 'data_raw/pvp/USPVPApplicationStatusReport',
              DATE, '.xlsx'))