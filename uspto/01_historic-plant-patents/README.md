# Historic plant patent data 1930-1976

## Data sources

### Plant patent data

- Maryland image database: <https://digital.lib.umd.edu/plantpatents/search?facets_query=> -- initial scrape pages through these records

### Abstracts:

- Maryland database provides a list of [resources](https://digital.lib.umd.edu/plantpatents/additional-resources-plant-patents), which include a private list:
  - <https://historicip.com/patents/plants/plants.htm>, which has an OCR of images, which give us abstract when searched: <https://historicip.com/patents/plants/search.php>

### Inventors

- From within the Maryland image database, metadata is provided (e.g. <https://digital.lib.umd.edu/plantpatents/search/id/PP00004>)

## How to use these scripts

1.  Set your data directory in the config (`00_config.R`)

2.  Run the following code

- `01_get_historic_pp.R` : get list of plant patents, limits them to 1976 and edible crops (fruit, nut, or vegetable). Does not scrape every page, just the first 4500 patents since this gets us up to/beyond our needed date
- `02_clean.R` : to add and clean manually grabbed claims, clean crops, remove ornamentals, extract claims, and scrapes inventors (note: original code for scraping no longer wroks because web hosting has changed...)

Outputs: `historic_pp_crop.csv`, which I manually review and save as `historic_pp_crop_manual.csv`
