# Historic plant patent data 1930-1976

These scripts download historic plant patent data, scraping publicly-available data from the University of Maryland and a public patent researcher.

## Data sources

- Historic Intellectual Property:[^readme-1] <https://historicip.com/patents/plants/plants.htm>
- University of Maryland Plant Patents Color Image Database: <https://digital.lib.umd.edu/plantpatents>

## How to run these scripts

1.  Make sure you set your data directory in the root config (`00_config.R`)
2.  Run the following code  

- `01_get.R` : Get list of plant patents -- limits them to 1976 and edible crops (fruit, nut, or vegetable). Does not scrape every page, just the first 4500 patents since this gets us up to/beyond 1976, which is where the USPTO picks up. 
- `02_clean.R` : Adds and cleans manually pasted claims, cleans crops, removes ornamentals, extracts claims, and scrapes inventors (note: original code for scraping no longer works because web hosting has changed...)  

## Outputs 

- `historic_pp_crop.csv` combines the original historic plant patent list (`historic_crop_list.RDS`) with the cleaned and manually added metadata 
- The main output has been manually reviewed and saved as `historic_pp_crop_manual.csv`
