# Collecting all US Plant Intellectual Property data 

## Data sources (raw) 

### Raw data 
#### US Patent and Trademark Office (USPTO)  

USPTO includes plant patents and utility patents

USPTO APIs only go back to 1976, and therefore 

#### USDA Plant Variety Protection (PVP)

#### Germplasm Repository Information Network (GRIN)

### Look-up tables and manual review 

This repository includes a few small look-up tables used to help clean and disambiguate data. 

## How this repo is organized 

The repo is organized by the three main data sources: USPTO, PVP, and GRIN.  

Within the USPTO directory, there are sub-sources, due to: 1) the USPTO API not having full historic information and 2) the USPTO API changing domains in 2026. As a result, there are three different sub-sources of data: historic data for plant patents, the legacy PatentsView API, and the contemporary Open Data Portal (ODP) API. The other sources

Within in data source / sub-source, each directory follows the same general structure: 1. Get (either through download, webscraping, or API queries), 2. Clean and disambiguate. In the case of the disparate USPTO sub-sources, we also 3. Compile. 

```
uspto/
  01_historic-plant-patents/            Collects See internal README for details 
  02-ODP-API/
  02-patentview-API                     See internal README for details
  03_compile.R
pvp/
grin/
```
## How to use this repo 

### Required software 

All code is written in R and therefore it is suggested that you 

1. Fork the repository
2. Set up your keys (see below) 
3. To run all code, run the `00_make.R` file in the root directory. Otherwise, run the code in the prescribed order (e.g. 00, 01, 02, ...)

### Required keys 
```
DATA_DIR = <your open data portal API key>
PATENTSVIEW_API_KEY = <your patents view API key>   # Legacy, no longer available
ODP_KEY = <your open data portal API key>
GPT_KEY = <your OpenAI API key>
```