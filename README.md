# Compiling US Plant Variety & Intellectual Property Data

This repository is a collection of scripts used to build 3 databases of plant varieties released in the United States. They draw on data from three main sources and clean, disambiguate, and classify them.

The resulting databases include the follow counts of plant varieties, spanning 1930-2024:

- USPTO Database: 18,133 utility patents on plant varieties and 33,154 plant patents

- PVP Database: 17,507 PVP certificates, some of which may be cross-listed in the USPTO database

- GRIN public accession Database: 201,471 accessions of developed varieties, 179,435 if excluding those cross-listed as PVPs

## Data sources

### Raw data

| Source name | Source link | Description |
|-------------------|-------------------|----------------------------------|
| US Patent and Trademark Office (USPTO) | [PatentView](https://www.uspto.gov/ip-policy/economic-research/patentsview) and [Open Data Portal](https://data.uspto.gov/) APIs, [University of Maryland Historic Database](https://digital.lib.umd.edu/plantpatents) + supplemental sources | Plant patents and utility patents for plants |
| USDA Plant Variety Protection (PVP) | [US PVP Application Status Report](https://www.ams.usda.gov/services/plant-variety-protection/application-status) + PDFs | Plant Variety Protection Certificates |
| Germplasm Resources Information Network (GRIN) | [ARS GRIN Public Search](https://npgsweb.ars-grin.gov/gringlobal/search) + PDFs | Accessions into a public repository |

### Indices

- FAO Crop Classification

## How this repo is organized

The repo is organized by the three main data sources. Within the USPTO directory, there are sub-sources, due to: 1) the USPTO API not having full historic information and 2) the USPTO API changing domains from PatentView to ODP in 2026.

```         
|- uspto/
   |- 01_historic-plant-patents/
   |- 02a_patentview-API/
   |- 02b_ODP-API/
|- pvp/
|- grin/
```

Within in data source / sub-source, each directory follows the same general structure:

1.  `get` (either through download, web scraping, or API queries).
2.  `clean` and disambiguate.
3.  In some cases, `compile`.

## How to use this repo

### Required software

All code is written in R. To use this rego, it is suggested that you:

1.  Fork the repository
2.  Set up your keys (see below) – note that the AI classification of the USPTO types uses tokens from a frontier model. Running code in `uspto/02b-patentview-API/02_clean/03_identify_plant_varieties/` will have a cost.
3.  To run all code, run the `00_make.R` file in the root directory. Otherwise, run the code in the prescribed order (e.g. 00, 01, 02, ...)

### Required keys

```         
DATA_DIR = <your open data portal API key>
PATENTSVIEW_API_KEY = <your patents view API key>   # Legacy, no longer available
ODP_KEY = <your open data portal API key>
GPT_KEY = <your OpenAI API key>
```
