# Plant patent data 1976-2024 

These scripts download and clean and compile plant patent data, scraping publicly-available data from various US Patent and Trademark Office official sources. 

## 1. Get utility and plant patents  

Scripts in this directory use several to get plant and utility patents according to the A01H6 + 5 CPC code. These data are meant to be read only. Further details on the data sources are in `01_get/README.md`. 

## 2. Clean utility and plant patents  

Scripts in this directory clean various attributes of the raw patent data, including using AI models to classify the types of patents. Further details on the data sources are in `01_get/README.md`. 

## 3. Compile clean data   

This script `03_compile.R` puts together the cleaned data sources into a single output: `data_clean/uspto/uspto_compiled_clean.RDS`


Expanding sample

Adds data from c(2018, 2013, 2008, 2003, 1998, 1993) (2023 was already used in cleaning) for PJ to manually identify a sample
