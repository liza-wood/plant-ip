# Plant Variety Protection data 1971-2024 

These scripts download and clean PVP data, using the AMS publicly-available speadsheet and their hosted certificate PDFS.  

## 1. Get PVPs   

Scripts in this directory download the latest AMS PVP Status Report. These data are meant to be read only. Further details on the data sources are in `01_get/README.md`. 

## 2. Clean utility and plant patents  

Scripts in this directory clean various attributes of the raw patent data, including using AI models to classify the types of patents. Further details on the data sources are in `01_get/README.md`. 

## 3. Compile clean data   

This script `03_compile.R` puts together the cleaned data sources into a single output: `data_clean/uspto/uspto_compiled_clean.RDS`


Expanding sample

Adds data from c(2018, 2013, 2008, 2003, 1998, 1993) (2023 was already used in cleaning) for PJ to manually identify a sample
