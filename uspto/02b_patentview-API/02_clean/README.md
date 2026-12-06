# Cleaning raw USPTO data 1976-2024 

These scripts clean plant patent data, going through the steps of cleaning and indexing crop types, cleaning errors in patent claims and other items in the database, and using AI to identify patent types.  

## Methods 

- Manual cleaning: Contents are reviewed for crop types, claim text,
- Indexing: Uses indices (stored in this repo `data_indices/`)
  - Crops: Combines dictionaries built by AI and using FAO classification for reference
  - Assignees: Combines Jaina's dictionary
- AI classification: Creates samples for review as plants, varieties, traits and classifies them with GPT

2. Cleans 

- 00 Manually identigied incorrect IDs
- 01 Identified crop types based botanic name, CPC, or manually and matches them to FAO names
- 03 Manually cleans assignees by grouping them

## Outputs

All outputs are saved into `data_clean/uspto/` of the specified data storage directory (DATA_DIR). They are stored as .RDS files and treated as read-only.

```         
SCRIPT/DIR NUMBER     OUTPUT(S)
01                    uspto_crop_clean.RDS   
02                    uspto_claims_clean.RDS
03                    uspto_varieties_binned_final.RDS
04                    uspto_assignees_clean.RDS
05
06
07
08
09

```