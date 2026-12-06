# Sourcing raw USPTO data 1976-2024 

These scripts download plant patent data, scraping publicly-available data from various US Patent and Trademark Office official sources. 

## Data sources 

These scripts download raw patent data from several sources:

- **Patent View API**[^readme-1]: Patents (01), assignees (03), inventors (04), class (05), citations (06), other references (07), examiners (09)
- **Patent View bulk text download**[^readme-2]: Text (02) 
- **Reliance on Science database**: References matched to OpenAlex database (08) <https://relianceonscience.org/>
- **Public Patent Search**: PDFs (10) downloaded by scraping the public patent search <https://ppubs.uspto.gov> (Potential for improvement to use the File Wrapper API)  
- **ODP Patent File Wrapper API**: Continuity data for patent families (11) and document data (12)

[^readme-1]: The Patent View API has been made legacy, and now users need to migrate to ODP <https://www.uspto.gov/ip-policy/economic-research/patentsview>

[^readme-2]: The Patent View bulk text download has been made legacy, and now users need to migrate to ODP <https://data.uspto.gov/bulkdata/datasets/>

## Outputs

All outputs are saved into `plant_ip/data_raw` of the specified data storage directory (DATA_DIR). They are stored as .RDS files and treated as read-only.

```         
SCRIPT NUMBER         OUTPUT(S)
01                    uspto_raw.RDS     
02                    uspto_fulltext.RDS
03                    uspto_assignees_raw.RDS
04                    uspto_inventors_raw.RDS
05                    uspto_cpc_groups_raw.RDS
06                    uspto_patent_citations.RDS 
07                    uspto_other_references.RDS 
08                    uspto_ros.RDS
09                    uspto_examiners.RDS 
10                    uspto_pdfs/<patent_id>.PDF 
11                    uspto_continuity.RDS 
12                    uspto_document_bags.RDS
```
