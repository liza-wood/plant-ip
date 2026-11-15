## Download USPTO data

These scripts download raw patent data from four sources:

- **Patent View API**[^readme-1]: Patents (01), assignees (03), inventors (04), class (05), citations (06), other references (07), examiners (09)
- **Patent View bulk text download**[^readme-2]: Text (02)
- **Reliance on Science database**: References matched to OpenAlex database (08) <https://relianceonscience.org/>
- **Public Patent Search**: PDFs (10) downloaded by scraping the public patent search <https://ppubs.uspto.gov> (Potential for improvement to use the File Wrapper API)  
- **ODP Patent File Wrapper API**: Continuity data for patent families (11) and document data (12)

[^readme-1]: The Patent View API has been made legacy, and now users need to migrate to ODP <https://www.uspto.gov/ip-policy/economic-research/patentsview>

[^readme-2]: The Patent View bulk text download has been made legacy, and now users need to migrate to ODP <https://data.uspto.gov/bulkdata/datasets/>

These outputs are stored as .RDS data and are treated as read-only.
