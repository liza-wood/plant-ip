This is for futility patents

1. Get utlity and plant patents.

This uses the new PatentView API to get plant and utility patents according to the A01H6 + 5 CPC code. This script does not yet filter by year or variety. It simply gathers information on the patents and assigns crop types

2. Cleans 

- 00 Manually identigied incorrect IDs
- 01 Identified crop types based botanic name, CPC, or manually and matches them to FAO names
- 02 Creates samples for review as plants, varieties, traits and classifies them with GPT
- 03 Manually cleans assignees by grouping them

3. Compile

Compiles data as uspto_compiled_clean.RDS

4. Expanding sample

Adds data from c(2018, 2013, 2008, 2003, 1998, 1993) (2023 was already used in cleaning) for PJ to manually identify a sample
