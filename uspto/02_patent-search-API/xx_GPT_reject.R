##############################
# Chat GPT will be way too expensive
summary(nchar(sample_PVDT$disclosure_text))

instructions <- 'This is the full text of a patent of a plant variety. In this text, there is likely a disclosure of the breeding history that would help another breeder reproduce the patented variety. A few examples include:

-  The breeding history of the cultivar can be summarized as follows: 2016 A cross with parentage 13225427-03?(13222607-19?13225427-03) was made near Adel, Iowa. 2016-17 F1 and F2 populations were grown in South America and were advanced using modified single seed descent. 2017 F3 bulk populations were grown in the Midwest and single plants were pulled. 2017-18 Plant rows were grown near Chacabuco, Argentina. 2018 Yield trials were grown at 6 locations in the Midwest. F5 single plants were pulled. 2018-19 Plant rows were grown near Chacabuco, Argentina. 2019 Based on yield from 2018 trials, 16PR690232-31-03 was advanced to 2019 PRYT trials grown at 6 locations in the Midwest. 2020 Based on yield from 2019 trials, 16PR690232-31-03 was advanced to 2020 Elite yield trials.
- The present invention comprises of a new and distinct cultivar of New Guinea Impatiens, botanically known as Impatiens hybrida, and referred to by the variety name SAKIMP069. SAKIMP069 originated from an interspecific hybridization between Impatiens NJ-1174A‚ an unpatented proprietary lilac flowered Impatiens breeding line and Impatiens NJ-333-49H-6H, an unpatented proprietary blush flowered Impatiens breeding line in Misato, Japan.
- The hybrid variety NUN 71008 MEM was developed from a male and female proprietary inbred line of Nunhems. The female and male parents were crossed to produce hybrid (F1) seeds of melon variety NUN 71008 MEM. The seeds of melon variety NUN 71008 MEM can be grown to produce hybrid plants and parts thereof (e.g., melon fruit). The hybrid variety NUN 71008 MEM can be propagated by seeds or vegetatively.

Can you identify the text that is likely the breeding history disclosure? Identify exactly, do not summarize, but truncate the response at 1000 characters. If no likely breeding disclosure, respond NA.'

table(is.na(sample_PVDT$description_text))

sum(nchar(instructions), na.rm = T) 
sum(nchar(instructions), na.rm = T)/4 #~ 500 tokens prompt
mean(nchar(sample_PVDT$description_text), na.rm = T)/4 #20k tokens per input
#4o mini
input_tokens = 25000 # per patent
input_per_patent = input_tokens*0.15
output_tokens = 300
output_per_patent = output_tokens*0.6
total_cents = (input_per_patent+output_per_patent)*(nrow(sample_PVDT) + nrow(unclass_PVDT))
total_cents/100 #$4,000!!!
