#devtools::install_github("ropensci/patentsview")
library(patentsview)
library(httr)
source('keys.R')
# These are the different endpoints. 
# This determines which entity your query is applied to, as well as the 
# structure of the data that is returned
get_endpoints()

# For each endpoint there are different fields that can be returned
get_fields(endpoint = "patents")
# tagrte seems to be cpc subclass id

# Source of endpoints: https://search.patentsview.org/docs/docs/Search%20API/SearchAPIReference
# Source for queries: gte(patent_date = "2007-03-01"),

get_fields(endpoint = "patents") # section_id = none, subsection_id = 
with_qfuns(contains(cpc_current.cpc_group_id = "A01H6"))
queries <- '{"_contains":{"cpc_current.cpc_group_id":"A01H6"}}'
fields <- '&f=["patent_id","inventors.inventor_name_last","patent_date","patent_abstract","patent_year","cpc_current.cpc_subclass_id","cpc_current.cpc_group_id"]'
url <- paste0('https://search.patentsview.org/api/v1/patent/?q=',
              queries, fields)
#url <- paste0('https://search.patentsview.org/api/v1/patent/?q={"_contains":{"cpc_current.cpc_group_id":"A01H6"}}&f=["patent_id","inventors.inventor_name_last","patent_date","patent_abstract","patent_year","cpc_current.cpc_subclass_id","cpc_current.cpc_group_id"]')
# &f=["patent_id","description_text"] this didn't work

response <- VERB("GET", url, 
                 add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                 encode = 'json')
Robject <- jsonlite::fromJSON(content(response, "text"))
Robject


query <- with_qfuns(and(
  contains(cpc_current.cpc_group_id = "A01H6"),
  eq(patent_year = "2023")
  )
)
queries <- '{"_and":[{"_contains":{"cpc_current.cpc_group_id":"A01H6"}},{"_eq":{"patent_year":"2023"}}]}'
fields <- '&f=["patent_id","patent_date","patent_abstract","cpc_current.cpc_subclass_id","cpc_current.cpc_group_id","inventors.inventor_id","assignees.assignee_id"]'
nresponse <- '&o={"size":1000}' # default is 100, max is 1000

url <- paste0('https://search.patentsview.org/api/v1/patent/?q=',
              queries, fields, nresponse)

response <- VERB("GET", url, 
                 add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                 encode = 'json')
Robject <- jsonlite::fromJSON(content(response, "text"))
Robject$error
Robject$total_hits # don't need to deal with pagination because there were only 849
df <- Robject$patents

# Look for just varieties
library(stringr)
df$sent1 <- str_extract(df$patent_abstract, '.*?[a-z0-9][.?!](?= )')
df$variety_pattern <- str_detect(df$sent1, '[Vv]ariety|[Cc]ultivar|\\b[Ll]ine')
df$method_pattern <- str_detect(df$sent1, '[Mm]ethod|[Pp]rocess|[Gg]ene|DNA')
table(df$variety_pattern)
table(df$variety_pattern,df$method_pattern)

varieties <- df[df$variety_pattern == T,]

# Top assignees
## NEED TO MAKE SURE THIS UNLISTING ACTUALLY WORKD
table(lengths(varieties$assignees))
varieties$assignee_id <- sapply(varieties$assignee, function(x) x$assignee[[1]])

library(dplyr)
top_assigness <- varieties %>% 
  group_by(assignee_id) %>% 
  count() %>% 
  arrange(-n)

assignee1 <- VERB("GET", varieties$assignee_id[[1]], 
                 add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                 encode = 'json')
assignee <- jsonlite::fromJSON(content(assignee, "text"))
assignee$assignees

# Text similarity


# Get their descriptions, it is a new endpoint
# https://search.patentsview.org/swagger-ui/
with_qfuns(eq(patent_id = varieties$patent_id[1:2]))
# I don't know why this won't save as an object
queries <- '{"_or":[{"_eq":{"patent_id":"11540462"}},{"_eq":{"patent_id":"11540463"}}]}'
fields <- '&f=["patent_id","description_text"]'
url <- paste0('https://search.patentsview.org/api/v1/detail_desc_text/?q=',
              queries, fields)

response <- VERB("GET", url, 
                 add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                 encode = 'json')
Robject <- jsonlite::fromJSON(content(response, "text"))
Robject$error
Robject$total_hits # don't need to deal with pagination because there were only 849
desc <- Robject$detail_desc_texts
cat(desc$description_text[1])













# Learning straight from the actual API because patentsview is tweaky now
url <- 'https://search.patentsview.org/api/v1/patent/?q={"patent_id":"11627717"}'

response <- VERB("GET", url, 
                 add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                 encode = 'json')
Robject <- jsonlite::fromJSON(content(response, "text"))
Robject

# Got fields
url <- 'https://search.patentsview.org/api/v1/patent/?q={"patent_id":"11627717"}&f=["patent_id","inventors.inventor_name_last","patent_date","patent_abstract","patent_year","cpc_current.cpc_subclass_id","cpc_current.cpc_group_id"]'
# "detail_desc_text.description_text" this throws an error

response <- VERB("GET", url, 
                 add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                 encode = 'json')
Robject <- jsonlite::fromJSON(content(response, "text"))
Robject


# But text endpoint seems different
url <- 'https://search.patentsview.org/api/v1/brf_sum_text/?q={"patent_id":"11627717"}'
# &f=["patent_id","description_text"] this didn't work

response <- VERB("GET", url, 
                 add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                 encode = 'json')
Robject <- jsonlite::fromJSON(content(response, "text"))
Robject

# CPC classes?
# But text endpoint seems different
get_fields(endpoint = "patents") # section_id = none, subsection_id = none, group_id = none, subgroup_id = none, sequnce = none
url <- 'https://search.patentsview.org/api/v1/patent/?q={"cpc_current.cpc_group_id":"A01H6"}'
# &f=["patent_id","description_text"] this didn't work

response <- VERB("GET", url, 
                 add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                 encode = 'json')
Robject <- jsonlite::fromJSON(content(response, "text"))
Robject

# Try with contains



# Switch to cpc endpoints to get cpc info?
url <- 'https://search.patentsview.org/api/v1/cpc_group/?q={"_contains":{"cpc_group_id":"A01H6"}}' # &f=["patent_id","cpc_group_id"] this doesn'y work

response <- VERB("GET", url, 
                 add_headers("X-Api-Key" = PATENTSVIEW_API_KEY), 
                 encode = 'json')
Robject <- jsonlite::fromJSON(content(response, "text"))
Robject




# q, f, s, and p (pagination will help with multiple returns)
manual_q <- '{"_eq":{"patent_id":"7861317"}}'
qry_funs$eq(patent_id ="12082549B2")
manual_fields <- '["patent_id","inventors.inventor_name_last","patent_date", "patent_abstract", "patent_year"]'

explore_cpc <-  search_pv(query = manual_q,
                          api_key = 
                            PATENTSVIEW_API_KEY)



# Create a query
# https://docs.ropensci.org/patentsview/articles/writing-queries.html

query_test <- 
  with_qfuns(
    and(
      gte(patent_date = "2007-03-01"),
      or(
        text_all(patent_title = "dog"),
        text_all(patent_abstract = "dog")
      ),
      eq(assingee_country = c("US", "CA"))
    )
  )

# This example doesn't work
output_test <- search_pv(query = query_test,
                         api_key = 
                           PATENTSVIEW_API_KEY)

query_test2 <- qry_funs$lte(assignee_total_num_inventors = 10)
output_test2 <- search_pv(query = query_test2,
                          api_key = 
                            PATENTSVIEW_API_KEY)
output_test2$query_results$total_patent_count
output_test2$data

query_test3 <- qry_funs$eq(cpc_subsection_id = "G12")
output_test3 <- search_pv(query = query_test3,
                          api_key = 
                            PATENTSVIEW_API_KEY)
output_test3$query_results$total_patent_count
output_test3$data

# Nothing
output <- search_pv(query = qry_funs$eq(cpc_category = 'A01H6/823'))
output$query_results$total_patent_count
# Nothing
output <- search_pv(query = qry_funs$eq(cpc_subsection_id = 'A01H6/823'))
output$query_results$total_patent_count
# Something but small
output <- search_pv(query = qry_funs$eq(cpc_subgroup_id = 'A01H6/823'))
output$query_results$total_patent_count
output$data
# Timeout
output <- search_pv(query = qry_funs$contains(cpc_subgroup_id = 'A01H6/823'))
output$query_results$total_patent_count
output$data
# Nothing
output <- search_pv(query = qry_funs$eq(cpc_category = 'A01H6'))
output$query_results$total_patent_count
# Nothing
output <- search_pv(query = qry_funs$eq(cpc_subsection_id = 'A01H6'))
output$query_results$total_patent_count
# Nothing
output <- search_pv(query = qry_funs$eq(cpc_subgroup_id = 'A01H6'))
output$query_results$total_patent_count

query <- 
  with_qfuns(
    and(
      #eq(patent_year = 2007),
      eq(cpc_category = 'A01H6/823'))
    )

fields <- c(
  c("patent_number", "patent_year"),
  get_fields(endpoint = "patents", groups = c("assignees", "cpcs"))
)
output <- search_pv(query = query, #fields = fields, 
                    endpoint = 'cpc_subsections')

output$query_results$total_patent_count
pp$abstract[i] <- output$data$patents$patent_abstract[1]

query_v_3 <- 
  with_qfuns(
    and(
      gte(patent_date = "2007-03-01"),
      or(
        text_all(patent_title = "dog"),
        text_all(patent_abstract = "dog")
      ),
      eq(assingee_country = c("US", "CA"))
    )
  )
query_v_3
output <- search_pv(query = query_v3)
out <- search_pv(
  query = '{"_gte":{"patent_date":"2007-01-01"}}',
  endpoint = "patents"
)
