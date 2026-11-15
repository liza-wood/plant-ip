# ODP query syntax: https://data.uspto.gov/documents/documents/ODP-API-Query-Spec.pdf
library(jsonlite)
library(httr)

years <- 1976:2024
base_url  <- "https://api.uspto.gov/api/v1/patent/applications/search"
page_size <- 100   # ODP uses offset/limit paging rather than PatentsView's "after" cursor

# ODP stores CPC codes as e.g. "A01H   6/4684" (subclass, 3 spaces, main group), so the
# prefix wildcard has to include the escaped spaces. rx is a client-side safety check.
# To pull A01H6 only, delete the A01H5 entry.
cpc_groups <- list(
  A01H5 = list(q  = 'applicationMetaData.cpcClassificationBag:A01H\\ \\ \\ 5*',
               rx = "^A01H\\s*5/"),
  A01H6 = list(q  = 'applicationMetaData.cpcClassificationBag:A01H\\ \\ \\ 6*',
               rx = "^A01H\\s*6/")
)

# Parent fields pull in all their children
fields <- as.list(c("applicationNumberText", "applicationMetaData",
                    "assignmentBag", "recordAttorney"))

# ---- helpers ---------------------------------------------------------------

# Granted patents only: applications that were never granted have no grantDate,
# so a grantDate range excludes them
year_range <- function(y) list(list(field = "applicationMetaData.grantDate",
                                    valueFrom = paste0(y, "-01-01"),
                                    valueTo   = paste0(y, "-12-31")))

# One request, with backoff on 429. Returns NULL on 404 (= no matches for this query)
odp_request <- function(body, tries = 6) {
  for (i in seq_len(tries)) {
    resp <- POST(base_url,
                 add_headers("X-API-KEY" = ODP_KEY,
                             "Content-Type" = "application/json",
                             "Accept" = "application/json"),
                 body = toJSON(body, auto_unbox = TRUE, null = "null"),
                 encode = "raw")
    sc  <- status_code(resp)
    txt <- content(resp, "text", encoding = "UTF-8")
    if (sc == 429) { print("Rate limited, waiting"); Sys.sleep(30 * i); next }
    if (sc == 404) return(NULL)
    if (sc != 200) stop("HTTP ", sc, ": ", substr(txt, 1, 500))
    Sys.sleep(1)
    return(fromJSON(txt, simplifyMatrix = FALSE))
  }
  stop("Too many retries")
}

# Recursively collect every value stored under a given key name
find_key <- function(x, key) {
  out <- c()
  if (is.list(x)) {
    if (!is.null(names(x)) && key %in% names(x) && is.atomic(x[[key]]))
      out <- c(out, as.character(x[[key]]))
    for (el in x) out <- c(out, find_key(el, key))
  }
  unique(out)
}

# Reshape ODP records into the column layout the PatentsView code produced
tidy_wrapper <- function(w) {
  n  <- nrow(w)
  md <- w$applicationMetaData
  g  <- function(nm) if (!is.null(md) && nm %in% names(md)) md[[nm]] else rep(NA, n)
  gl <- function(d, nm) {
    v <- if (!is.null(d) && nm %in% names(d)) d[[nm]] else vector("list", n)
    lapply(v, function(e) if (is.null(e) || length(e) == 0) NA else e)
  }
  na_list <- function() rep(list(NA), n)
  
  out <- data.frame(
    patent_id       = g("patentNumber"),
    patent_date     = g("grantDate"),
    patent_title    = g("inventionTitle"),
    patent_abstract = NA_character_,          # not available in ODP
    stringsAsFactors = FALSE
  )
  out$cpc_current <- gl(md, "cpcClassificationBag")
  out$inventors   <- gl(md, "inventorBag")
  out$assignees   <- lapply(seq_len(n), function(i) {
    a <- find_key(w$assignmentBag[[i]], "assigneeNameText")
    if (length(a)) data.frame(assignee_name = a) else NA
  })
  out$application <- lapply(seq_len(n), function(i)
    data.frame(application_id = w$applicationNumberText[i],
               filing_date    = g("filingDate")[i]))
  out$examiners   <- lapply(g("examinerNameText"), function(e)
    if (is.na(e)) NA else data.frame(examiner_name = e))
  out$attorneys   <- lapply(seq_len(n), function(i) {
    a <- if (is.null(w$recordAttorney)) NULL
    else find_key(w$recordAttorney[i, ], "registrationNumber")
    if (length(a)) data.frame(attorney_registration_number = a) else NA
  })
  out$botanic                             <- na_list()   # not available in ODP
  out$gov_interest_statement              <- NA_character_
  out$gov_interest_contract_award_numbers <- na_list()
  out$gov_interest_organizations          <- na_list()
  out$app_type_code                       <- g("applicationTypeCode")  # UTL, PLT, ...
  # Safeguard: a granted patent always has a patent number
  out[!is.na(out$patent_id) & !is.na(out$patent_date), ]
}

has_group <- function(cpc_list, rx)
  vapply(cpc_list, function(x) any(grepl(rx, x)), logical(1))

# ---- Patents with the A01H6 or A01H5 CPC code (utility AND plant) ----------
# One query per group, results kept separate (a patent in both groups appears
# twice, once per query_source value). No de-duplication.

up_df <- data.frame()
for(j in 1:length(years)){
  print(paste("Querying", years[j]))
  for(grp in names(cpc_groups)){
    go = T
    offset <- 0
    while(go == T){
      body <- list(q = cpc_groups[[grp]]$q,
                   rangeFilters = year_range(years[j]),
                   fields = fields,
                   pagination = list(offset = offset, limit = page_size))
      response <- odp_request(body)
      w <- response$patentFileWrapperDataBag
      
      if(is.null(w) || is.null(nrow(w))){
        #If null, skip
        go = F
        next
      } else if (nrow(w) == page_size){
        offset <- offset + page_size
        print(paste("Next page"))
      } else {
        go = F
      }
      
      patents <- tidy_wrapper(w)
      patents <- patents[has_group(patents$cpc_current, cpc_groups[[grp]]$rx), ]
      patents$query_source <- grp
      
      up_df <- rbind(up_df, patents)
    }
  }
}

nrow(up_df)
table(up_df$query_source)
table(up_df$app_type_code)

# ---- All plant patents ------------------------------------------------------

pp_df <- data.frame()
for(j in 1:length(years)){
  go = T
  offset <- 0
  print(paste("Querying", years[j]))
  while(go == T){
    body <- list(filters = list(list(name  = "applicationMetaData.applicationTypeLabelName",
                                     value = list("Plant"))),
                 rangeFilters = year_range(years[j]),
                 fields = fields,
                 pagination = list(offset = offset, limit = page_size))
    response <- odp_request(body)
    w <- response$patentFileWrapperDataBag
    
    if(is.null(w) || is.null(nrow(w))){
      #If null, skip
      go = F
      next
    } else if (nrow(w) == page_size){
      offset <- offset + page_size
      print(paste("Next page"))
    } else {
      go = F
    }
    
    patents <- tidy_wrapper(w)
    patents$query_source <- "plant_all"
    
    pp_df <- rbind(pp_df, patents)
  }
}

nrow(pp_df)

# patent_type now comes from ODP's application type code, because the CPC pull
# (up_df) can contain plant patents too
type_from_code <- function(code) ifelse(code == "PLT", "plant",
                                        ifelse(code == "UTL", "utility", code))
pp_df <- pp_df[,colnames(up_df)]
up_df$patent_type <- type_from_code(up_df$app_type_code)
pp_df$patent_type <- type_from_code(pp_df$app_type_code)
uspto <- rbind(up_df, pp_df)

# There is some rubbish I have found in my cleaning (just really not plants), so if we remove those before we go too far
# rm_up <- c("10932426", "11642578", "10767267")
# uspto <- uspto[!(uspto$patent_id %in% rm_up),]

saveRDS(uspto, '~/OneDrive - University of Exeter/data/plant_ip/data_raw/uspto/odp/uspto_raw.RDS')