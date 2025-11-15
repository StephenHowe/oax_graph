# Experiments
# howetowork
# 15 November 2025
# Version 1

# versions ------------------------------
# v1 20251115 - initial script

# packages ------------------------------
suppressPackageStartupMessages({
  library(dplyr)
  library(duckdb)
})

# db connection -------------------------
con <- dbConnect(duckdb())

# data ----------------------------------

# authors
authors <- dbGetQuery(
  con,
  "SELECT *
  FROM 
    read_json_auto('../../Data/openalex-snapshot/data/authors/*/*.gz') AS t
  LIMIT 10"
)

glimpse(authors)
names(authors$summary_stats)
names(authors$ids)
names(authors$last_known_institution)


list.dirs("../../Data/openalex-snapshot/data", recursive = FALSE)
