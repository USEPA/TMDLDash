# scripts/update_tmdl_data.R

message("Starting TMDL ETL...")

# ---- libraries ----
library(DBI)
library(RPostgres)
library(dplyr)
library(jsonlite)
library(lubridate)
library(httr2)
library(rExpertQuery)

# ---- source helper functions ----
source("app/R/import_tmdl_data.R")
source("app/R/refresh_data.R")

# ---- env vars ----
pwd <- Sys.getenv("PGPASSWORD_TMDL", unset = "")
if (pwd == "") stop("PGPASSWORD_TMDL is not set or is empty")

# ---- build/import all objects ----
objects <- import_tmdl_data()

# ---- build cleaning metrics list ----
cleaning_metrics <- list(
  orig.distinct.n = objects$orig.distinct.n,
  orig.dups.n = objects$orig.dups.n,
  orig.dups.removed = objects$orig.dups.removed,
  orig.n = objects$orig.n,
  orig.noauid.n = objects$orig.noauid.n,
  orig.nopoll.n = objects$orig.nopoll.n,
  orig.noauidpoll.n = objects$orig.noauidpoll.n,
  max.dups = objects$max.dups,
  min.dups = objects$min.dups,
  filt.df.n = objects$filt.df.n
)

# ---- write to DB ----
refresh_result <- refresh_data(
  addparameters_filter_pg   = objects$addparameters_filter_pg,
  addparameters_filter_poll = objects$addparameters_filter_poll,
  filt.df                   = objects$filt.df,
  parameters                = objects$parameters,
  pollutants_groups         = objects$pollutants_groups,
  states_regions            = objects$states_regions,
  act_agencies              = objects$act_agencies,
  categories                = objects$categories,
  max_year                  = objects$max_year,
  update.tmdls              = objects$update.tmdls,
  years_list                = objects$years_list,
  cleaning_metrics          = cleaning_metrics
)

message("Database refresh complete.")

# ---- write fallback .RData for the app ----
dir.create("app/data", recursive = TRUE, showWarnings = FALSE)

# assign list elements to real objects so save() can capture them
app_config <- refresh_result$config_df
filt.df <- objects$filt.df
states_regions <- objects$states_regions
addparameters_filter_poll <- objects$addparameters_filter_poll
addparameters_filter_pg <- objects$addparameters_filter_pg
pollutants_groups <- objects$pollutants_groups
parameters <- objects$parameters
max_year <- objects$max_year
years_list <- objects$years_list
categories <- objects$categories
update.tmdls <- objects$update.tmdls
act_agencies <- objects$act_agencies
orig.distinct.n <- objects$orig.distinct.n
orig.dups.n <- objects$orig.dups.n
orig.dups.removed <- objects$orig.dups.removed
orig.n <- objects$orig.n
orig.noauid.n <- objects$orig.noauid.n
orig.nopoll.n <- objects$orig.nopoll.n
orig.noauidpoll.n <- objects$orig.noauidpoll.n
max.dups <- objects$max.dups
min.dups <- objects$min.dups
filt.df.n <- objects$filt.df.n

save(
  filt.df,
  states_regions,
  addparameters_filter_poll,
  addparameters_filter_pg,
  pollutants_groups,
  parameters,
  max_year,
  years_list,
  categories,
  update.tmdls,
  act_agencies,
  orig.distinct.n,
  orig.dups.n,
  orig.dups.removed,
  orig.n,
  orig.noauid.n,
  orig.nopoll.n,
  orig.noauidpoll.n,
  max.dups,
  min.dups,
  filt.df.n,
  app_config,
  file = file.path("app/data", "EQ_data.RData")
)

message("Wrote fallback file: app/data/EQ_data.RData")
message("TMDL ETL complete.")