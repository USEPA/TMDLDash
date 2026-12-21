library(DBI)
library(RPostgres)
library(dplyr)

refresh_data <- function(
    addparameters_filter_pg,
    addparameters_filter_poll,
    filt.df,
    parameters,
    pollutants_groups,
    states_regions,
    act_agencies,
    categories,
    max_year,
    update.tmdls,
    years_list,
    cleaning_metrics
) {
  # ---- helpers ----
  as_df_safe <- function(x) {
    if (inherits(x, "data.table")) {
      return(as.data.frame(x))
    }
    as.data.frame(x)
  }
  
  make_config_rows <- function(name, values) {
    data.frame(
      config_name = name,
      config_value = as.character(values),
      stringsAsFactors = FALSE
    )
  }
  
  # ---- env vars ----
  pwd <- Sys.getenv("PGPASSWORD_TMDL")
  if (pwd == "") stop("PGPASSWORD_TMDL is not set or is empty")
  
  set.host <- Sys.getenv("PGHOST_TMDL")
  if (set.host == "") stop("PGHOST_TMDL is not set or is empty")
  
  set.port <- Sys.getenv("PGPORT_TMDL")
  if (set.port == "") stop("PGPORT_TMDL is not set or is empty")
  
  set.db <- Sys.getenv("PGDATABASE_TMDL")
  if (set.db == "") stop("PGDATABASE_TMDL is not set or is empty")
  
  set.user <- Sys.getenv("PGUSER_TMDL")
  if (set.user == "") stop("PGUSER_TMDL is not set or is empty")
  
  # ---- normalize inputs ----
  addparameters_filter_pg   <- as_df_safe(addparameters_filter_pg)
  addparameters_filter_poll  <- as_df_safe(addparameters_filter_poll)
  filt.df                    <- as_df_safe(filt.df)
  parameters                 <- as_df_safe(parameters)
  pollutants_groups          <- as_df_safe(pollutants_groups)
  states_regions             <- as_df_safe(states_regions)
  
  act_agencies <- unlist(act_agencies)
  categories   <- unlist(categories)
  years_list   <- unlist(years_list)
  
  # ---- config table ----
  config_df <- bind_rows(
    make_config_rows("max_year", max_year),
    make_config_rows("update.tmdls", update.tmdls),
    make_config_rows("act_agencies", act_agencies),
    make_config_rows("categories", categories),
    make_config_rows("years_list", years_list),
    make_config_rows("orig.distinct.n", cleaning_metrics$orig.distinct.n),
    make_config_rows("orig.dups.n", cleaning_metrics$orig.dups.n),
    make_config_rows("orig.dups.removed", cleaning_metrics$orig.dups.removed),
    make_config_rows("orig.n", cleaning_metrics$orig.n),
    make_config_rows("orig.noauid.n", cleaning_metrics$orig.noauid.n),
    make_config_rows("orig.nopoll.n", cleaning_metrics$orig.nopoll.n),
    make_config_rows("orig.noauidpoll.n", cleaning_metrics$orig.noauidpoll.n),
    make_config_rows("max.dups", cleaning_metrics$max.dups),
    make_config_rows("min.dups", cleaning_metrics$min.dups),
    make_config_rows("filt.df.n", cleaning_metrics$filt.df.n)
  )
  
  # ---- connect ----
  con <- DBI::dbConnect(
    RPostgres::Postgres(),
    host = set.host,
    port = set.port,
    dbname = set.db,
    user = set.user,
    password = pwd
  )
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  
  # ---- DB write in a transaction ----
  DBI::dbBegin(con)
  
  tryCatch({
    DBI::dbWriteTable(con, "addparameters_filter_pg", addparameters_filter_pg, overwrite = TRUE)
    DBI::dbWriteTable(con, "addparameters_filter_poll", addparameters_filter_poll, overwrite = TRUE)
    DBI::dbWriteTable(con, "filt.df", filt.df, overwrite = TRUE)
    DBI::dbWriteTable(con, "parameters", parameters, overwrite = TRUE)
    DBI::dbWriteTable(con, "pollutants_groups", pollutants_groups, overwrite = TRUE)
    DBI::dbWriteTable(con, "states_regions", states_regions, overwrite = TRUE)
    DBI::dbWriteTable(con, "app_config", config_df, overwrite = TRUE)
    
    DBI::dbCommit(con)
  }, error = function(e) {
    DBI::dbRollback(con)
    stop("Database refresh failed: ", e$message)
  })
  
  invisible(list(
    config_df = config_df
  ))
}