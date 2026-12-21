import_tmdl_data <- function() {
  library(rExpertQuery)
  library(dplyr)
  library(jsonlite)
  library(lubridate)
  library(httr2)
  
  # ---- check response before downloading ----
  base.url <- "https://cg-7343d0e5-571f-451f-971f-8aaaf971df7e.s3-us-gov-west-1.amazonaws.com/"
  nat.url  <- "national-downloads/"
  
  latest.json <- jsonlite::fromJSON(paste0(base.url, nat.url, "latest.json"))
  folder.num <- latest.json$julian
  
  file <- "tmdl.csv"
  url <- paste0(base.url, nat.url, folder.num, "/", file, ".zip")
  
  check.api <- httr2::request(url) %>%
    httr2::req_perform() %>%
    httr2::resp_status()
  
  if (check.api != 200) {
    stop("Expert Query web services are not working. TMDL data not updated.")
  }
  
  # ---- import data ----
  orig.df <- rExpertQuery::EQ_NationalExtract("tmdl")
  
  # ---- metrics ----
  orig.n <- dim(orig.df)[1]
  
  orig.nopoll.n <- dim(
    orig.df %>%
      dplyr::select(region, state, actionAgency, fiscalYearEstablished, pollutant, pollutantGroup, addressedParameter,
                    actionId, actionName, assessmentUnitId, assessmentUnitName, planSummaryLink) %>%
      dplyr::distinct() %>%
      dplyr::filter(is.na(pollutant) | pollutant == "")
  )[1]
  
  orig.noauid.n <- dim(
    orig.df %>%
      dplyr::select(region, state, actionAgency, fiscalYearEstablished, pollutant, pollutantGroup, addressedParameter,
                    actionId, actionName, assessmentUnitId, assessmentUnitName, planSummaryLink) %>%
      dplyr::distinct() %>%
      dplyr::filter(is.na(assessmentUnitId) | assessmentUnitId == "")
  )[1]
  
  orig.noauidpoll.n <- dim(
    orig.df %>%
      dplyr::select(region, state, actionAgency, fiscalYearEstablished, pollutant, pollutantGroup, addressedParameter,
                    actionId, actionName, assessmentUnitId, assessmentUnitName, planSummaryLink) %>%
      dplyr::distinct() %>%
      dplyr::filter(
        is.na(assessmentUnitId) | assessmentUnitId == "" |
          is.na(pollutant) | pollutant == ""
      )
  )[1]
  
  orig.dups <- orig.df %>%
    dplyr::select(region, state, actionAgency, fiscalYearEstablished, pollutant, pollutantGroup, addressedParameter,
                  actionId, actionName, assessmentUnitId, assessmentUnitName, planSummaryLink) %>%
    dplyr::group_by(across(everything())) %>%
    dplyr::mutate(dup.count = dplyr::n()) %>%
    dplyr::filter(dup.count > 1)
  
  max.dups <- orig.dups %>%
    dplyr::ungroup() %>%
    dplyr::select(dup.count) %>%
    dplyr::distinct() %>%
    dplyr::slice_max(dup.count) %>%
    dplyr::pull()
  
  min.dups <- orig.dups %>%
    dplyr::ungroup() %>%
    dplyr::select(dup.count) %>%
    dplyr::distinct() %>%
    dplyr::slice_min(dup.count) %>%
    dplyr::pull()
  
  orig.dups.n <- dim(orig.dups)[1]
  
  orig.distinct.n <- dim(
    orig.df %>%
      dplyr::select(region, state, actionAgency, fiscalYearEstablished, pollutant, pollutantGroup, addressedParameter,
                    actionId, actionName, assessmentUnitId, assessmentUnitName, planSummaryLink) %>%
      dplyr::distinct()
  )[1]
  
  orig.dups.removed <- orig.dups.n - orig.distinct.n
  
  # ---- filtered data ----
  filt.df <- orig.df %>%
    dplyr::filter(
      !is.na(pollutant),
      pollutant != "",
      !is.na(assessmentUnitId),
      assessmentUnitId != ""
    ) %>%
    dplyr::select(region, state, actionAgency, fiscalYearEstablished, pollutant, pollutantGroup, addressedParameter,
                  actionId, actionName, assessmentUnitId, assessmentUnitName, planSummaryLink) %>%
    dplyr::distinct() %>%
    dplyr::mutate(fiscalYearEstablished = as.numeric(fiscalYearEstablished)) %>%
    dplyr::group_by(actionId, assessmentUnitId, pollutant) %>%
    dplyr::mutate(addressedParameters = paste(sort(unique(addressedParameter)), collapse = "; ")) %>%
    dplyr::ungroup() %>%
    dplyr::distinct()
  
  # ---- derived tables ----
  parameters <- filt.df %>%
    dplyr::select(addressedParameter, addressedParameters) %>%
    dplyr::distinct() %>%
    dplyr::arrange(addressedParameter)
  
  addparameters_filter_poll <- orig.df %>%
    dplyr::select(actionId, pollutant, pollutantGroup, addressedParameter) %>%
    dplyr::distinct() %>%
    dplyr::filter(
      !is.na(pollutant),
      pollutant != "",
      !is.na(addressedParameter),
      addressedParameter != ""
    ) %>%
    dplyr::group_by(actionId) %>%
    dplyr::mutate(addressedParameters = paste(sort(unique(addressedParameter)), collapse = "; ")) %>%
    dplyr::distinct() %>%
    dplyr::ungroup() %>%
    dplyr::select(-actionId) %>%
    dplyr::distinct() %>%
    dplyr::arrange(addressedParameter)
  
  addparameters_filter_pg <- orig.df %>%
    dplyr::select(pollutant, pollutantGroup, addressedParameter) %>%
    dplyr::distinct() %>%
    dplyr::filter(
      !is.na(pollutant),
      pollutant != "",
      !is.na(addressedParameter),
      addressedParameter != ""
    ) %>%
    dplyr::distinct() %>%
    dplyr::arrange(addressedParameter)
  
  states_regions <- filt.df %>%
    dplyr::select(state, region) %>%
    dplyr::distinct() %>%
    dplyr::arrange(region, state)
  
  pollutants_groups <- filt.df %>%
    dplyr::select(pollutant, pollutantGroup) %>%
    dplyr::distinct() %>%
    dplyr::arrange(pollutantGroup, pollutant)
  
  max_year <- as.numeric(format(Sys.Date(), "%Y"))
  years_list <- seq(1995, as.numeric(format(Sys.Date(), "%Y")))
  categories <- unique(pollutants_groups$pollutantGroup)
  
  actions <- filt.df %>%
    dplyr::select(actionName, state, region) %>%
    dplyr::distinct()
  
  act_agencies <- filt.df %>%
    dplyr::select(actionAgency) %>%
    dplyr::distinct() %>%
    dplyr::pull()
  
  aus <- filt.df %>%
    dplyr::select(assessmentUnitName, state, region) %>%
    dplyr::distinct()
  
  # reorder filt.df for app use
  filt.df <- filt.df %>%
    dplyr::select(
      region, state, actionAgency, fiscalYearEstablished, pollutant,
      pollutantGroup, addressedParameters, actionId, actionName,
      assessmentUnitId, assessmentUnitName, planSummaryLink
    ) %>%
    dplyr::distinct()
  
  filt.df.n <- dim(filt.df)[1]
  
  # ---- update timestamp ----
  update.base <- "https://cg-7343d0e5-571f-451f-971f-8aaaf971df7e.s3-us-gov-west-1.amazonaws.com/national-downloads/"
  update.dates <- jsonlite::fromJSON(paste0(update.base, folder.num, "/ready.json"))
  update.df <- update.dates$details
  
  # last_refresh_end_time is ISO 8601 with offset, e.g. "2026-11-27T20:48:15-05:00".
  # Parse the full timestamp (as.Date would drop the time), then show it in Eastern time.
  update.time <- update.df %>%
    dplyr::filter(name == "attains_app.profile_tmdl") %>%
    dplyr::pull(last_refresh_end_time) %>%
    lubridate::ymd_hms(quiet = TRUE)
  
  if (length(update.time) != 1 || is.na(update.time)) {
    stop("Could not read TMDL last_refresh_end_time from ready.json. TMDL data not updated.")
  }
  
  update.tmdls <- update.time %>%
    lubridate::with_tz(tzone = "America/New_York") %>%
    format("%B %d, %Y at %I:%M %p %Z")
  
  rm(update.base, update.dates, update.df, aus, actions, orig.df)
  
  list(
    filt.df = filt.df,
    states_regions = states_regions,
    addparameters_filter_poll = addparameters_filter_poll,
    addparameters_filter_pg = addparameters_filter_pg,
    pollutants_groups = pollutants_groups,
    parameters = parameters,
    max_year = max_year,
    years_list = years_list,
    categories = categories,
    update.tmdls = update.tmdls,
    act_agencies = act_agencies,
    orig.distinct.n = orig.distinct.n,
    orig.dups.n = orig.dups.n,
    orig.dups.removed = orig.dups.removed,
    orig.n = orig.n,
    orig.noauid.n = orig.noauid.n,
    orig.nopoll.n = orig.nopoll.n,
    orig.noauidpoll.n = orig.noauidpoll.n,
    max.dups = max.dups,
    min.dups = min.dups,
    filt.df.n = filt.df.n
  )
}