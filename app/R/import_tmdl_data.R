import_tmdl_data <- function() {
  library(rExpertQuery)
  library(dplyr)
  library(jsonlite)
  library(lubridate)
  library(httr2)
  
  # ---- helpers ----
  safe_read_json <- function(url, label = url) {
    tryCatch(
      jsonlite::fromJSON(url),
      error = function(e) {
        stop("Failed to read ", label, " (", url, "): ", conditionMessage(e), call. = FALSE)
      }
    )
  }
  
  safe_head_status <- function(url) {
    resp <- tryCatch(
      httr2::request(url) |>
        httr2::req_method("HEAD") |>
        httr2::req_perform(),
      error = function(e) stop("Request failed for ", url, ": ", conditionMessage(e), call. = FALSE)
    )
    httr2::resp_status(resp)
  }
  
  # ---- metadata / update timestamp ----
  base.url <- "https://cg-7343d0e5-571f-451f-971f-8aaaf971df7e.s3-us-gov-west-1.amazonaws.com/"
  nat.url  <- "national-downloads/"
  
  latest.json <- safe_read_json(paste0(base.url, nat.url, "latest.json"), "latest.json")
  folder.num <- latest.json$julian
  
  if (is.null(folder.num) || length(folder.num) != 1) {
    stop("latest.json did not contain a valid 'julian' value.", call. = FALSE)
  }
  
  data.url <- paste0(base.url, nat.url, folder.num, "/tmdl.csv.zip")
  status <- safe_head_status(data.url)
  if (status != 200) {
    stop("TMDL data file is unavailable. HTTP ", status, " for: ", data.url, call. = FALSE)
  }
  
  orig.df <- tryCatch(
    rExpertQuery::EQ_NationalExtract("tmdl"),
    error = function(e) stop("Failed to download TMDL data via EQ_NationalExtract: ", conditionMessage(e), call. = FALSE)
  )
  
  # ---- metrics ----
  orig.n <- nrow(orig.df)
  
  key_cols <- c(
    "region", "state", "actionAgency", "fiscalYearEstablished", "pollutant",
    "pollutantGroup", "addressedParameter", "actionId", "actionName",
    "assessmentUnitId", "assessmentUnitName", "planSummaryLink"
  )
  
  orig.nopoll.n <- orig.df %>%
    dplyr::select(all_of(key_cols)) %>%
    dplyr::distinct() %>%
    dplyr::filter(is.na(pollutant) | pollutant == "") %>%
    nrow()
  
  orig.noauid.n <- orig.df %>%
    dplyr::select(all_of(key_cols)) %>%
    dplyr::distinct() %>%
    dplyr::filter(is.na(assessmentUnitId) | assessmentUnitId == "") %>%
    nrow()
  
  orig.noauidpoll.n <- orig.df %>%
    dplyr::select(all_of(key_cols)) %>%
    dplyr::distinct() %>%
    dplyr::filter(
      is.na(assessmentUnitId) | assessmentUnitId == "" |
        is.na(pollutant) | pollutant == ""
    ) %>%
    nrow()
  
  orig.dups <- orig.df %>%
    dplyr::select(all_of(key_cols)) %>%
    dplyr::group_by(across(everything())) %>%
    dplyr::mutate(dup.count = dplyr::n()) %>%
    dplyr::filter(dup.count > 1)
  
  max.dups <- if (nrow(orig.dups) > 0) {
    orig.dups %>% dplyr::ungroup() %>% dplyr::distinct(dup.count) %>% dplyr::slice_max(dup.count) %>% dplyr::pull()
  } else {
    NA_integer_
  }
  
  min.dups <- if (nrow(orig.dups) > 0) {
    orig.dups %>% dplyr::ungroup() %>% dplyr::distinct(dup.count) %>% dplyr::slice_min(dup.count) %>% dplyr::pull()
  } else {
    NA_integer_
  }
  
  orig.dups.n <- nrow(orig.dups)
  
  orig.distinct.n <- orig.df %>%
    dplyr::select(all_of(key_cols)) %>%
    dplyr::distinct() %>%
    nrow()
  
  orig.dups.removed <- orig.dups.n - orig.distinct.n
  
  # ---- filtered data ----
  filt.df <- orig.df %>%
    dplyr::filter(
      !is.na(pollutant),
      pollutant != "",
      !is.na(assessmentUnitId),
      assessmentUnitId != ""
    ) %>%
    dplyr::select(all_of(key_cols)) %>%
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
  years_list <- seq(1995, max_year)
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
  
  filt.df.n <- nrow(filt.df)
  
  # ---- update timestamp ----
  update.df <- update.dates$details
  
  update.time <- update.df %>%
    dplyr::filter(name == "attains_app.profile_tmdl") %>%
    dplyr::pull(last_refresh_end_time) %>%
    lubridate::ymd_hms(quiet = TRUE)
  
  if (length(update.time) != 1 || is.na(update.time)) {
    stop("Could not read TMDL last_refresh_end_time from ready.json. TMDL data not updated.", call. = FALSE)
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