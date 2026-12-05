#===============================================================================
# MTA subway ridership: download once and save data/mta_hourly.rds
#===============================================================================
# Written with AI help (the API query, the download in pages).
# Why it is done this way:
#   - data.ny.gov answered "408 Request Timeout" even for one month summed on the server,
#     so it asks for 7 days at a time (and splits a request into single days if it still times out)
#   - it groups by the raw timestamp 
#   - year, weekday and hour are worked out in R
#   - each chunk is saved in data/mta_chunks/
# Result: one row per station complex x year x weekday x hour, with the riders (paid entries) summed.
# Subway only; fare evaders are not counted.

library(dplyr)

#-----------
# Settings
#-----------
MTA_YEARS <- 2020:2025
MTA_IDS <- c("2020-2024" = "wujg-7c2s", "2025" = "5wq4-mkjj")   # data.ny.gov dataset ids; 2026 is never asked for
MTA_CHUNK_DAYS  <- 7  # days per request
PATH_MTA <- "data/mta_hourly.rds"
PATH_MTA_CHUNKS <- "data/mta_chunks"
FORCE_MTA <- FALSE  # TRUE to download again
NYPD_BOROUGHS  <- c("BRONX", "BROOKLYN", "MANHATTAN", "QUEENS", "STATEN ISLAND") # to check the MTA names match

#--------------
# Functions
#--------------
# Which dataset holds each year
mta_id_for_year <- function(y) if (y <= 2024) MTA_IDS[["2020-2024"]] else MTA_IDS[["2025"]]

# Sends one SoQL query to data.ny.gov and reads the answer as a CSV
mta_read <- function(id, query) {
  url <- utils::URLencode(paste0("https://data.ny.gov/resource/", id, ".csv?", query))
  read.csv(url)
}

# Riders per station complex and hour, for the days from `from` up to `to` (not included)
mta_range_query <- function(from, to, limit = 50000, offset = 0) {
  paste0(
    "$select=station_complex_id, transit_timestamp, sum(ridership) AS riders",
    "&$where=transit_timestamp >= '", format(from), "T00:00:00' AND transit_timestamp < '", format(to), "T00:00:00'",
    "&$group=station_complex_id, transit_timestamp",
    "&$order=station_complex_id, transit_timestamp",
    "&$limit=", format(limit, scientific = FALSE),
    "&$offset=", format(offset, scientific = FALSE)
  )
}

# Downloads one range, page by page (a page has at most 50,000 rows)
mta_fetch_range <- function(id, from, to, page = 50000) {
  out <- list(); k <- 0
  repeat {
    d <- mta_read(id, mta_range_query(from, to, limit = page, offset = k * page))
    out[[length(out) + 1]] <- d
    if (nrow(d) < page) break
    k <- k + 1
  }
  do.call(rbind, out)
}

# Station names, borough and coordinates, from one weekday morning hour (all stations open)
mta_stations <- function() {
  q <- paste0(
    "$select=station_complex_id, station_complex, borough, latitude, longitude",
    "&$where=transit_timestamp = '2024-12-02T08:00:00'",
    "&$group=station_complex_id, station_complex, borough, latitude, longitude",
    "&$limit=5000")
  mta_read(MTA_IDS[["2020-2024"]], q)
}

# One chunk of days, saved in data/mta_chunks/<first day>.rds
# If the request times out, the same days are asked for one at a time
mta_chunk <- function(from, to) {
  f <- file.path(PATH_MTA_CHUNKS, paste0(format(from), ".rds"))
  if (file.exists(f) && !FORCE_MTA) return(readRDS(f))
  
  id <- mta_id_for_year(as.integer(format(from, "%Y")))
  d  <- tryCatch(mta_fetch_range(id, from, to), error = function(e) NULL)
  if (is.null(d)) {
    message("  timed out, trying one day at a time")
    one_day <- seq(from, to - 1, by = "day")
    d <- do.call(rbind, lapply(one_day, function(x) mta_fetch_range(id, x, x + 1)))
  }
  
  dir.create(PATH_MTA_CHUNKS, showWarnings = FALSE, recursive = TRUE)
  saveRDS(d, f)
  d
}

# Downloads all chunks, sums them into station x year x weekday x hour, adds the station details and saves
build_mta <- function() {
  old <- options(timeout = max(600, getOption("timeout"))); on.exit(options(old))
  
  # Chunks start again on 1 January each year, so no chunk mixes the two datasets
  starts <- do.call(c, lapply(MTA_YEARS, function(y) {
    seq(as.Date(sprintf("%d-01-01", y)), as.Date(sprintf("%d-12-31", y)), by = MTA_CHUNK_DAYS)
  }))
  ends <- pmin(starts + MTA_CHUNK_DAYS, as.Date(sprintf("%d-01-01", as.integer(format(starts, "%Y")) + 1)))
  
  chunks <- lapply(seq_along(starts), function(i) {
    message("MTA ", format(starts[i]), " (", i, " of ", length(starts), ")")
    mta_chunk(starts[i], ends[i])
  })
  raw <- do.call(rbind, chunks)
  
  # Year, weekday and hour from the timestamp text "2024-01-08T09:00:00.000"
  raw <- raw |> mutate(
    station_complex_id = as.character(station_complex_id),
    riders   = as.numeric(riders),
    year     = as.integer(substr(transit_timestamp, 1, 4)),
    hour     = as.integer(substr(transit_timestamp, 12, 13)),
    wday_num = as.integer(format(as.Date(substr(transit_timestamp, 1, 10)), "%u"))  # Monday = 1 ... Sunday = 7
  )
  
  stations <- mta_stations() |>
    mutate(station_complex_id = as.character(station_complex_id),
           borough   = toupper(borough),
           latitude  = as.numeric(latitude),
           longitude = as.numeric(longitude)) |>
    distinct(station_complex_id, .keep_all = TRUE)
  
  # Station complex x year x weekday x hour
  mta <- raw |>
    group_by(station_complex_id, year, wday_num, hour) |>
    summarise(riders = sum(riders, na.rm = TRUE), .groups = "drop") |>
    left_join(stations, by = "station_complex_id") |>
    as.data.frame()
  
  # Checks
  cat("\nMTA rows per year:\n"); print(mta |> count(year))
  empty <- starts[vapply(chunks, nrow, integer(1)) == 0]
  cat("MTA chunks with no data:", if (length(empty)) paste(format(empty), collapse = ", ") else "none", "\n")
  odd <- setdiff(unique(mta$borough), NYPD_BOROUGHS)
  cat("MTA borough values that do not match NYPD boro_nm:", if (length(odd)) paste(odd, collapse = ", ") else "none", "\n")
  cat("Station complexes without a name or coordinates:",
      sum(is.na(mta$latitude[!duplicated(mta$station_complex_id)])), "\n")
  saveRDS(mta, PATH_MTA)
  mta
}

#---------
# Run
#---------
if (file.exists(PATH_MTA) && !FORCE_MTA) {
  message(PATH_MTA, " already exists: nothing to download (set FORCE_MTA <- TRUE to rebuild it)")
} else {
  mta <- build_mta()
  head(mta)
}