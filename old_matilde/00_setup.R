#=============================================================
# 00_setup.R: shared setup for the plots
#=============================================================

# Every analysis script starts with:  source("R/00_setup.R")

# Contains:
#   1. Constants
#   2. Palette, theme, sizes and helpers for figures and plotly 
#   3. Data: cleans the NYPD file, joins the school calendar, and caches the results in data
#   4. MTA ridership: download, cache and join helpers

# It draws no figures and computes no findings.
# Written with AI help (data manipulation, palette and theme), as a combination of all our
# previously defined methods for cleanup


# This helps ensure all members of the group are using the same settings and colors
# to define the same concepts (also letter sizes, image dimensions, etc)
#===============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})

#==================================================================================================================
# 1. Constants 
#==================================================================================================================

YEARS <- 2020:2025
DATE_FROM <- as.Date("2020-01-01"); DATE_TO <- as.Date("2025-12-31")
ROUND_TIMES <- c("00:00:00", "12:00:00") 
TRANSIT_RULE <- "all"        
SPIKE_HOURS <- NULL         # fill from P1, then every "at spikes" plot uses it
MIN_N <- 50           # minimum cases behind a ratio (H2 used 50)
MAX_STATION_M <- 300          # max metres from a complaint to its MTA complex to discuss before P9
ALLOC_UNIT <- "precinct"  # to discuss before P10
REBUILD <- FALSE; FORCE_MTA <- FALSE

# Added to the spec's list:
LOAD_MTA  <- TRUE       
LOAD_FULL <- FALSE        # TRUE to also load the full nypd_clean.rds 
EXPECTED_ROWS <- 3386974      # rows in data/nypd_2020_2026.rds

# Captions
CAP_NYPD <- "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2020 to June 2026)"
CAP_CAL <- "School calendar: NYC Public Schools, 2019-20 to 2025-26 (schools.nyc.gov/calendar)"
CAP_MTA <- "Ridership: MTA Subway Hourly Ridership, 2020-2025 (data.ny.gov)"

# File paths
PATH_RAW  <- "data/nypd_2020_2026.rds"
PATH_CLEAN  <- "data/nypd_clean.rds"
PATH_TRANSIT <- "data/nypd_transit.rds"
PATH_DAYS <- "data/days_calendar.rds"
PATH_MTA <- "data/mta_hourly.rds"
PATH_CHECKS <- "data/setup_checks.rds"    # printed checks and the settings the cache was built with
PATH_CAL_CSV <- "docs/nyc_school_calendar.csv"


#===============================================================================
# 2. Palette->based on the course slides and practical classe (adapted with AI help).
#===============================================================================
NAVY        <- "#1B2A4A"   # comparison group in pairs, felony, top of the sequential ramp
BLUE        <- "#2E75B6"   # default single series, misdemeanor, low end of the diverging ramp
ORANGE      <- "#E8792F"   # the message / focus (lines and fills only)
ORANGE_TEXT <- "#A8501A"   # direct labels or annotations in the focus colour
LIGHT_BLUE  <- "#9DC3E6"   # violation
CONTEXT     <- "#CCCCCC"   # total, background series, "all other" (never grey60 next to orange)
SEQ_LOW     <- "#DCE6F0"   # low end of the count ramp
DIV_MID     <- "#F2F2F2"   # midpoint of the diverging ramp
DIV_HIGH    <- "#B85A1E"   # high end of the diverging ramp
REF_LINE    <- "#4D4D4D"   # thresholds and reference lines, always dashed
SPIKE_BAND  <- "#EDEDED"   # spike-hour band, behind the data
NA_COL      <- "#E5E5E5"   # missing values
TEXT        <- "#1A1A1A"   # titles and body
TEXT_2      <- "#595959"   # subtitle and caption

pal_severity <- c(FELONY = NAVY, MISDEMEANOR = BLUE, VIOLATION = LIGHT_BLUE)
pal_focus    <- c(focus = ORANGE, context = CONTEXT)   # comparison is only background
pal_pair     <- c(focus = ORANGE, other = NAVY)        # both groups matter
pal_three    <- c(ORANGE, NAVY, CONTEXT)               # at most 3 nominal groups

pal_borough <- c(MANHATTAN       = "#0072B2",
                 BRONX           = "#E69F00",
                 BROOKLYN        = "#56B4E9",
                 QUEENS          = "#CC79A7",
                 `STATEN ISLAND` = "#000000")

# Display labels (the data keeps the original upper-case values)
lab_severity <- c(FELONY = "Felony", MISDEMEANOR = "Misdemeanor", VIOLATION = "Violation")
lab_borough  <- c(BRONX = "Bronx", BROOKLYN = "Brooklyn", MANHATTAN = "Manhattan",
                  QUEENS = "Queens", `STATEN ISLAND` = "Staten Island")

# Scales
scale_fill_count <- function(...) {
  scale_fill_gradient(low = SEQ_LOW, high = NAVY, na.value = NA_COL, labels = scales::comma, ...)
}

# A diverging scale cannot show the side of a tile in greyscale:
# figures using it must also print the value in each tile, or mark the threshold.
scale_fill_ratio <- function(midpoint = 1, ...) {
  scale_fill_gradient2(low = BLUE, mid = DIV_MID, high = DIV_HIGH, midpoint = midpoint, na.value = NA_COL, ...)
}

# Shows the colours as seen normally, with the three colour-vision deficiencies, and in greyscale
check_palette <- function(cols) {
  colorspace::swatchplot(list(
    Normal    = unname(cols),
    Deutan    = colorspace::deutan(unname(cols)),
    Protan    = colorspace::protan(unname(cols)),
    Tritan    = colorspace::tritan(unname(cols)),
    Greyscale = colorspace::desaturate(unname(cols))
  ))
}

#==============================================================================
# 3. Theme, sizes and figure helpers 
#===============================================================================
# Size presets, in inches. base_size goes into theme_group().
SIZES <- list(
  col   = list(width = 3.5, height = 3.2, base = 10),   # IEEE one column
  wide  = list(width = 7.16, height = 3.2, base = 10),   # IEEE figure* (both columns)
  dash  = list(width = NA, height = NA, base = 14)    # Shiny renderPlot (res = 96), no file
)

# Text inside the plot (geom_text, annotate): size = TEXT_SIZE
TEXT_SIZE <- 8 / .pt

# Line widths
LW_FOCUS <- 0.9; LW_OTHER <- 0.6; LW_CONTEXT <- 0.5; LW_REF <- 0.4

theme_group <- function(base_size = 10) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      plot.title.position = "plot",
      plot.title = element_text(face = "bold", colour = TEXT),
      plot.subtitle = element_text(colour = TEXT_2),
      plot.caption  = element_text(colour = TEXT_2, hjust = 0),
      panel.grid.minor  = element_blank(),
      panel.grid.major  = element_line(colour = "grey92", linewidth = 0.25),
      axis.text  = element_text(colour = "#404040"),
      legend.position = "top",
      legend.justification = "left",
      strip.text = element_text(face = "bold", hjust = 0),
      plot.background = element_rect(fill = "white", colour = NA),
      plot.margin  = margin(4, 4, 4, 4, unit = "pt")
    )
}

# Hour axis: 0h, 3h, ..., 21h (by = 6 gives 0h, 6h, 12h, 18h)
scale_x_hour <- function(by = 3, ...) {
  scale_x_continuous(breaks = seq(0, 23, by), labels = function(x) paste0(x, "h"),
                     limits = c(-0.5, 23.5), expand = c(0, 0), ...)
}

# Grey band behind the spike hours, one rectangle per run of consecutive hours.
spike_band <- function(hours = SPIKE_HOURS) {
  if (is.null(hours)) {
    message("spike_band(): SPIKE_HOURS is not set yet, no band drawn")
    return(NULL)
  }
  hours <- sort(unique(hours))
  runs  <- split(hours, cumsum(c(1, diff(hours) != 1)))
  lapply(runs, function(r) {
    annotate("rect", xmin = min(r) - 0.5, xmax = max(r) + 0.5, ymin = -Inf, ymax = Inf, fill = SPIKE_BAND)
  })
}

# Reference lines
ref_hline <- function(y) geom_hline(yintercept = y, linetype = "dashed", colour = REF_LINE, linewidth = LW_REF)
ref_vline <- function(x) geom_vline(xintercept = x, linetype = "dashed", colour = REF_LINE, linewidth = LW_REF)

# Text for the plotly hover box
hover_text <- function(label, n, pct = NULL) {
  out <- paste0(label, "<br>n = ", scales::comma(n))
  if (!is.null(pct)) out <- paste0(out, "<br>", scales::percent(pct, accuracy = 0.1))
  out
}


# Breaks a long text into lines of at most `width` characters (for titles, subtitles and captions)
wrap_text <- function(x, width) paste(strwrap(x, width = width), collapse = "\n")

FIG <- list(
  P1  = "fig/04_transit/tr_hourly_share",
  P3  = "fig/02_exploration/02_rafa/hypothesis_revisited/class_vs_no_classes_percentage_public_transport",
  P2  = "fig/02_exploration/hypothesis_4/hypothesis/h4_test_4_hour_weekday",
  P4  = "fig/04_transit/tr_borough_hourly",
  P5  = "fig/02_exploration/02_rafa/hypothesis_revisited/where_borough",
  P6  = "fig/04_transit/tr_severity_spike_vs_rest",
  P8  = "fig/02_exploration/hypothesis_4/hypothesis/h4_test_3_station_ranking",
  P7  = "fig/04_transit/tr_top_offences_spike",
  P9  = "fig/04_transit/tr_station_per_rider",
  P10 = "fig/04_transit/tr_precinct_hour"
)

# Splits "fig/a/b/name" into folder and name. A name without a folder goes to `dir`.
split_fig_name <- function(name, dir) {
  if (grepl("/", name)) list(dir = dirname(name), name = basename(name)) else list(dir = dir, name = name)
}

# Saves a figure at its printed size.
save_fig <- function(p, name, size = "col", dir = "fig/04_transit") {
  if (!size %in% c("col", "wide")) stop("size must be 'col' or 'wide'")
  s  <- SIZES[[size]]
  fn <- split_fig_name(name, dir)
  
  dir.create(fn$dir, showWarnings = FALSE, recursive = TRUE)
  pdf_file <- file.path(fn$dir, paste0(fn$name, ".pdf"))
  png_file <- file.path(fn$dir, paste0(fn$name, ".png"))
  
  ok <- tryCatch({
    ggsave(pdf_file, p, width = s$width, height = s$height, units = "in", device = grDevices::cairo_pdf)
    TRUE
  }, error = function(e) FALSE)
  if (!ok) {
    message("cairo_pdf not available, saved with the standard pdf device")
    ggsave(pdf_file, p, width = s$width, height = s$height, units = "in", device = "pdf")
  }
  ggsave(png_file, p, width = s$width, height = s$height, units = "in", dpi = 300, bg = "white")
  invisible(c(pdf_file, png_file))
}

# Font for the browser
FONT_WEB <- "Arial, Helvetica, sans-serif"

# Replaces the font family "sans" everywhere inside a plotly object
replace_family <- function(x, from = "sans", to = FONT_WEB) {
  if (is.list(x)) {
    if (!is.null(x[["family"]]) && identical(x[["family"]], from)) x[["family"]] <- to
    x[] <- lapply(x, replace_family, from = from, to = to)
  }
  x
}

# ggplot -> plotly, showing only the `text` aesthetic in the hover box.
# Build the ggplot with theme_group(12) for the browser.
to_plotly <- function(p) {
  lab <- tryCatch(ggplot2::get_labs(p), error = function(e) p$labels)   # get_labs() in recent ggplot2
  title <- gsub("\n", " ", if (is.null(lab$title)) "" else lab$title)
  sub_lines <- if (is.null(lab$subtitle)) character(0) else strsplit(lab$subtitle, "\n")[[1]]
  caption <- if (is.null(lab$caption))  "" else gsub("\n", "<br>", lab$caption)
  
  # Space at the top: title + one line per subtitle line + room for the facet titles
  top <- 60 + 18 * length(sub_lines) + 40
  w <- ggplotly(p, tooltip = "text")
  w$x$layout <- replace_family(w$x$layout)
  w$x$data <- replace_family(w$x$data)
  w <- w |>
    layout(font   = list(family = FONT_WEB),
           title  = list(text = paste0("<b>", title, "</b>"), x = 0, xref = "paper", xanchor = "left",
                         y = 1, yref = "container", yanchor = "top", pad = list(t = 15)),
           legend = list(orientation = "v", x = 1.01, xanchor = "left", y = 1, yanchor = "top"),  # right side, clear of the text
           margin = list(t = top, b = 110))
  
  if (length(sub_lines)) {
    w <- w |> add_annotations(text = paste(sub_lines, collapse = "<br>"),
                              x = 0, y = 1, xref = "paper", yref = "paper",
                              xanchor = "left", yanchor = "bottom", yshift = 40, align = "left",
                              showarrow = FALSE, font = list(size = 12, color = TEXT_2, family = FONT_WEB))
  }
  if (nzchar(caption)) {
    w <- w |> add_annotations(text = caption, x = 0, y = 0, xref = "paper", yref = "paper",
                              xanchor = "left", yanchor = "top", yshift = -70, align = "left",
                              showarrow = FALSE, font = list(size = 11, color = TEXT_2, family = FONT_WEB))
  }
  w |> config(displaylogo = FALSE)
}

# Saves a plotly widget as one self-contained HTML file
save_widget <- function(w, name, dir = "fig/04_transit") {
  fn <- split_fig_name(name, dir)
  dir.create(fn$dir, showWarnings = FALSE, recursive = TRUE)
  out_file <- file.path(normalizePath(fn$dir), paste0(fn$name, "_interactive.html"))
  htmlwidgets::saveWidget(w, out_file, selfcontained = TRUE)
  unlink(sub("\\.html$", "_files", out_file), recursive = TRUE)
  invisible(out_file)
}

#===============================================================================
# 4. School calendar: same rule as R/02_rafa_hypothesis_revisited.R, part 0
#===============================================================================
build_days_calendar <- function() {
  cal <- read.csv(PATH_CAL_CSV)
  cal$start <- as.Date(cal$start)
  cal$end <- as.Date(cal$end)
  
  in_type <- function(dates, which_type) {
    p   <- cal[cal$type == which_type, ]
    hit <- rep(FALSE, length(dates))
    for (i in seq_len(nrow(p))) {
      hit <- hit | (dates >= p$start[i] & dates <= p$end[i])
    }
    hit
  }
  
  days <- data.frame(occurred_on = seq(DATE_FROM, DATE_TO, by = "day"))
  weekend <- format(days$occurred_on, "%u") %in% c("6", "7")
  
  days$school_day <- case_when(
    in_type(days$occurred_on, "covid") & weekend ~ "COVID weekend",
    in_type(days$occurred_on, "covid") ~ "COVID",
    weekend ~ "Weekend",
    in_type(days$occurred_on, "partial") ~ "Partial day",
    in_type(days$occurred_on, "break") ~ "Holiday/Recess",
    in_type(days$occurred_on, "remote_day") ~ "Holiday/Recess",
    in_type(days$occurred_on, "school_year") ~ "Classes",
    TRUE ~ "Summer Break"
  )
  
  # School year runs September to August, e.g. "2023-24"
  start_year <- as.integer(format(days$occurred_on, "%Y")) - (as.integer(format(days$occurred_on, "%m")) < 9)
  days$school_year_lbl <- paste0(start_year, "-", substr(start_year + 1, 3, 4))
  days$class_day <- days$school_day == "Classes"
  days
}

#===============================================================================
# 5. NYPD cleanup pipeline, cached in data/
#===============================================================================
build_nypd <- function() {
  checks <- list()
  
  #Read the raw file and check the row count
  nypd <- as.data.frame(readRDS(PATH_RAW))
  if (nrow(nypd) != EXPECTED_ROWS) {
    stop("Raw file has ", nrow(nypd), " rows, expected ", EXPECTED_ROWS, ". Is it the file from Moodle?")
  }
  checks$raw_rows <- nrow(nypd)
  
  #"(null)" -> NA in every character column (as R/01_clean.R)
  nypd <- nypd |> mutate(across(where(is.character), ~ na_if(.x, "(null)")))
  
  # Invalid age groups -> NA (as R/01_clean.R)
  valid_ages <- c("<18", "18-24", "25-44", "45-64", "65+", "UNKNOWN")
  nypd <- nypd |> mutate(
    vic_age_group  = if_else(vic_age_group  %in% valid_ages | is.na(vic_age_group),  vic_age_group,  NA_character_),
    susp_age_group = if_else(susp_age_group %in% valid_ages | is.na(susp_age_group), susp_age_group, NA_character_)
  )
  
  #new columns (hour is never overwritten)
  nypd <- nypd |> mutate(
    vic_is_person = vic_sex %in% c("M", "F", "U"),
    time_unknown  = cmplnt_fr_tm %in% ROUND_TIMES,
    hour_ok       = !is.na(hour) & !time_unknown,
    in_window     = !old_occurrence & !is.na(occurred_on) &
      as.Date(occurred_on) >= DATE_FROM & as.Date(occurred_on) <= DATE_TO,
    occ_year      = as.integer(format(as.Date(occurred_on), "%Y")),
    # most to least severe; display labels in lab_severity
    severity      = factor(law_cat_cd, levels = c("FELONY", "MISDEMEANOR", "VIOLATION"), ordered = TRUE),
    # alphabetical; display labels in lab_borough; NA stays NA
    borough       = factor(boro_nm, levels = c("BRONX", "BROOKLYN", "MANHATTAN", "QUEENS", "STATEN ISLAND")),
    is_transit    = grepl("TRANSIT|^BUS ", prem_typ_desc),           # H3 rule: subway and buses
    is_subway     = prem_typ_desc %in% "TRANSIT - NYC SUBWAY",       # H4 rule
    in_scope      = if (TRANSIT_RULE == "subway") is_subway else is_transit
  )
  
  # Calendar join on the occurrence date
  days <- build_days_calendar()
  nypd <- nypd |>
    mutate(occ_date_tmp = as.Date(occurred_on)) |>
    left_join(rename(days, occ_date_tmp = occurred_on), by = "occ_date_tmp") |>
    select(-occ_date_tmp)
  
  # Checks
  checks$in_window_rows  <- sum(nypd$in_window)
  checks$prem_transit    <- nypd |> filter(is_transit) |> count(prem_typ_desc, sort = TRUE)
  checks$prem_subway     <- nypd |> filter(is_subway)  |> count(prem_typ_desc, sort = TRUE)
  checks$juris_in_scope  <- nypd |> filter(in_window, in_scope) |> count(juris_desc, sort = TRUE)
  checks$time_unknown_in_scope <- mean(nypd$time_unknown[nypd$in_window & nypd$in_scope])
  checks$days_per_label  <- days |> count(school_day, sort = TRUE)
  
  #Save
  transit <- nypd |> filter(in_window, in_scope)
  checks$transit_rows <- nrow(transit)
  
  saveRDS(nypd, PATH_CLEAN)          # same name and content as before, columns added
  saveRDS(transit, PATH_TRANSIT)
  saveRDS(days, PATH_DAYS)
  
  # The settings the cache was built with: if they change, the cache is rebuilt
  checks$settings <- list(ROUND_TIMES = ROUND_TIMES, TRANSIT_RULE = TRANSIT_RULE,
                          DATE_FROM = DATE_FROM, DATE_TO = DATE_TO)
  checks$built_on <- Sys.time()
  saveRDS(checks, PATH_CHECKS)
  
  rm(nypd); gc()
  checks
}

print_setup_checks <- function(checks = readRDS(PATH_CHECKS)) {
  cat("\n 00_setup.R checks \n")
  cat("Cache built on:", format(checks$built_on), "\n")
  cat("Raw rows:", format(checks$raw_rows, big.mark = ","), "(expected", format(EXPECTED_ROWS, big.mark = ","), ")\n")
  cat("Rows in window (", format(DATE_FROM), "to", format(DATE_TO), "):", format(checks$in_window_rows, big.mark = ","), "\n")
  cat("Rows in nypd_transit.rds (TRANSIT_RULE =", checks$settings$TRANSIT_RULE, "):",
      format(checks$transit_rows, big.mark = ","), "\n")
  cat("\nPremises matched by the H3 rule (is_transit):\n");  print(head(checks$prem_transit, 30))
  cat("\nPremises matched by the H4 rule (is_subway):\n");   print(head(checks$prem_subway, 30))
  cat("\njuris_desc for in-scope rows:\n");                  print(head(checks$juris_in_scope, 30))
  cat("\nShare of in-scope rows with an unknown time (ROUND_TIMES):",
      scales::percent(checks$time_unknown_in_scope, accuracy = 0.1), "\n")
  cat("\nCalendar: days per school_day label,", format(DATE_FROM), "to", format(DATE_TO), "\n")
  print(checks$days_per_label)
}

# Rebuild only if a cache file is missing, REBUILD is TRUE, or the settings changed
cache_ok <- function() {
  if (REBUILD) return(FALSE)
  if (!all(file.exists(c(PATH_CLEAN, PATH_TRANSIT, PATH_DAYS, PATH_CHECKS)))) return(FALSE)
  s <- readRDS(PATH_CHECKS)$settings
  identical(s$ROUND_TIMES, ROUND_TIMES) && identical(s$TRANSIT_RULE, TRANSIT_RULE) &&
    identical(s$DATE_FROM, DATE_FROM) && identical(s$DATE_TO, DATE_TO)
}

# Spike flag: is_spike = hour known and in SPIKE_HOURS
add_spike <- function(df, hours = SPIKE_HOURS) {
  if (is.null(hours)) stop("set SPIKE_HOURS first (from P1)")
  df$is_spike <- df$hour_ok & df$hour %in% hours
  df
}

# Full data: only when a figure needs all complaints, e.g. the total behind transit
load_nypd_clean <- function() as.data.frame(readRDS(PATH_CLEAN))

#===============================================================================
# 6. MTA ridership-> written with AI help (the API query, the download in pages and the station matching)
#===============================================================================
MTA_IDS         <- c("2020-2024" = "wujg-7c2s", "2025" = "5wq4-mkjj")   
PATH_MTA_CHUNKS <- "data/mta_chunks"
MTA_YEARS       <- 2020:2025   
MTA_CHUNK_DAYS  <- 7           # days per request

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

# Step 1: small tests (run by hand: mta_test())
mta_test <- function() {
  old <- options(timeout = max(600, getOption("timeout"))); on.exit(options(old))
  from <- as.Date("2024-01-08")   # a Monday
  for (n in c(1, MTA_CHUNK_DAYS)) {
    cat("\n---", n, "day(s) from", format(from), "---\n")
    t0 <- Sys.time()
    d <- tryCatch(mta_fetch_range(MTA_IDS[["2020-2024"]], from, from + n),
                  error = function(e) { cat("Error:", conditionMessage(e), "\n"); NULL })
    if (!is.null(d)) { print(head(d, 3)); cat("Rows:", nrow(d), "\n") }
    cat("Seconds:", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "\n")
  }
  cat("\n--- Stations ---\n")
  s <- mta_stations()
  print(head(s, 3)); cat("Station complexes:", nrow(s), "\n")
}

# Step 2: one chunk of days, saved in data/mta_chunks/<first day>.rds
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

load_mta <- function() {
  if (file.exists(PATH_MTA) && !FORCE_MTA) return(as.data.frame(readRDS(PATH_MTA)))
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
  odd <- setdiff(unique(mta$borough), names(lab_borough))
  cat("MTA borough values that do not match NYPD boro_nm:", if (length(odd)) paste(odd, collapse = ", ") else "none", "\n")
  cat("Station complexes without a name or coordinates:",
      sum(is.na(mta$latitude[!duplicated(mta$station_complex_id)])), "\n")
  
  saveRDS(mta, PATH_MTA)
  mta
}

# borough x weekday x hour x year -> riders
riders_by_borough_hour <- function(years, mta_data = mta) {
  mta_data |>
    filter(year %in% years) |>
    group_by(borough, wday_num, hour, year) |>
    summarise(riders = sum(riders, na.rm = TRUE), .groups = "drop")
}

# Distance in metres between one point and many (haversine, Earth radius 6,371 km)
haversine_m <- function(lat1, lon1, lat2, lon2) {
  to_rad <- pi / 180
  dlat <- (lat2 - lat1) * to_rad
  dlon <- (lon2 - lon1) * to_rad
  a <- sin(dlat / 2)^2 + cos(lat1 * to_rad) * cos(lat2 * to_rad) * sin(dlon / 2)^2
  2 * 6371000 * asin(pmin(1, sqrt(a)))
}

# Nearest MTA station complex for each subway complaint with coordinates.
# Works on the unique latitude/longitude pairs; farther than max_m -> NA. Never matches on station_name text.
match_station <- function(df, max_m = MAX_STATION_M, mta_data = mta) {
  complexes <- mta_data |>
    distinct(station_complex_id, station_complex, latitude, longitude) |>
    filter(!is.na(latitude), !is.na(longitude)) |>
    distinct(station_complex_id, .keep_all = TRUE)
  
  pairs <- df |>
    filter(is_subway, !is.na(latitude), !is.na(longitude)) |>
    distinct(latitude, longitude)
  
  nearest <- vapply(seq_len(nrow(pairs)), function(i) {
    d <- haversine_m(pairs$latitude[i], pairs$longitude[i], complexes$latitude, complexes$longitude)
    j <- which.min(d)
    c(j, d[j])
  }, numeric(2))
  
  pairs$station_complex_id <- complexes$station_complex_id[nearest[1, ]]
  pairs$dist_m             <- nearest[2, ]
  pairs$station_complex_id[pairs$dist_m > max_m] <- NA
  
  cat("\nStation match: ", scales::percent(mean(!is.na(pairs$station_complex_id)), accuracy = 0.1),
      " of unique subway coordinates within ", max_m, " m\n", sep = "")
  print(summary(pairs$dist_m))
  
  df |> left_join(pairs, by = c("latitude", "longitude"))
}


#===============================================================================
# 7. Run: build or load the cache, then load the data used by the figures
#===============================================================================
if (!file.exists(PATH_RAW)) stop("Missing ", PATH_RAW, ". Put the Moodle file in data/ and run from the project root.")

if (cache_ok()) {
  message("00_setup.R: using the cached files in data/ (set REBUILD <- TRUE to rebuild)")
} else {
  message("00_setup.R: building the cache (takes a few minutes, only the first time) ...")
  print_setup_checks(build_nypd())
}

transit  <- as.data.frame(readRDS(PATH_TRANSIT)) # in_window & in_scope rows
days_cal <- as.data.frame(readRDS(PATH_DAYS)) # one row per day, 2020-2025
if (LOAD_FULL) nypd <- load_nypd_clean()
if (LOAD_MTA) {
  mta <- tryCatch(load_mta(), error = function(e) {
    warning("MTA not loaded: ", conditionMessage(e),
            "\nMonths already downloaded are kept in ", PATH_MTA_CHUNKS, "; source the setup again to continue.")
    NULL
  })
}

message("00_setup.R ready: `transit` (", format(nrow(transit), big.mark = ","), " rows), `days_cal`",
        if (LOAD_FULL) ", `nypd`" else "", if (LOAD_MTA) ", `mta`" else "",
        ". print_setup_checks() shows the checks again.")
