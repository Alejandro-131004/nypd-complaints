# Every script that starts with `source("R/04_setup.R")` runs this code

# It's centralized so each member of the group uses the same colors, sizes
# and clean data for their plots, ensuring the sugiyama sequence stays consistent


# ------------------ Listing Functions --------------------- #

# In order to keep color, letter size and image dimension consistent
# throughout all scripts, we use these constants

# (claude summary for convenience)

# Data (ready to use after sourcing this file)
#   nypd        clean dataset, all 3 386 974 rows
#   nypd_tr     public transport complaints 2020-2025, with school_day,
#               school_year, hour_group and classes already added
#   days        every day of 2020-2025 with its school_day and school_year
#   n_days      number of days per school_day (to get per-day rates)
#   mta         MTA riders per station complex, year, weekday and hour

# Folders for our figures (one per Sugiyama layer)
#   FIG_WHEN    under-18 spikes by hour, class days, every age group
#   FIG_LEVELS  each level across hours, which offences cause spikes
#   FIG_WHERE   concentration per borough, precinct and stations

# Colors (each one always means the same thing)
#   ORANGE      the hypothesis group (ORANGE_TEXT when it's text)
#   NAVY        the comparison
#   DARK_BLUE, BLUE, LIGHT_BLUE   more comparison groups, dark to light
#   CONTEXT     context, in grey
#   PURPLE      COVID period
#   SEQ_LOW, SEQ_HIGH   heatmaps, fewest to most
#   SPIKE_BAND  band behind the spike hours
#   REF_LINE    reference lines and thresholds (dashed)
#   TEXT, TEXT_2        titles / subtitles and captions

# Palettes (label your groups with these exact words)
#   pal_hours   Spike hours / Other hours
#   pal_classes Classes / No classes
#   pal_minor   Under 18 / 18 and over
#   pal_place   Public transport / All complaints (P11)
#   pal_day     the 5 kinds of day (interactive only)
#   pal_age     the 5 age groups (interactive only)
#   scale_fill_count    the fill for every heatmap
#   scale_x_hours       the hour axis for interactive hourly plots (every hour marked)

# Orders
#   LEVEL       FELONY, MISDEMEANOR, VIOLATION
#   BOROUGHS    the 5 boroughs, alphabetical

# Spike hours
#   SPIKE_START, SPIKE_END   start and end of each interval (6-9h and 13-17h)
#   SPIKE_HOURS              every hour inside them

# Sizes
#   COL_W, COL_H    one column
#   WIDE_W, WIDE_H  both columns
#   DPI, BASE_SIZE, TEXT_SIZE

# Citations
#   CAP_NYPD, CAP_CAL, CAP_MTA, CAP_NYPD_CAL, CAP_NYPD_MTA

# Functions
#   save_png(p, folder, name, wide = FALSE, caption = CAP_NYPD)
#   save_html(p, folder, name, caption = CAP_NYPD)
#   peak_axis(data, y)    hour axis for paper plots: usual ticks + the peak hour of each spike
#   peak_line(expected, y, expected_name, pal)   dashed line at PEAK_RATIO (1.5x) times the expected line

# Peak rule
#   PEAK_RATIO     1.5: a value is only a spike if it is at least 1.5x its expected value
#   NO_CLASS_DAYS  Weekend, Holiday/Recess, Summer Break: the expected value for days with classes

# For example:
#   source("R/04_setup.R")
#   p <- ggplot(nypd_tr, aes(x = hour, fill = hour_group)) +
#     geom_bar() +
#     scale_fill_manual(values = pal_hours)
#   save_png(p, FIG_WHEN, "1_hourly_counts")


# ----------- Loading Libraries & External Datasets ---------- # 


# We only use the libraries from class:
#  - dplyr and ggplot2 for the data and the plots
#  - plotly and htmlwidgets for the interactive plots and saving them (save_html)

library(dplyr)
library(ggplot2)
library(plotly)
library(htmlwidgets)

# The external datasets (school calendar and MTA ridership) are loaded
# at the end of this file, because they need the clean data and spike hours first



# --------- Directories Setup ---------- #

DATA_DIR   <- "data"
RAW_FILE   <- file.path(DATA_DIR, "nypd_2020_2026.rds") # original from Moodle, never modified
CLEAN_FILE <- file.path(DATA_DIR, "nypd_clean.rds") # written by our cleanup below
MTA_FILE   <- file.path(DATA_DIR, "mta_hourly.rds") # MTA ridership aggregate (explained in 04_download_mta.R)
CAL_FILE   <- "docs/nyc_school_calendar.csv" # school calendar, read only

# Figures are organized as Sugiyama layers
FIG_DIR <- "fig/04_transit"

# under-18 spikes by hour, class days, every age group
FIG_WHEN <- file.path(FIG_DIR, "when")

# each level across hours, which offences cause spikes
FIG_LEVELS <- file.path(FIG_DIR, "offence_level") 

# concentration per borough, precinct and stations
FIG_WHERE <- file.path(FIG_DIR, "where") 


# --------- Dataset Cleanup ---------- #

# Enable this to run our cleanup rationale
# We disable it to avoid constantly redoing what is already saved

REBUILD_CLEAN <- FALSE

# Hour rule (being tested):
#   TRUE:  each hour is the half hour on each side of it (15h = [14:30, 15:30[)
#   FALSE: the file's own hour (15h = [15:00, 15:59])
NEAREST_HOUR <- FALSE

# "Time unknown" rule (being tested):
#   TRUE:  00:00:00, 00:01:00 and 12:00:00 get hour NA (see ROUND_TIMES below)
#   FALSE: they keep the file's own hour
# After changing it, set REBUILD_CLEAN <- TRUE once (the checks below stop otherwise)
ROUND_TIMES_NA <- TRUE

# rationale:
#  - data/nypd_2020_2026.rds is not modified
#  - "(null)" -> NA 
#  - Age groups other than <18, 18-24, 25-44, 45-64, 65+, UNKNOWN -> NA
#  - if NEAREST_HOUR is TRUE, hour is rebuilt from cmplnt_fr_tm: each hour is the half hour on each side of it,
#    e.g. 15h = [14:30, 15:30[, so a time rounded to "15:00" sits in the middle of its hour.
#    For now there is no wrap to the next day: 00h = [00:00, 00:30[ and 23h = [22:30, 23:59]
#  - if ROUND_TIMES_NA is TRUE, times used as "time unknown" (00:00:00, 00:01:00, 12:00:00) -> hour NA
#  - No rows removed (3 386 974)
#  - data/nypd_clean.rds is written only when:
#    - it is missing or REBUILD_CLEAN is TRUE
#    - and if raw file has the right row size

n_expected <- 3386974
valid_ages <- c("<18", "18-24", "25-44", "45-64", "65+", "UNKNOWN")

# Recorded times far more common than their neighbours (docs/data_quality.txt, section 7):
# they stand for "time unknown", so they get no hour
ROUND_TIMES <- c("00:00:00", "00:01:00", "12:00:00")

# Claude helped setup these conditionals & error warnings

if (!file.exists("data/nypd_clean.rds") | REBUILD_CLEAN) {

  nypd <- readRDS("data/nypd_2020_2026.rds")
  nypd <- as.data.frame(nypd)

  if (nrow(nypd) != n_expected) {
    stop("The raw file has ", nrow(nypd), " rows, expected ", n_expected, ". Nothing was saved.")
  }

  # "(null)" -> NA
  nypd <- nypd |> mutate(across(where(is.character), ~na_if(.x, "(null)")))

  # Invalid age groups -> NA
  nypd <- nypd |> mutate(
    vic_age_group  = if_else(vic_age_group %in% valid_ages |
                               is.na(vic_age_group), vic_age_group, NA_character_),
    susp_age_group = if_else(susp_age_group %in% valid_ages |
                               is.na(susp_age_group), susp_age_group, NA_character_)
  )

  # Hours (created by adapting with Claude): the nearest hour of cmplnt_fr_tm ("HH:MM:SS"),
  # so minutes 30 and over go to the next hour (14:30 -> 15h), capped at 23h for now
  if (NEAREST_HOUR) {
    hh <- as.integer(substr(nypd$cmplnt_fr_tm, 1, 2))
    mm <- as.integer(substr(nypd$cmplnt_fr_tm, 4, 5))
    nypd$hour <- pmin(hh + (mm >= 30), 23L)
  }

  # "Time unknown" times -> hour NA (the row stays)
  if (ROUND_TIMES_NA) {
    nypd$hour[nypd$cmplnt_fr_tm %in% ROUND_TIMES] <- NA
  }

  saveRDS(nypd, "data/nypd_clean.rds")
  cat("Rebuilt data/nypd_clean.rds\n")

} else {

  nypd <- readRDS("data/nypd_clean.rds")
  nypd <- as.data.frame(nypd)
  cat("Loaded data/nypd_clean.rds\n")
}

# Checks: stop if the clean file does not follow the rules above
null_left <- sapply(nypd[sapply(nypd, is.character)], function(x) sum(x == "(null)", na.rm = TRUE))

if (nrow(nypd) != n_expected)                          stop("nypd_clean.rds does not have ", n_expected, " rows. Set REBUILD_CLEAN <- TRUE.")
if (sum(null_left) > 0)                                stop("nypd_clean.rds still has \"(null)\" text. Set REBUILD_CLEAN <- TRUE.")
if (!all(nypd$vic_age_group  %in% c(valid_ages, NA)))  stop("nypd_clean.rds has invalid victim ages. Set REBUILD_CLEAN <- TRUE.")
if (!all(nypd$susp_age_group %in% c(valid_ages, NA)))  stop("nypd_clean.rds has invalid suspect ages. Set REBUILD_CLEAN <- TRUE.")
# the 00:00, 00:01 and 12:00 rows tell which "time unknown" rule the file was built with
round_hours_na <- all(is.na(nypd$hour[nypd$cmplnt_fr_tm %in% ROUND_TIMES]))
if (round_hours_na != ROUND_TIMES_NA) stop("nypd_clean.rds was built with the other \"time unknown\" rule (ROUND_TIMES_NA). Set REBUILD_CLEAN <- TRUE.")

# a time like 14:45 tells which hour rule the file was built with (15h if NEAREST_HOUR, 14h if not)
if (any(nypd$hour[nypd$cmplnt_fr_tm %in% "14:45:00"] != ifelse(NEAREST_HOUR, 15, 14), na.rm = TRUE)) {
  stop("nypd_clean.rds was built with the other hour rule (NEAREST_HOUR). Set REBUILD_CLEAN <- TRUE.")
}

cat("nypd:", format(nrow(nypd), big.mark = ","), "rows,", ncol(nypd), "columns. Checks passed.\n")


# --------- Color Setup ---------- #

# Here, we decided to choose colors that respect the classes' rulesets:
# robust to color blindness, print in grayscale and color-cultural meanings

# First, we define specific colors for specific concepts to avoid confusion
# Then, boroughs, level and offences go on axes and heatmaps use grey

# We use this pallette because its lightness is far apart and thus works
# in greyscale print. We also avoid red and green for cultural meaning or color blindness.

ORANGE      <- "#E8792F"   # the hypothesis group
ORANGE_TEXT <- "#A8501A"   
NAVY        <- "#1B2A4A"   # the comparison
DARK_BLUE   <- "#1F4E79"
BLUE        <- "#2E75B6"
LIGHT_BLUE  <- "#9DC3E6"
CONTEXT     <- "#CCCCCC"
PURPLE      <- "#7B3294"   # COVID (lightness between NAVY and BLUE, far from LIGHT_BLUE)

SEQ_LOW     <- "#F2F2F2"   # fewest 
SEQ_HIGH    <- "#262626"   # most
SPIKE_BAND  <- "#EDEDED"   # band behind the spike hours
REF_LINE    <- "#4D4D4D"   # reference lines and thresholds
TEXT        <- "#1A1A1A"   # titles
TEXT_2      <- "#595959"   # subtitles and captions

# --------- Pallettes Setup ------------- #

pal_hours   <- c("Spike hours" = ORANGE, "Other hours" = NAVY)
pal_classes <- c("Classes"     = ORANGE, "No classes"  = NAVY)
pal_minor   <- c("Under 18"    = ORANGE, "18 and over" = NAVY)
pal_place   <- c("Public transport" = ORANGE, "All complaints" = NAVY)   # P11

# Interactive 1
pal_day <- c("Classes"        = ORANGE,
             "Weekend"        = NAVY,
             "Holiday/Recess" = BLUE,
             "Summer Break"   = LIGHT_BLUE,
             "COVID"          = PURPLE)

# Interactive 2
pal_age <- c("<18"   = ORANGE,
             "18-24" = NAVY,
             "25-44" = DARK_BLUE,
             "45-64" = BLUE,
             "65+"   = LIGHT_BLUE)

# Orders 
LEVEL <- c("FELONY", "MISDEMEANOR", "VIOLATION")   # most serious first
BOROUGHS <- c("BRONX", "BROOKLYN", "MANHATTAN", "QUEENS", "STATEN ISLAND")

# Heatmap fill, same in every heatmap (grey to avoid confusion in values)
scale_fill_count <- scale_fill_gradient(low = SEQ_LOW, high = SEQ_HIGH,
                                        na.value = "white", labels = scales::comma)

# Hour axis, same in every hourly plot: every hour marked (0 to 23)
scale_x_hours <- scale_x_continuous(breaks = 0:23)



# ------------- Sizes & Saving Conventions ---------------- #

# We also wanted a consistent way of saving our images across 4 people,
# so we asked claude to define these functions that do exactly that

# Sizes in inches = the size the figure is printed at (never shrunk in LaTeX)

# one column: LaTeX shrinks it to 3.5 in (83%), tick labels print at 8 pt, the minimum
# please don't touch this or it will go below threshold for twocolumn!
COL_W  <- 4.2;   COL_H  <- 3.5    
WIDE_W <- 7.16;  WIDE_H <- 3.5    # both columns
DPI    <- 300

# Letter size: tick labels stay at 9.6 pt (readable in print);
# titles are smaller so they don't crush a one-column figure.
# Title 12 pt bold; subtitle 9.6 pt; axis titles 10.8 pt; ticks 9.6 pt; caption 8.4 pt
BASE_SIZE <- 12
theme_set(
  theme_minimal(base_size = BASE_SIZE) +
    theme(
      plot.title.position   = "plot",   # title and caption use the full width
      plot.caption.position = "plot",
      plot.title    = element_text(size = rel(1), face = "bold"),
      plot.subtitle = element_text(size = rel(0.8), colour = TEXT_2),
      plot.caption  = element_text(size = rel(0.7), colour = TEXT_2, hjust = 0),
      axis.title    = element_text(size = rel(0.9)),
      panel.grid.minor = element_blank()
    )
)
TEXT_SIZE <- 0.8 * BASE_SIZE / .pt   # geom_text() / annotate(): same as tick labels

# Citations, split so each line fits one column at 9.6 pt
CAP_NYPD <- "Data: NYPD Complaint Data, NYC Open Data\n(complaints reported from January 2020 to June 2026)"
CAP_CAL  <- "School calendar: NYC Public Schools,\n2019-20 to 2025-26 (schools.nyc.gov/calendar)"
CAP_MTA  <- "Ridership: MTA Subway Hourly Ridership\n(2020-2024; Beginning 2025), data.ny.gov"

# Ready-made combinations
CAP_NYPD_CAL <- paste(CAP_NYPD, CAP_CAL, sep = "\n")
CAP_NYPD_MTA <- paste(CAP_NYPD, CAP_MTA, sep = "\n")

# save_png(): saves a ggplot as a PNG for the article, always with its citation
#   caption: CAP_NYPD (default), CAP_NYPD_CAL or CAP_NYPD_MTA
save_png <- function(p, folder, name, wide = FALSE, caption = CAP_NYPD) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  file <- file.path(folder, paste0(name, ".png"))

  p <- p + labs(caption = caption)

  if (wide) {
    ggsave(file, p, width = WIDE_W, height = WIDE_H, dpi = DPI, bg = "white")
  } else {
    ggsave(file, p, width = COL_W, height = COL_H, dpi = DPI, bg = "white")
  }
  cat("Saved", file, "\n")
}


# save_html(): saves one self-contained HTML, always with its citation
#   caption: CAP_NYPD (default), CAP_NYPD_CAL or CAP_NYPD_MTA
save_html <- function(p, folder, name, caption = CAP_NYPD) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  file <- file.path(folder, paste0(name, "_interactive.html"))

  if (!inherits(p, "htmlwidget")) p <- plotly::ggplotly(p)

  # ggplotly drops ggplot captions, so the citation is added as a note under the plot
  p <- plotly::add_annotations(p, text = gsub("\n", "<br>", caption),
                               x = 0, y = 0, xref = "paper", yref = "paper",
                               xanchor = "left", yanchor = "top", yshift = -60,
                               align = "left", showarrow = FALSE, inherit = FALSE,
                               font = list(size = 11, color = TEXT_2))
  p <- plotly::layout(p, margin = list(b = 150))

  htmlwidgets::saveWidget(p, file, selfcontained = TRUE)

  # saveWidget leaves a support folder behind; the HTML doesn't need it
  unlink(file.path(folder, paste0(name, "_interactive_files")), recursive = TRUE)
  cat("Saved", file, "\n")
}


# --------- Spike Hours ---------- #

# Spike windows: the peaks (7h, 15h) that pass the 1.5x rule (PEAK_RATIO, below), extended along
# the steep climb and fall around them (hours reached with a change of at least 2 points, a step
# set after seeing the curve). 13h fails the 1.5x rule but starts the afternoon climb.
# Checks: R/04_when_extras.R; numbers without 13h: R/04_sensitivity_13h.R (both with Claude's aid)
SPIKE_START <- c(6, 13)
SPIKE_END   <- c(9, 17)
SPIKE_HOURS <- c(SPIKE_START[1]:SPIKE_END[1], SPIKE_START[2]:SPIKE_END[2])


# Code below was made with claude and generalizes the peak identification
# across all different plots

# peak_axis(): hour axis for one-line hourly plots (paper
# The usual ticks (0, 5, 10, 15, 20) plus the highest hour of each spike
# interval (e.g. 7 and 15), with a dashed line from the axis up to each peak.
# A usual tick right next to a peak is dropped so the numbers don't touch.
#   data  one row per hour (a column called `hour`)
#   y     the column on the y axis, in quotes
# Use:  + peak_axis(minor_counts, "n")
#       + peak_axis(minor_pct, "percentage")
# Interactive plots keep scale_x_hours (every hour fits on screen).
peak_axis <- function(data, y) {

  # the highest hour inside each spike interval
  peak_hour  <- c()
  peak_value <- c()
  for (i in seq_along(SPIKE_START)) {
    inside     <- data[data$hour >= SPIKE_START[i] & data$hour <= SPIKE_END[i], ]
    top        <- which.max(inside[[y]])
    peak_hour  <- c(peak_hour,  inside$hour[top])
    peak_value <- c(peak_value, inside[[y]][top])
  }

  # the usual ticks, minus any that sit right next to a peak
  usual <- c(0, 5, 10, 15, 20)
  usual <- usual[!(usual %in% c(peak_hour - 1, peak_hour + 1))]

  list(
    # dashed line from the axis up to each peak
    annotate("segment", x = peak_hour, xend = peak_hour, y = -Inf, yend = peak_value,
             linetype = "dashed", colour = REF_LINE, linewidth = 0.4),
    # usual ticks plus the peak hours, all in the same style
    scale_x_continuous(breaks = sort(unique(c(usual, peak_hour))))
  )
}


# --------- Peak Rule (professor's suggestion) ---------- #

# The professor's feedback (PPA, given for H2): a value is only a spike when it is
# at least 1.5x its expected value


# Everyone uses PEAK_RATIO, so the rule is the same in every plot.
# A plot with a single line has nothing to compare with, so it gets no threshold.
PEAK_RATIO <- 1.5

# Days without classes, together, as the expected value for days with classes
# (COVID left out: schools were closed or hybrid, so it's neither)
NO_CLASS_DAYS <- c("Weekend", "Holiday/Recess", "Summer Break")

# peak_line(): adapted by claude from previous code

# Dashed line at PEAK_RATIO x the expected line, every hour,
# with its own legend entry (e.g. "1.5x days without classes").
# Wherever the tested line goes above it, that hour is a spike by the professor's rule.
# It also sets the plot's colours, so the plot doesn't need its own scale_colour_manual():
# the palette plus the dashed line in REF_LINE, all in one legend
# (a second legend would rename the plotly lines to "(Classes,1)").
#   expected       one row per hour: the line that gives the expected value
#   y              the column on the y axis, in quotes
#   expected_name  what the expected line is, for the legend
#   pal            the plot's palette (pal_day, pal_age...)
# Use:  + peak_line(no_class_minor, "percentage", "days without classes", pal_day)
peak_line <- function(expected, y, expected_name, pal) {

  # PEAK_RATIO x the expected value, at every hour
  expected$threshold <- PEAK_RATIO * expected[[y]]

  # its name in the legend
  label <- paste0(PEAK_RATIO, "x ", expected_name)
  expected$line <- label

  # the plot's palette plus the dashed line
  colours <- c(pal, setNames(REF_LINE, label))

  list(
    geom_line(data = expected, aes(x = hour, y = threshold, colour = line), inherit.aes = FALSE,
              linetype = "dashed", linewidth = 0.4),
    scale_colour_manual(values = colours, breaks = names(colours))
  )
}


# --------- External Datasets ---------- #

# Setup done by claude

# School calendar and MTA ridership have their own scripts (written with Claude).
# They run here, at the end, because they use the clean data and spike hours above.
source("R/04_calendar_setup.R")   # days, n_days, nypd_tr
source("R/04_download_mta.R")     # downloads data/mta_hourly.rds only if it is missing

# MTA: one row per station complex by year, weekday, hour, riders summed.
# wday_num: 1 = Monday ... 7 = Sunday
mta <- readRDS(MTA_FILE)
mta <- as.data.frame(mta)
