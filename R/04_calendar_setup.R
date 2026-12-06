# ------------------ School Calendar Setup --------------------- #

# Setup done by claude

# 04_setup.R runs this script at its end, so every script that starts with
# source("R/04_setup.R") already has these. Don't source this file on its own:
# it needs nypd, CAL_FILE and SPIKE_HOURS from 04_setup.R.

# It creates:
#   days     one row per day of 2020-2025, with its school_day label and school_year
#   n_days   number of days per school_day label (to turn counts into per-day rates)
#   nypd_tr  public transport complaints of 2020-2025, with school_day, school_year,
#            hour_group and classes already added

# Days compared (the calendar file itself covers 2019-09-05 to 2026-06-26)
DAYS_FROM <- as.Date("2020-01-01")
DAYS_TO   <- as.Date("2025-12-31")


# --------- School Calendar ---------- #

# docs/nyc_school_calendar.csv, built by hand from the NYC Public Schools
# calendar of each school year (source URL in every row).
# Every day of 2020-2025 gets one label:
#   Classes:        regular weekday with classes
#   Holiday/Recess: weekday without classes during the school year
#                   (holidays, recesses, Chancellor's Conference Days, remote days)
#   Summer Break:   weekday between the last and the first day of school
#   COVID:          weekday between 16 Mar 2020 and 12 Sep 2021 (closed, then hybrid)
#   Weekend:        Saturday or Sunday outside COVID
#   Left out of comparisons: COVID weekend, Partial day (only some grades off)
# The labels kept for comparisons are names(pal_day), in the palette's order.

cal <- read.csv(CAL_FILE)
cal$start <- as.Date(cal$start)
cal$end   <- as.Date(cal$end)

# TRUE for each date inside any period of the given type
in_type <- function(dates, which_type) {
  p   <- cal[cal$type == which_type, ]
  hit <- rep(FALSE, length(dates))
  for (i in seq_len(nrow(p))) {
    hit <- hit | (dates >= p$start[i] & dates <= p$end[i])
  }
  hit
}

days <- data.frame(occurred_on = seq(DAYS_FROM, DAYS_TO, by = "day"))
weekend <- format(days$occurred_on, "%u") %in% c("6", "7")

days$school_day <- case_when(
  in_type(days$occurred_on, "covid") & weekend ~ "COVID weekend",
  in_type(days$occurred_on, "covid")           ~ "COVID",
  weekend                                      ~ "Weekend",
  in_type(days$occurred_on, "partial")         ~ "Partial day",
  in_type(days$occurred_on, "break")           ~ "Holiday/Recess",
  in_type(days$occurred_on, "remote_day")      ~ "Holiday/Recess",
  in_type(days$occurred_on, "school_year")     ~ "Classes",
  TRUE                                         ~ "Summer Break"
)

# School year label (September to August), e.g. "2023-24"
start_year <- as.integer(format(days$occurred_on, "%Y")) -
  (as.integer(format(days$occurred_on, "%m")) < 9)
days$school_year <- paste0(start_year, "-", substr(start_year + 1, 3, 4))

# Days per label, to divide counts by (each label has a different number of days)
n_days <- days |> count(school_day, name = "n_days")


# --------- Public Transport Subset ---------- #

# The same rows for everyone (nypd itself stays untouched):
#   - public transport = subway and bus premises
#   - reported and occurred in 2020-2025, no old occurrences
nypd_tr <- nypd |>
  filter(grepl("TRANSIT|^BUS ", prem_typ_desc),
         report_year >= 2020, report_year <= 2025,
         !old_occurrence,
         occurred_on >= DAYS_FROM, occurred_on <= DAYS_TO)

nypd_tr <- left_join(nypd_tr, days, by = "occurred_on")

# Labels written exactly like the palettes of 04_setup.R:
#   hour_group (pal_hours):   Spike hours / Other hours
#   classes    (pal_classes): Classes / No classes, weekdays only.
#              No classes = Holiday/Recess + Summer Break, COVID left out
#              (the comparison used for H3). Other days get NA.
# complaints without an hour get NA (not "Other hours")
nypd_tr$hour_group <- ifelse(is.na(nypd_tr$hour), NA,
                             ifelse(nypd_tr$hour %in% SPIKE_HOURS, "Spike hours", "Other hours"))

nypd_tr$classes <- case_when(
  nypd_tr$school_day == "Classes"                             ~ "Classes",
  nypd_tr$school_day %in% c("Holiday/Recess", "Summer Break") ~ "No classes",
  TRUE                                                        ~ NA_character_
)

cat("Calendar:", paste(n_days$school_day, n_days$n_days, collapse = ", "), "days\n")
cat("nypd_tr:", format(nrow(nypd_tr), big.mark = ","), "public transport complaints, 2020-2025\n")
