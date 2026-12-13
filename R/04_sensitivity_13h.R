#===============================================================================
# 04_sensitivity_13h.R: do the article's numbers change without 13h?
#
# 13h fails the 1.5x rule (8.0% against 10.4%), but we keep it in the spike hours
# as a one-hour buffer before the afternoon peak. We chose that after seeing the
# curve, so this script prints the numbers the article reports for the spike hours,
# once with the window we use (6-9h and 13-17h) and once without 13h (6-9h and 14-17h).
# It draws nothing: run it and copy the numbers into Section III.
#
# The same rows and definitions as the scripts behind each number:
#   P6, felonies   04_offence_level.R (victims, all days)
#   P7             04_offence_level.R (all complaints, all days)
#   P4             04_where.R (victims, class days)
#   P5             app P5 (under-18 victims, class days)
#   map            04_density_map.R (under-18 victims, class days, real coordinates)
# P9 (Broadway Junction) is not repeated here: set SPIKE_START in 04_setup.R to
# c(6, 14), run the app, read P9, and set it back.
#===============================================================================
# Data manipulation written with AI help (Claude).
source("R/04_setup.R")

WINDOWS <- list("6-9h and 13-17h (used)" = SPIKE_HOURS,
                "6-9h and 14-17h (without 13h)" = setdiff(SPIKE_HOURS, 13))

# Default point in front of the precinct 115 station house (04_density_map.R)
DEFAULT_LAT <- 40.75657
DEFAULT_LON <- -73.87593

vic_tr <- nypd_tr |> filter(vic_age_group %in% names(pal_age), !is.na(hour))
all_tr <- nypd_tr |> filter(!is.na(hour))

# % of each group (spike hours / other hours) that meets a condition
pct_by_group <- function(df, cond) {
  df$cond <- cond
  as.data.frame(df |> group_by(grp) |>
                  summarise(n = n(), pct = round(100 * mean(cond), 1), .groups = "drop"))
}

for (w in names(WINDOWS)) {
  h <- WINDOWS[[w]]
  cat("\n==========", w, ":", length(h), "of 24 hours ==========\n")

  v <- vic_tr; v$grp <- ifelse(v$hour %in% h, "Spike hours", "Other hours")
  a <- all_tr; a$grp <- ifelse(a$hour %in% h, "Spike hours", "Other hours")

  # P6 (IV-B): share of each level, victims, all days
  cat("\nP6, % of each level (victims, all days):\n")
  print(as.data.frame(v |> filter(law_cat_cd %in% LEVEL) |> count(grp, law_cat_cd) |>
                        group_by(grp) |> mutate(pct = round(100 * n / sum(n), 1)) |> ungroup()))

  # IV-B: felonies at spike hours, against the share of all victims at spike hours
  fel <- v |> filter(law_cat_cd == "FELONY")
  cat("\nFelonies at spike hours:", sum(fel$grp == "Spike hours"), "of", nrow(fel),
      "=", round(100 * mean(fel$grp == "Spike hours"), 1), "%;",
      "all victims at spike hours:", round(100 * mean(v$grp == "Spike hours"), 1), "%;",
      "share of the 24 hours:", round(100 * length(h) / 24, 1), "%\n")

  # P7 (IV-B): fare evasion, all complaints, all days
  cat("\nP7, % fare evasion (all complaints, all days):\n")
  print(pct_by_group(a, a$pd_desc %in% "THEFT OF SERVICES, UNCLASSIFIE"))

  # P4 (IV-C, Fig. 3): Manhattan's share of victims, class days
  cl <- v |> filter(classes == "Classes", !is.na(boro_nm))
  cat("\nP4, % of victims in each borough (class days):\n")
  print(as.data.frame(cl |> count(grp, boro_nm) |> group_by(grp) |>
                        mutate(pct = round(100 * n / sum(n), 1)) |> ungroup()))

  # P5 (IV-C): under-18 victims by borough, class days
  u <- v |> filter(school_day == "Classes", vic_age_group == "<18", !is.na(boro_nm))
  cat("\nP5, % of under-18 victims in each borough (class days):\n")
  print(as.data.frame(u |> count(grp, boro_nm) |> group_by(grp) |>
                        mutate(pct = round(100 * n / sum(n), 1)) |> ungroup()))

  # Map (Section V): under-18 victims at spike hours of class days, real coordinates
  m <- v |> filter(grp == "Spike hours", classes == "Classes", vic_age_group == "<18",
                   !is.na(latitude), !is.na(longitude), latitude != 0,
                   !(round(latitude, 5) == DEFAULT_LAT & round(longitude, 5) == DEFAULT_LON))
  cat("\nMap: under-18 victims at spike hours of class days:", nrow(m),
      "; on a bus, at a bus stop or terminal:", round(100 * mean(grepl("^BUS", m$prem_typ_desc)), 1), "%\n")
}
