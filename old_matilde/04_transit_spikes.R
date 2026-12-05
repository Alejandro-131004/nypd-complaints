#============================================================================
# 04_transit_spikes.R: level 1 of the diagram
#   P1: hourly share of complaints, public transport vs all complaints        
#   P3: share of underage victims per hour, by type of day (Rafa's C2 figure) 
#============================================================================
# Structure (so the Shiny app can reuse it later):
#   1. Functions: prep_*() build the data of each plot from any (filtered) data frame,
#                 plot_*() draw the plot from that data and return it.
#   2. Run: uses the functions on the full data, prints the checks and saves the figures.
# Later the functions can move to R/plot_functions.R, and the app calls them with filtered data.

source("R/00_setup.R")

#===============
# 1. FUNCTIONS
#===============

#-------------------------------------------------------------------------------
# Check before choosing SPIKE_HOURS: are exact whole hours (e.g. 15:00:00)
# For each hour: complaints at minute :00 vs the average per minute in the other 59 minutes.
# A ratio far above the others means that whole hour is used as a default time, like 00:00 and 12:00.
check_whole_hours <- function(df) {
  df |>
    filter(!is.na(cmplnt_fr_tm), !is.na(hour)) |>
    mutate(on_the_hour = substr(cmplnt_fr_tm, 4, 8) == "00:00") |>
    group_by(hour) |>
    summarise(n_on_the_hour      = sum(on_the_hour),
              n_per_other_minute = round(sum(!on_the_hour) / 59, 1),
              .groups = "drop") |>
    mutate(ratio = round(n_on_the_hour / n_per_other_minute, 1))
}

#---------------------------------------------------------------------------------------------
# P1 data: share of complaints in each hour (hour_ok only), for transit and for all complaints
#---------------------------------------------------------------------------------------------
hour_share <- function(df, group_name) {
  df |>
    filter(hour_ok) |>
    count(hour, name = "n") |>
    right_join(data.frame(hour = 0:23), by = "hour") |>      # keep all 24 hours, even with no cases
    mutate(n     = ifelse(is.na(n), 0L, n),
           share = n / sum(n),
           group = group_name) |>
    arrange(hour)
}

prep_p1 <- function(transit_df, all_df) {
  d <- bind_rows(
    hour_share(transit_df, "Public transport"),
    hour_share(all_df,     "All complaints")
  )
  d$group <- factor(d$group, levels = c("Public transport", "All complaints"))
  d$hover <- hover_text(paste0(d$group, ", ", d$hour, "h"), d$n, d$share)   # plotly hover box
  d
}

#----------
# P1
#----------
plot_p1 <- function(p1_data, base_size = 10) {
  totals <- n_p1(p1_data)
  ggplot(p1_data, aes(x = hour, y = share, colour = group, group = group, linewidth = group, text = hover)) +
    spike_band() +                                                            
    ref_hline(1 / 24) +                                                
    geom_line() +
    geom_point(size = 1.4) +                                                 
    scale_colour_manual(values = c("Public transport" = pal_focus[["focus"]], "All complaints"   = pal_focus[["context"]])) +
    scale_linewidth_manual(values = c("Public transport" = LW_FOCUS, "All complaints"= LW_CONTEXT), guide = "none") +
    scale_x_hour() +                                                         
    scale_y_continuous(labels = scales::percent) +                           
    labs(
      title = wrap_text("Share of complaints per hour: public transport vs all complaints", 40),
      subtitle = paste0("Occurred in 2020-2025; times 00:00 and 12:00 left out.\n",
                        "Transit n = ", scales::comma(totals$n[totals$group == "Public transport"]),
                        "; all n = ", scales::comma(totals$n[totals$group == "All complaints"]), ".\n",
                        "Dashed line: even share (1/24 per hour)."),
      x = "Hour of occurrence", y = "Share of complaints", colour = NULL,
      caption = wrap_text(CAP_NYPD, 55)
    ) +
    theme_group(base_size)
}

#-------------------------------------------------------------------------------
# P3 data: share of underage victims per hour and type of day
#-------------------------------------------------------------------------------
# Same definitions as R/02_rafa_hypothesis_revisited.R: public transport victims with a valid age group.
# Differences: rows come from the setup (`transit`), and only hour_ok (00:00 and 12:00 left out).
P3_DAYS <- c("Classes", "Weekend", "Holiday/Recess", "Summer Break", "COVID")   # COVID weekend and partial days left out, as Rafa did

prep_p3 <- function(transit_df) {
  valid_ages <- c("<18", "18-24", "25-44", "45-64", "65+")
  d <- transit_df |>
    filter(hour_ok, vic_age_group %in% valid_ages, school_day %in% P3_DAYS) |>
    group_by(school_day, hour) |>
    summarise(n_all   = n(),
              n_minor = sum(vic_age_group == "<18"),
              .groups = "drop") |>
    complete(school_day, hour = 0:23, fill = list(n_all = 0L, n_minor = 0L)) |>
    mutate(share     = ifelse(n_all > 0, n_minor / n_all, NA_real_),
           class_day = school_day == "Classes",
           school_day = factor(school_day, levels = P3_DAYS))
  d$hover <- hover_text(paste0(d$school_day, ", ", d$hour, "h"), d$n_minor, d$share)  
  d
}

# P3 panels: one panel per type of day without classes, each with the class-day line repeated for comparison
prep_p3_panels <- function(p3_data) {
  no_class <- setdiff(levels(p3_data$school_day), "Classes")
  classes  <- p3_data |> filter(school_day == "Classes")
  bind_rows(lapply(no_class, function(day) {
    bind_rows(
      classes |> mutate(panel = day, day_type = "Classes"),
      p3_data |> filter(school_day == day) |> mutate(panel = day, day_type = "No classes")
    )
  })) |>
    mutate(panel    = factor(panel, levels = no_class),
           day_type = factor(day_type, levels = c("Classes", "No classes")))
}

# Totals for the subtitles (n behind the percentages)
n_p1 <- function(p1_data) p1_data |> group_by(group) |> summarise(n = sum(n), .groups = "drop")
n_p3 <- function(p3_data) p3_data |> group_by(school_day) |>
  summarise(victims = sum(n_all), underage = sum(n_minor), .groups = "drop")


#---------------
# P3 
#---------------
plot_p3 <- function(p3_panels, base_size = 10) {
  # Victims and underage victims per type of day 
  totals <- p3_panels |>
    distinct(school_day, hour, n_all, n_minor) |>
    group_by(school_day) |>
    summarise(victims = sum(n_all), underage = sum(n_minor), .groups = "drop")
  n_text <- paste0(totals$school_day, " ", scales::comma(totals$underage), collapse = "; ")
  ggplot(p3_panels, aes(x = hour, y = share, colour = day_type, group = day_type, linewidth = day_type, text = hover)) +
    spike_band() +
    geom_line() +
    geom_point(size = 1.4) +
    scale_colour_manual(values = c("Classes"    = pal_pair[["focus"]], "No classes" = pal_pair[["other"]])) +
    scale_linewidth_manual(values = c("Classes" = LW_FOCUS, "No classes" = LW_OTHER), guide = "none") +
    facet_wrap(~ panel, nrow = 1) +
    scale_x_hour(by=6) +
    scale_y_continuous(labels = scales::percent) +
    labs(
      title = "Share of underage victims per hour: class days vs days without classes",
      subtitle = paste0("Public transport victims with a known age group, 2020-2025 (times 00:00 and 12:00 left out).\n",
                        "Each panel compares class days with one type of day without classes.\n",
                        "Underage victims: ", n_text, "."),
      x = "Hour of occurrence", y = "Share of victims under 18", colour = NULL,
      caption = paste(CAP_NYPD, CAP_CAL, sep = "\n")
    ) +
    theme_group(base_size)
}

#==========
# 2. RUN
#==========
#-----------------------------------------------------
# Check of whole hours (before choosing SPIKE_HOURS)
#-----------------------------------------------------
minute_check <- check_whole_hours(transit)
print(minute_check, n = 24)

# Observed: in public transport, the exact minute :00 has about 7 to 9 times more complaints than an
# average minute of the same hour, in almost every hour. At 15h the ratio is 8.3, close to the hours around it,
# so 15:00 is not used as a default time. It only has the same rounding as the other whole hours.
# 12h and 0h do not stand out in transit either. So 15 can be part of SPIKE_HOURS, and ROUND_TIMES stays as it is.
#------
# P1
#------
nypd  <- load_nypd_clean() 
p1_data <- prep_p1(transit, filter(nypd, in_window))
rm(nypd); gc()

print(n_p1(p1_data))
head(p1_data)

p1 <- plot_p1(p1_data)
p1
save_fig(p1, FIG$P1, size = "col")
save_widget(to_plotly(plot_p1(p1_data, base_size = 12)), FIG$P1)

#------
# P3
#-------
p3_data <- prep_p3(transit)

print(n_p3(p3_data))
head(p3_data)

p3_panels <- prep_p3_panels(p3_data)

p3 <- plot_p3(p3_panels)
p3
save_fig(p3, FIG$P3, size = "wide")          # keeps the checkpoint 2 file name
save_widget(to_plotly(plot_p3(p3_panels, base_size = 12)), FIG$P3)
