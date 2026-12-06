source("R/04_setup.R")

# The goal here is to recreate the most important steps in my exploration, 
# more specifically re-tracing the trajectory that led me to discover that
# there is a higher incidence in both percentage and raw count of complaints
# in public transport settings at peak anomalous hours (defined as 6-9h and
# 13-17h), especially in days with classes



valid_ages <- names(pal_age)

young_tr <- nypd_tr |> filter(vic_age_group %in% valid_ages)

# creates boolean minor column
young_tr$minor <- young_tr$vic_age_group == "<18"



# ------------ Identifying the Problem --------------------- #

# 1. the first step was identifying counts of underage victims in public transport
# (total counts, across 2020-2025)

minor_counts <- young_tr |> filter(minor) |> count(hour)

minor_counts_plt <- ggplot(minor_counts, aes(x = hour, y = n)) +
  
  # this is used for that shade behind peak hours
  annotate("rect", xmin = SPIKE_START - 0.5, xmax = SPIKE_END + 0.5,
           ymin = -Inf, ymax = Inf, fill = SPIKE_BAND) +
  
  geom_line(colour = ORANGE) +
  geom_point(colour = ORANGE) +
  
  # ticks for highest peak hours, all hours gets too cluttered
  peak_axis(minor_counts, "n")   + 
  scale_y_continuous(labels = scales::comma, limits = c(0, NA)) +
  labs(title = "Underage Victims on Public Transport", 
       subtitle="(per time of day, totals 2020-2025)",
       x = "Hour of occurrence", y = "Underage victims")

minor_counts_plt

save_png(minor_counts_plt, FIG_WHEN, "1_underage_counts")


# 1.1 now the same thing, percentage-wise
minor_pct <- young_tr |> group_by(hour) |> summarise(percentage = mean(minor), 
            n_minor = sum(minor), n_all = n(), .groups = "drop")

minor_pct_plt <- ggplot(minor_pct, aes(x = hour, y = percentage)) +
  
  # again, shade (should I label?)
  annotate("rect", xmin = SPIKE_START - 0.5, xmax = SPIKE_END + 0.5,
           ymin = -Inf, ymax = Inf, fill = SPIKE_BAND) +
  
  geom_line(colour = ORANGE) +
  geom_point(colour = ORANGE) +
  
  # ticks for highest peak hours, all hours gets too cluttered
  peak_axis(minor_pct, "percentage") +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(title = "Underage Victims on Public Transport",
       subtitle = paste0("(per time of day, 2020-2025, n = ",
                  scales::comma(sum(minor_pct$n_minor)), " underage of ", 
                  scales::comma(sum(minor_pct$n_all)), " victims)"),
       
       x = "Time of Day", y = "Percentage of Underage Victims")

minor_pct_plt

save_png(minor_pct_plt, FIG_WHEN, "1_1_underage_percentage")


# ------------ Proof using Calendar ---------------- #

# I'm going to be discarding all plots that led to the interactive one for
# simplicity. This section is essentially copying my previous html
# and making it compliant with the course's color rules (culture, blindness, greyscale)

# I made COVID violet because even if colorblind people only see the blue in it,
# lightness is still enough to discern from other blues

# (COVID weekends and partial days are left out, as before)
minor_days <- young_tr |>
  filter(school_day %in% names(pal_day)) |> group_by(school_day, hour) |>
  summarise(n_all = n(), n_minor = sum(minor), percentage = n_minor / n_all, .groups = "drop")

# new pallette
minor_days$school_day <- factor(minor_days$school_day, levels = names(pal_day))

minor_days_plt <- ggplot(minor_days, aes(x = hour, y = percentage,
                                         colour = school_day, n = n_minor)) +
  # same shade as in 1 and 1.1
  annotate("rect", xmin = SPIKE_START - 0.5, xmax = SPIKE_END + 0.5,
           ymin = -Inf, ymax = Inf, fill = SPIKE_BAND) +
  geom_line() +
  geom_point() +
  scale_colour_manual(values = pal_day) +
  
  # every hour marked, there's room on screen (might need to change if in paper!)
  scale_x_hours +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  
  # plotly drops subtitles, so it goes inside the title and then html moves it down
  labs(title = paste0("Underage Victims on Public Transport, by Kind of Day",
                      "<br><sup>(per time of day, 2020-2025, n = ",
                      scales::comma(sum(minor_days$n_minor)), " underage victims)</sup>"),
       x = "Time of Day", y = "Percentage of Underage Victims", colour = "Kind of day")

minor_days_int <- ggplotly(minor_days_plt)

# Only Classes and Weekend on by default, the others are a click away on the legend.
# Function had to be adapted by claude, colors were not matching the lines
# upon being clicked (i believ due to the condition of pallette change?)

for (i in seq_along(minor_days_int$x$data)) {
  if (isTRUE(minor_days_int$x$data[[i]]$name %in% c("Holiday/Recess", "Summer Break", "COVID"))) {
    minor_days_int$x$data[[i]]$visible <- "legendonly"
  }
}

minor_days_int

save_html(minor_days_int, FIG_WHEN, "2_school_days", caption = CAP_NYPD_CAL)