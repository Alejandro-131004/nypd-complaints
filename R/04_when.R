source("R/04_setup.R")


# TODO

# 1. perguntar se tamanhos estão ok assim
# 2. perguntar se vale a pena incluir MTA aqui
# 3. sugestões?
# 4. devo dar label à shade e fazer highlight nas horas dos peaks?
#    (por exemplo bold, laranja mais escuro, e label?)
# 5. vale a pena considerar também o pico do fim de semana em weighted aggregation?

# The goal here is to recreate the most important steps in my exploration, 
# more specifically re-tracing the trajectory that led me to discover that
# there is a higher incidence in both percentage and raw count of complaints
# in public transport settings at peak anomalous hours (defined as 6-9h and
# 13-17h), especially in days with classes



valid_ages <- names(pal_age)

# only complaints with an hour (the "time unknown" ones have hour NA, see 04_setup.R)
young_tr <- nypd_tr |> filter(vic_age_group %in% valid_ages, !is.na(hour))

# creates boolean minor column
young_tr$minor <- young_tr$vic_age_group == "<18"



# ------------ Identifying the Problem --------------------- 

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


# ------------ Proof using Calendar ---------------- 

# I'm going to be discarding all plots that led to the interactive one for
# simplicity. This section is essentially copying my previous html
# and making it compliant with the course's color rules (culture, blindness, greyscale)

# I made COVID violet because even if colorblind people only see the blue in it,
# lightness is still enough to discern from other blues


# 2. Interactive class day vs no class day html
# (COVID weekends and partial days are left out, as before)
minor_days <- young_tr |>
  filter(school_day %in% names(pal_day)) |> group_by(school_day, hour) |>
  summarise(n_all = n(), n_minor = sum(minor), percentage = n_minor / n_all, .groups = "drop")

# new pallette
minor_days$school_day <- factor(minor_days$school_day, levels = names(pal_day))

# percentage (hover %)
minor_days$percent <- scales::percent(minor_days$percentage, accuracy = 0.1)

# expected value for Classes: all days without classes together (see NO_CLASS_DAYS in setup)
no_class_minor <- young_tr |> filter(school_day %in% NO_CLASS_DAYS) |> group_by(hour) |>
  summarise(percentage = mean(minor), .groups = "drop")

minor_days_plt <- ggplot(minor_days, aes(x = hour, y = percentage, colour = school_day,
                                         group = school_day, percent = percent, n = n_minor)) +
  # same shade as in 1 and 1.1
  annotate("rect", xmin = SPIKE_START - 0.5, xmax = SPIKE_END + 0.5,
           ymin = -Inf, ymax = Inf, fill = SPIKE_BAND) +
  # spike rule: Classes is only a spike above 1.5x the days without classes
  # (stricter than the professor's 1.5x suggestion, see PEAK_RATIO in the setup)
  # (peak_line also sets the colours: pal_day plus the dashed line, in one legend)
  peak_line(no_class_minor, "percentage", "days without classes", pal_day) +
  geom_line() +
  geom_point() +
  
  # every hour marked, there's room on screen (might need to change if in paper!)
  scale_x_hours +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  
  # plotly drops subtitles, so it goes inside the title and then html moves it down
  labs(title = paste0("Underage Victims on Public Transport, by Kind of Day",
                      "<br><sup>(per time of day, 2020-2025, n = ",
                      scales::comma(sum(minor_days$n_minor)), " underage victims)</sup>"),
       x = "Time of Day", y = "Percentage of Underage Victims", colour = "Kind of day")

# hover shows the percent text instead of the raw y value
minor_days_int <- ggplotly(minor_days_plt, tooltip = c("colour", "x", "percent", "n"))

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


# 2.1. Now that we can clearly see anomalous hours are caused by that influx of people,
# let's check if this trend persists across all ages
ages_hours <- young_tr |> filter(school_day == "Classes") |> count(vic_age_group, hour) |>
  group_by(vic_age_group) |> mutate(percentage = n / sum(n)) |> ungroup()

# legend in the palette's order (<18 first) instead of the alphabet
ages_hours$vic_age_group <- factor(ages_hours$vic_age_group, levels = names(pal_age))

# percentage as % (hover)
ages_hours$percent <- scales::percent(ages_hours$percentage, accuracy = 0.1)

# expected value for under 18: all victims 18 and over together, on the same days
adult_hours <- young_tr |> filter(school_day == "Classes", !minor) |> count(hour) |>
  mutate(percentage = n / sum(n))

# group keeps one line per age group (text in aes would mess up the lines otherwise)
ages_hours_plt <- ggplot(ages_hours, aes(x = hour, y = percentage, colour = vic_age_group,
                                         group = vic_age_group, percent = percent, n = n)) +
  # spike rule: under 18 is only a spike above 1.5x the victims 18 and over
  # (stricter than the professor's 1.5x suggestion, see PEAK_RATIO in the setup)
  # (peak_line also sets the colours: pal_age plus the dashed line, in one legend)
  peak_line(adult_hours, "percentage", "victims 18 and over", pal_age) +
  geom_line() +
  geom_point() +
  scale_x_hours +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  # plotly drops subtitles, so the subtitle goes inside the title
  labs(title = paste0("Victims on Public Transport by Age Group, Days with Classes",
                      "<br><sup>(share of each group's victims per time of day, 2020-2025, n = ",
                      scales::comma(sum(ages_hours$n)), " victims)</sup>"),
       x = "Time of Day", y = "Percentage of the Group's Victims", colour = "Age group")

# hover shows the percent text instead of the raw y value
ages_hours_int <- ggplotly(ages_hours_plt, tooltip = c("colour", "x", "percent", "n"))

ages_hours_int

save_html(ages_hours_int, FIG_WHEN, "2_1_all_ages", caption = CAP_NYPD_CAL)


# As can be seen, although percentual incidence is much more noticeable on underage
# victims, all age groups overall follow the same issues.

# 2.2. Same as 2, but each line is all age groups together:
# first the share of each age group's victims at each hour (as in 2.1), per kind of day
ages_days <- young_tr |>
  filter(school_day %in% names(pal_day)) |> count(school_day, vic_age_group, hour) |>
  group_by(school_day, vic_age_group) |> mutate(percentage = n / sum(n)) |> ungroup()

# then the mean of the age groups, equal weights (every age group counts the same)
# divided by the 5 groups, so an hour where a group has no victims counts as 0
# (each line totals 100% over the day)
all_days <- ages_days |> group_by(school_day, hour) |>
  summarise(percentage = sum(percentage) / length(valid_ages), n = sum(n), .groups = "drop")

# new pallette
all_days$school_day <- factor(all_days$school_day, levels = names(pal_day))

# percentage (hover %)
all_days$percent <- scales::percent(all_days$percentage, accuracy = 0.1)

# expected value for Classes: the same mean of age groups, on all days without classes together
no_class_ages <- young_tr |> filter(school_day %in% NO_CLASS_DAYS) |> count(vic_age_group, hour) |>
  group_by(vic_age_group) |> mutate(percentage = n / sum(n)) |> ungroup()

no_class_mean <- no_class_ages |> group_by(hour) |>
  summarise(percentage = sum(percentage) / length(valid_ages), .groups = "drop")

all_days_plt <- ggplot(all_days, aes(x = hour, y = percentage, colour = school_day,
                                     group = school_day, percent = percent, n = n)) +
  annotate("rect", xmin = SPIKE_START - 0.5, xmax = SPIKE_END + 0.5,
           ymin = -Inf, ymax = Inf, fill = SPIKE_BAND) +
  # spike rule: Classes is only a spike above 1.5x the days without classes
  # (stricter than the professor's 1.5x suggestion, see PEAK_RATIO in the setup)
  # (peak_line also sets the colours: pal_day plus the dashed line, in one legend)
  peak_line(no_class_mean, "percentage", "days without classes", pal_day) +
  geom_line() +
  geom_point() +
  scale_x_hours +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(title = paste0("Victims on Public Transport, by Kind of Day",
                      "<br><sup>(mean of the age groups, per time of day, 2020-2025, n = ",
                      scales::comma(sum(all_days$n)), " victims)</sup>"),
       x = "Time of Day", y = "Percentage of Victims (mean of age groups)", colour = "Kind of day")

# hover shows the percent text instead of the raw y value
all_days_int <- ggplotly(all_days_plt, tooltip = c("colour", "x", "percent", "n"))

# Only Classes and Weekend on by default, the others are a click away on the legend
for (i in seq_along(all_days_int$x$data)) {
  if (isTRUE(all_days_int$x$data[[i]]$name %in% c("Holiday/Recess", "Summer Break", "COVID"))) {
    all_days_int$x$data[[i]]$visible <- "legendonly"
  }
}

all_days_int

save_html(all_days_int, FIG_WHEN, "2_2_all_ages_school_days", caption = CAP_NYPD_CAL)


# 2.2.1. Same as 2.2, but weighted: each age group counts as much as its proportion
# of all victims (say <18 is 10% of the victims, then its weight is 10%)
# (each line still totals 100% over the day)

# weight of each age group: its proportion of all victims, every kind of day together
age_weights <- young_tr |> filter(school_day %in% names(pal_day)) |>
  count(vic_age_group, name = "n_group") |> mutate(weight = n_group / sum(n_group))
age_weights

# weighted sum of the age groups' shares (same ages_days as in 2.2)
weighted_days <- left_join(ages_days, age_weights, by = "vic_age_group") |>
  group_by(school_day, hour) |>
  summarise(percentage = sum(percentage * weight), n = sum(n), .groups = "drop")

# new pallette
weighted_days$school_day <- factor(weighted_days$school_day, levels = names(pal_day))

# percentage (hover %)
weighted_days$percent <- scales::percent(weighted_days$percentage, accuracy = 0.1)

# expected value for Classes: the same weighted sum, on all days without classes together
# (no_class_ages comes from 2.2)
no_class_weighted <- left_join(no_class_ages, age_weights, by = "vic_age_group") |>
  group_by(hour) |> summarise(percentage = sum(percentage * weight), .groups = "drop")

weighted_days_plt <- ggplot(weighted_days, aes(x = hour, y = percentage, colour = school_day,
                                               group = school_day, percent = percent, n = n)) +
  annotate("rect", xmin = SPIKE_START - 0.5, xmax = SPIKE_END + 0.5,
           ymin = -Inf, ymax = Inf, fill = SPIKE_BAND) +
  # spike rule: Classes is only a spike above 1.5x the days without classes
  # (stricter than the professor's 1.5x suggestion, see PEAK_RATIO in the setup)
  # (peak_line also sets the colours: pal_day plus the dashed line, in one legend)
  peak_line(no_class_weighted, "percentage", "days without classes", pal_day) +
  geom_line() +
  geom_point() +
  scale_x_hours +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(title = paste0("Victims on Public Transport, by Kind of Day",
                      "<br><sup>(age groups weighted by their share of victims, per time of day, 2020-2025, n = ",
                      scales::comma(sum(weighted_days$n)), " victims)</sup>"),
       x = "Time of Day", y = "Percentage of Victims (weighted age groups)", colour = "Kind of day")

# hover shows the percent text instead of the raw y value
weighted_days_int <- ggplotly(weighted_days_plt, tooltip = c("colour", "x", "percent", "n"))

# Only Classes and Weekend on by default, the others are a click away on the legend
for (i in seq_along(weighted_days_int$x$data)) {
  if (isTRUE(weighted_days_int$x$data[[i]]$name %in% c("Holiday/Recess", "Summer Break", "COVID"))) {
    weighted_days_int$x$data[[i]]$visible <- "legendonly"
  }
}

weighted_days_int

save_html(weighted_days_int, FIG_WHEN, "2_2_1_all_ages_weighted", caption = CAP_NYPD_CAL)


# ---------------------- Specific Weekday Assessment ------------------ 


# This helps increase specificity and assess whether there is a specific
# day of the week with anomalous incidence

# Just as a side note, every weekday has about the same number of days
# in 2020-2025 (~313) so the totals can be fairly compared between days

# 3. All victims by weekday and time of day (totals 2020-2025)
week <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
young_tr$weekday <- week[as.integer(format(young_tr$occurred_on, "%u"))]

all_week <- young_tr |> count(weekday, hour)

# week order
all_week$weekday <- factor(all_week$weekday, levels = rev(week))

all_week_plt <- ggplot(all_week, aes(x = hour, y = weekday, fill = n)) +
  geom_tile(colour = "white") +
  
  # orange heatmap: custom (different from setup) due to specific issue
  scale_fill_gradient(low = "white", high = ORANGE_TEXT, labels = scales::comma) +
  
  # copying the tick rationale from plot 1
  peak_axis(minor_counts, "n")[[2]] +
  labs(title = "Victims on Public Transport, by Weekday",
       subtitle = paste0("(per time of day, totals 2020-2025, n = ",
                         scales::comma(sum(all_week$n)), " victims)"),
       x = "Time of Day", y = NULL, fill = "Victims") +
  theme(panel.grid = element_blank())

all_week_plt

save_png(all_week_plt, FIG_WHEN, "3_victims_weekday", wide = FALSE)



# ---------------- Result Assessment and Conclusion --------------- 

# The question was "When are victims on public transport at an anomalous risk
# (time of day, kind of day and weekday), and does it only affect underage victims?"


# The answer is:

# Percentages for non-class days now accompany the first peak closer, but the second
# peak remains a dominant issue: therefore, schooldays on the 13-17h interval remain
# anomalous times across all workdays (the "when" of the issue), with increased incidence 
# in underage victims.

# With the 1.5x rationale, it might not be possible to consider that this holds
# for all ages since on equal weights it barely passes, and it doesn't hold for the
# afternoon peak on proportion-weighted averages

# Additionally, there might be another case study on weekends when applying weighted
# average of all ages, during 1-6 am values show an increase vs when compared to all
# other day types, including classes (night out returning home I assume)

# note: actual peak for all ages slightly shifts from 7 to 8am, but irrelevant I think


# Extra: Adding victims with no age (fare evasion)

# 4. Same as 2.2, with a 6th group: the complaints with no person as victim.
# They have no age group: their victim is a business (vic_sex D) or the State (E),
# e.g. fare evasion (docs/data_quality.txt, section 9)
groups_tr <- nypd_tr |> filter(!is.na(hour), vic_age_group %in% valid_ages | vic_sex %in% c("D", "E"))
groups_tr$victim <- ifelse(groups_tr$vic_age_group %in% valid_ages, groups_tr$vic_age_group, "No person")

# first the share of each group's complaints at each hour, per kind of day (as in 2.2)
groups_days <- groups_tr |>
  filter(school_day %in% names(pal_day)) |> count(school_day, victim, hour) |>
  group_by(school_day, victim) |> mutate(percentage = n / sum(n)) |> ungroup()

# then the mean of the 6 groups, equal weights (every group counts the same)
# divided by the 6 groups, so an hour where a group has no complaints counts as 0
# (each line totals 100% over the day)
everyone_days <- groups_days |> group_by(school_day, hour) |>
  summarise(percentage = sum(percentage) / 6, n = sum(n), .groups = "drop")

# new pallette
everyone_days$school_day <- factor(everyone_days$school_day, levels = names(pal_day))

# percentage (hover %)
everyone_days$percent <- scales::percent(everyone_days$percentage, accuracy = 0.1)

# expected value for Classes: the same mean of the 6 groups, on all days without classes together
no_class_groups <- groups_tr |> filter(school_day %in% NO_CLASS_DAYS) |> count(victim, hour) |>
  group_by(victim) |> mutate(percentage = n / sum(n)) |> ungroup()

no_class_everyone <- no_class_groups |> group_by(hour) |>
  summarise(percentage = sum(percentage) / 6, .groups = "drop")

everyone_days_plt <- ggplot(everyone_days, aes(x = hour, y = percentage, colour = school_day,
                                               group = school_day, percent = percent, n = n)) +
  annotate("rect", xmin = SPIKE_START - 0.5, xmax = SPIKE_END + 0.5,
           ymin = -Inf, ymax = Inf, fill = SPIKE_BAND) +
  # spike rule: Classes is only a spike above 1.5x the days without classes
  peak_line(no_class_everyone, "percentage", "days without classes", pal_day) +
  geom_line() +
  geom_point() +
  scale_x_hours +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(title = paste0("Complaints on Public Transport, by Kind of Day",
                      "<br><sup>(mean of the 5 age groups and the no-person group, 2020-2025, n = ",
                      scales::comma(sum(everyone_days$n)), " complaints)</sup>"),
       x = "Time of Day", y = "Percentage of Complaints (mean of groups)", colour = "Kind of day")

# hover shows the percent text instead of the raw y value
everyone_days_int <- ggplotly(everyone_days_plt, tooltip = c("colour", "x", "percent", "n"))

# Only Classes and Weekend on by default, the others are a click away on the legend
for (i in seq_along(everyone_days_int$x$data)) {
  if (isTRUE(everyone_days_int$x$data[[i]]$name %in% c("Holiday/Recess", "Summer Break", "COVID"))) {
    everyone_days_int$x$data[[i]]$visible <- "legendonly"
  }
}

everyone_days_int

save_html(everyone_days_int, FIG_WHEN, "4_all_ages_no_person_school_days", caption = CAP_NYPD_CAL)
