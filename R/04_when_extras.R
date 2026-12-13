# Numbers for the article (Sections III and IV-A). Written with Claude's aid.
source("R/04_setup.R")

young_tr <- nypd_tr |> filter(vic_age_group %in% names(pal_age), !is.na(hour))
young_tr$minor <- young_tr$vic_age_group == "<18"

# Section III: under-18 share on class days vs 1.5x days without classes, per hour
rule <- young_tr |>
  filter(school_day %in% c("Classes", NO_CLASS_DAYS)) |>
  group_by(hour) |>
  summarise(classes   = 100 * mean(minor[school_day == "Classes"]),
            threshold = 100 * PEAK_RATIO * mean(minor[school_day != "Classes"]),
            .groups = "drop") |>
  mutate(passes = classes >= threshold, across(c(classes, threshold), ~ round(.x, 1)))
print(as.data.frame(rule))

# Section III: slope rule, change in the class-day share from the hour before (window: at least 2 points)
slope <- young_tr |> filter(school_day == "Classes") |> group_by(hour) |>
  summarise(share = 100 * mean(minor), .groups = "drop") |> mutate(change = share - lag(share))
print(as.data.frame(slope), digits = 4)

# Section IV-A: H3 per school year, and again with one more under-18 victim without classes
h3 <- young_tr |>
  filter(hour %in% c(7, 15), !is.na(classes)) |>
  group_by(school_year) |>
  summarise(with        = mean(minor[classes == "Classes"]),
            without     = mean(minor[classes == "No classes"]),
            n_without   = sum(classes == "No classes"),
            u18_without = sum(minor[classes == "No classes"]),
            .groups = "drop") |>
  mutate(ratio = with / without,
         ratio_plus1 = with / ((u18_without + 1) / (n_without + 1)))
print(as.data.frame(h3), digits = 3)
cat("Pass 1.5x:", sum(h3$ratio > PEAK_RATIO), "of", nrow(h3),
    "| with one more victim:", sum(h3$ratio_plus1 > PEAK_RATIO), "\n")

# Section IV-A: under-18 victims per 100 days at 7h and 15h
days_n <- days |>
  filter(school_day %in% c("Classes", "Holiday/Recess", "Summer Break")) |>
  count(classes = ifelse(school_day == "Classes", "Classes", "No classes"), name = "n_days")

per_day <- young_tr |>
  filter(minor, hour %in% c(7, 15), !is.na(classes)) |>
  count(classes, hour) |>
  left_join(days_n, by = "classes") |>
  mutate(per_100_days = round(100 * n / n_days))
print(as.data.frame(per_day))

# Extra plot: all complaints vs public transport, share of each group's complaints per hour (P11)
hours <- bind_rows(
  nypd |> filter(report_year <= 2025, !old_occurrence, occurred_on >= DAYS_FROM,
                 occurred_on <= DAYS_TO, !is.na(hour)) |> count(hour) |> mutate(group = "All complaints"),
  nypd_tr |> filter(!is.na(hour)) |> count(hour) |> mutate(group = "Public transport")) |>
  group_by(group) |> mutate(share = n / sum(n)) |> ungroup()

p_hours <- ggplot(hours, aes(x = hour, y = share, colour = group)) +
  geom_line() + geom_point() +
  scale_colour_manual(values = pal_place) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Complaints by Hour",
       subtitle = "Public transport vs the whole city, 2020-2025",
       x = "Hour", y = "Share of the group's complaints", colour = NULL) +
  theme(legend.position = "top")
p_hours
save_png(p_hours, FIG_WHEN, "extra_all_vs_transit")

# Extra plot: subway riders (MTA) vs subway victims per hour, weekdays: does the crowd explain the victims? (P12)
subway_tr <- young_tr |> filter(prem_typ_desc == "TRANSIT - NYC SUBWAY", format(occurred_on, "%u") %in% 1:5)

crowd <- bind_rows(
  mta |> filter(wday_num <= 5) |> group_by(hour) |> summarise(n = sum(riders)) |> mutate(group = "Riders"),
  subway_tr |> count(hour) |> mutate(group = "Victims"),
  subway_tr |> filter(minor) |> count(hour) |> mutate(group = "Under-18 victims")) |>
  group_by(group) |> mutate(share = n / sum(n)) |> ungroup()

p_crowd <- ggplot(crowd, aes(x = hour, y = share, colour = group)) +
  geom_line() + geom_point() +
  scale_colour_manual(values = c("Riders" = CONTEXT, "Victims" = NAVY, "Under-18 victims" = ORANGE)) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Riders and Victims by Hour, Subway",
       subtitle = "Weekdays, 2020-2025",
       x = "Hour", y = "Share of the group's daily total", colour = NULL) +
  theme(legend.position = "top")
p_crowd
save_png(p_crowd, FIG_WHEN, "extra_riders_vs_victims", caption = CAP_NYPD_MTA)
