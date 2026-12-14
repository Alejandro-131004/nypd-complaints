#===============================================================================
# app.R: Shiny app, follows the Sugiyama diagram
#
# The menu is the diagram itself (left): click a box to open it.
#   - each plot has its own page. The arrows between plots are clicks: clicking a plot
#     opens the plot it leads to, filtered by what was clicked:
#       P1 -> P2   click an hour in P1: P2 opens with it outlined     (04_when.R)
#     P3 shows under 18, all ages, or all ages + no person as victim (a choice in P3: 04_when.R 2, 2.2, 4)
#       P6 -> P7   click a level in P6: P7 opens with its offences    (04_offence_level.R)
#       P4 -> P10  click a borough in P4: P10 opens with its precincts (02_rafa_hypothesis_revisited.R, 3.2)
#       P3 -> P5, P4 -> P5   P5 is P4 for the under-18 victims (the age of P3): half "when", half "where"
#       P5 -> P14  P14: each borough's share of the under-18 victims at 7h and 15h vs its share of all
#                  victims (02_rafa_hypothesis_revisited.R, 3.1), under P5, also half "when", half "where"
#       P8 -> P9   P8: each station's share of the victims at the spike hours vs other hours (04_where.R, W3);
#                  P9: its share of the spike-hour victims vs its share of the MTA riders (04_where.R, W4)
#     P13: density map of the spike-hour complaints and the MTA riders (04_density_map.R), bottom of "where";
#          choices: under 18 or all complaints, and subway, bus or all public transport
#     P1 -> P4, P6, P9: these plots use the spike hours found in P1 (SPIKE_START, SPIKE_END)
#   - P11 and P12 open the story with the crowd (04_when_extras.R, with Claude's aid): complaints by hour,
#     public transport vs the whole city, and subway riders vs victims by hour (MTA)
#   - P3 also shows all ages weighted (04_when.R, 2.2.1); P6 also shows each level across the day
#   - each "by" box points to the region of plots that goes deeper into it:
#       by time -> P1, P2, P3, P5, P14    by borough -> P4, P5, P14, P10, P13
#       by offence -> P6, P7         by station -> P8, P9
#   - a data box opens what it is and which plots use it; "Shiny app" opens the start page
#
# Each plot is the ggplot code of its script, unchanged, then to_plotly() (below).
# Additions for the app (hover text, the clicks) are marked "app:".
# To run it, from the project's folder: shiny::runApp("app")
#===============================================================================
# App structure, the diagram menu and the clicks between plots written with AI help (Claude).
library(shiny)

# runApp("app") starts inside app/: go back to the project's root, so the setup finds R/ and data/
if (basename(getwd()) == "app") setwd("..")
source("R/04_setup.R")


# ------------ Data: the same rows as the 04 scripts ------------

# Victims with a valid age group and a known hour (young_tr in 04_when.R, vic_tr in the others)
valid_ages <- names(pal_age)
young_tr <- nypd_tr |> filter(vic_age_group %in% valid_ages, !is.na(hour))
young_tr$minor <- young_tr$vic_age_group == "<18"

week <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
young_tr$weekday <- week[as.integer(format(young_tr$occurred_on, "%u"))]

# Every complaint with a known hour (P7, "all complaints")
all_tr <- nypd_tr |> filter(!is.na(hour))

# Days with classes, with borough and level (04_where.R)
class_tr <- young_tr |> filter(classes == "Classes")
class_tr$borough <- tools::toTitleCase(tolower(class_tr$boro_nm))
class_tr$level <- factor(class_tr$law_cat_cd, levels = LEVEL,
                         labels = c("Felony", "Misdemeanor", "Violation"))
pal_level <- c(Felony = NAVY, Misdemeanor = BLUE, Violation = LIGHT_BLUE)
spike_tr <- class_tr |> filter(hour_group == "Spike hours", !is.na(level))

# "6-9h and 13-17h", for the texts
SPIKE_TEXT <- paste0(SPIKE_START, "-", SPIKE_END, "h", collapse = " and ")


# ------------ ggplot -> plotly, without touching the script's ggplot ------------

# ggplotly() drops what is drawn up to -Inf/Inf (the spike band, the dashed lines of peak_axis()):
# here they stop at the edges of the panel instead, which looks the same.
# It also drops the subtitle: it goes under the title in <sup>, as in the scripts' html files.
to_plotly <- function(p, tooltip = "text", source = "A") {
  b <- ggplot_build(p)
  panel  <- b$layout$panel_params[[1]]                  # the axes' ranges, as ggplot draws them
  scales <- list(x = b$layout$panel_scales_x[[1]], y = b$layout$panel_scales_y[[1]])
  fixed  <- list()                                      # the axes whose range must stay as in ggplot

  for (i in seq_along(p$layers)) {
    d <- p$layers[[i]]$data
    if (!is.data.frame(d)) next
    changed <- FALSE
    for (a in c("x", "y")) {
      range <- panel[[paste0(a, ".range")]]
      lim   <- scales[[a]]$limits                       # e.g. limits = c(0, NA) in the script
      lo <- if (is.numeric(lim) && !is.na(lim[1])) max(range[1], lim[1]) else range[1]
      hi <- if (is.numeric(lim) && !is.na(lim[2])) min(range[2], lim[2]) else range[2]
      for (v in intersect(names(d), paste0(a, c("", "min", "max", "end")))) {
        if (!is.numeric(d[[v]]) || all(is.finite(d[[v]]))) next
        d[[v]][d[[v]] == -Inf] <- lo
        d[[v]][d[[v]] == Inf]  <- hi
        fixed[[a]] <- range
        changed <- TRUE
      }
    }
    # a copy of the layer, so the script's plot keeps its -Inf/Inf
    if (changed) {
      layer <- rlang::env_clone(p$layers[[i]])
      class(layer) <- class(p$layers[[i]])
      layer$data <- d
      p$layers[[i]] <- layer
    }
  }

  title <- gsub("\n", "<br>", p$labels$title)
  if (!is.null(p$labels$subtitle)) {
    title <- paste0(title, "<br><sup>", gsub("\n", "<br>", p$labels$subtitle), "</sup>")
  }
  p <- p + labs(title = title, subtitle = NULL)
  lines <- 1 + lengths(regmatches(title, gregexpr("<br>", title)))

  # the title starts at the left of the whole plot, as plot.title.position = "plot" in the setup
  w <- ggplotly(p, tooltip = tooltip, source = source) |>
    layout(margin = list(t = 30 + 18 * lines),
           title = list(x = 0.02, xref = "container", xanchor = "left")) |>
    config(displaylogo = FALSE)
  if (!is.null(fixed$x)) w <- layout(w, xaxis = list(range = fixed$x))
  if (!is.null(fixed$y)) w <- layout(w, yaxis = list(range = fixed$y))
  w
}


# ------------ P1. Hourly share (04_when.R, 1.1) ------------

minor_counts <- young_tr |> filter(minor) |> count(hour)   # 04_when.R, 1 (peak_axis of P2 uses it)

minor_pct <- young_tr |> group_by(hour) |> summarise(percentage = mean(minor),
             n_minor = sum(minor), n_all = n(), .groups = "drop")

minor_pct_plt <- ggplot(minor_pct, aes(x = hour, y = percentage)) +

  # this is used for that shade behind peak hours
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

# app: hover text (group = 1 keeps one line)
p1 <- minor_pct_plt +
  aes(group = 1, text = paste0(hour, "h: ", scales::percent(percentage, accuracy = 0.1), " under 18<br>(",
                               scales::comma(n_minor), " of ", scales::comma(n_all), " victims)"))


# ------------ P2. Hour x weekday (04_when.R, 3) ------------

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

# app: hover text, and the hour clicked in P1 outlined (NULL = none)
plot_p2 <- function(picked) {
  p <- all_week_plt + aes(text = paste0(weekday, ", ", hour, "h: ", scales::comma(n), " victims"))
  if (!is.null(picked)) {
    p <- p + annotate("rect", xmin = picked - 0.5, xmax = picked + 0.5, ymin = 0.5, ymax = 7.5,
                      fill = NA, colour = NAVY, linewidth = 1)
  }
  p
}


# ------------ P3. Class days (04_when.R, 2) ------------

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


# ------------ P3, all ages (04_when.R, 2.2) ------------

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
  # (the professor's 1.5x rule, see PEAK_RATIO in the setup)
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


# ------------ P3, all ages + no person as victim (04_when.R, 4) ------------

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

# ------------ P3, all ages weighted (04_when.R, 2.2.1) ------------

# 2.2.1. Same as 2.2, but weighted: each age group counts as much as its proportion
# of all victims (say <18 is 10% of the victims, then its weight is 10%)
# (each line still totals 100% over the day)

# weight of each age group: its proportion of all victims, every kind of day together
age_weights <- young_tr |> filter(school_day %in% names(pal_day)) |>
  count(vic_age_group, name = "n_group") |> mutate(weight = n_group / sum(n_group))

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
  peak_line(no_class_weighted, "percentage", "days without classes", pal_day) +
  geom_line() +
  geom_point() +
  scale_x_hours +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(title = paste0("Victims on Public Transport, by Kind of Day",
                      "<br><sup>(age groups weighted by their share of victims, per time of day, 2020-2025, n = ",
                      scales::comma(sum(weighted_days$n)), " victims)</sup>"),
       x = "Time of Day", y = "Percentage of Victims (weighted age groups)", colour = "Kind of day")


# The choices of P3 (app: the plots of 04_when.R 2, 2.2, 2.2.1 and 4)
P3_CHOICES <- c("Under 18" = "minor", "All ages" = "all",
                "All ages, weighted" = "weighted", "All ages + no person as victim" = "everyone")
p3_plots <- list(minor = minor_days_plt, all = all_days_plt,
                 weighted = weighted_days_plt, everyone = everyone_days_plt)


# ------------ P6. Severity (04_offence_level.R) ------------

prep_severity <- function(df) {
  d <- df |>
    filter(law_cat_cd %in% LEVEL) |>
    count(law_cat_cd, hour_group, name = "n") |>
    group_by(hour_group) |>
    mutate(share = n / sum(n)) |>
    ungroup() |>
    mutate(level = factor(law_cat_cd, levels = LEVEL, labels = c("Felony", "Misdemeanor", "Violation")))


  # Text for the plotly hover box
  d$hover <- paste0(d$hour_group, ", ", d$level,
                    "\nn = ", scales::comma(d$n),
                    "\n", scales::percent(d$share, accuracy = 0.1), " of the complaints in these hours")
  d
}

severity <- prep_severity(young_tr)

plot_severity <- function(severity) {
  ggplot(severity, aes(x = level, y = share, fill = hour_group, text = hover)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    scale_fill_manual(values = pal_hours) +
    scale_y_continuous(labels = scales::percent) +
    labs(title = "Spike hours: more misdemeanors, \nfewer felonies",
         subtitle = paste0("Victims on public transport, 2020-2025.\nSpike hours: ",
                           paste0(SPIKE_START, "-", SPIKE_END, "h", collapse = " and "), "."),
         x = NULL, y = "% of the complaints", fill = NULL) +
    theme(legend.position = c(1,1), legend.justification = c(1,1),legend.key.size = unit(0.35, "cm"), plot.title.position = "plot")
}

# app: key = the level that a click sends to P7
p6 <- plot_severity(severity) + aes(key = level)


# ------------ P6, across the day (04_offence_level.R, levels by hour) ------------

# For each level and hour:
#   n complaints
#   share_of_level share of that level's complaints that happen in this hour
#   share_in_hour  share of this hour's complaints that are of this level
levels_hour <- young_tr |>
  filter(law_cat_cd %in% LEVEL) |>
  count(law_cat_cd, hour, name = "n") |>
  tidyr::complete(law_cat_cd = LEVEL, hour = 0:23, fill = list(n = 0L)) |>
  group_by(law_cat_cd) |>
  mutate(share_of_level = n / sum(n)) |>
  group_by(hour) |>
  mutate(share_in_hour = n / sum(n)) |>
  ungroup() |>
  mutate(level = factor(law_cat_cd, levels = LEVEL, labels = c("Felony", "Misdemeanor", "Violation")))

# Text for the plotly hover box
levels_hour$hover <- paste0(levels_hour$level, ", ", levels_hour$hour, "h",
                            "<br>n = ", scales::comma(levels_hour$n),
                            "<br>", scales::percent(levels_hour$share_of_level, accuracy = 0.1), " of this level's complaints",
                            "<br>", scales::percent(levels_hour$share_in_hour, accuracy = 0.1), " of this hour's complaints")

# Totals per level, for the subtitle (n behind the percentages)
totals <- levels_hour |> group_by(level) |> summarise(n = sum(n), .groups = "drop")

p_levels <- ggplot(levels_hour, aes(x = hour, y = share_of_level, colour = level, group = level, text = hover)) +
  annotate("rect", xmin = SPIKE_START - 0.5, xmax = SPIKE_END + 0.5,
           ymin = 0, ymax = max(levels_hour$share_of_level) * 1.05, fill = SPIKE_BAND) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.4) +
  scale_colour_manual(values = c(Felony = NAVY, Misdemeanor = BLUE, Violation = LIGHT_BLUE)) +
  scale_x_continuous(breaks = seq(0, 21, 3), labels = function(x) paste0(x, "h")) +
  scale_y_continuous(limits = c(0, NA), labels = scales::percent) +
  labs(
    title = "Share of complaints by hour, within each severity category",
    subtitle = paste0("Victims on public transport, all days, 2020-2025. Shaded: spike hours.\n",
                      paste0(totals$level, " n = ", scales::comma(totals$n), collapse = "; ")),
    x = "Hour of the day", y = "% of the category's complaints", colour = NULL
  )

# app: key = the level that a click sends to P7 (as in P6)
p6_day <- p_levels + aes(key = level)


# ------------ P7. Top offences (04_offence_level.R) ------------

n_top_offences <- 6

# Readable names for the offences in the plot (pd_desc is cut at 30 characters)
short_names <- c(
  "THEFT OF SERVICES, UNCLASSIFIE" = "Theft of services (fare evasion)",
  "HARASSMENT,SUBD 3,4,5"          = "Harassment (subd. 3, 4, 5)",
  "HARASSMENT,SUBD 1,CIVILIAN"     = "Harassment (subd. 1, civilian)",
  "ASSAULT 3"                      = "Assault 3",
  "WEAPONS POSSESSION 3"           = "Weapons possession 3",
  "LARCENY,PETIT FROM OPEN AREAS," = "Petit larceny, open areas",
  "ASSAULT 2,1,UNCLASSIFIED"       = "Assault 2 and 1",
  "CONTROLLED SUBSTANCE, POSSESSI" = "Controlled substance, possession",
  "CRIMINAL MISCHIEF 4TH, GRAFFIT" = "Criminal mischief 4th, graffiti",
  "N.Y.C. TRANSIT AUTH. R&R"       = "Transit rules (NYC Transit R&R)",
  "SEXUAL ABUSE 3,2"               = "Sexual abuse 3 and 2"
)

prep_offences <- function(df, n_top = n_top_offences) {
  d <- df |>
    filter(!is.na(pd_desc)) |>
    count(pd_desc, hour_group, name = "n") |>
    group_by(hour_group) |>
    mutate(share = n / sum(n)) |>
    ungroup()

  # The most common offences in public transport
  top <- d |>
    group_by(pd_desc) |>
    summarise(total = sum(n), .groups = "drop") |>
    arrange(desc(total)) |>
    slice_head(n = n_top)

  # Keep only those, add the ratio and a readable name
  # app: sum() gives 0 when an offence has no complaints in one group of hours
  # (possible once P6 keeps only one level)
  d <- d |>
    filter(pd_desc %in% top$pd_desc) |>
    group_by(pd_desc) |>
    mutate(ratio = sum(share[hour_group == "Spike hours"]) / sum(share[hour_group == "Other hours"])) |>
    ungroup() |>
    mutate(offence = ifelse(pd_desc %in% names(short_names),
                            unname(short_names[pd_desc]),
                            tools::toTitleCase(tolower(pd_desc))))

  # Text for the plotly hover box
  d$hover <- paste0(d$offence, ", ", d$hour_group,
                    "\nn = ", scales::comma(d$n),
                    "\n", scales::percent(d$share, accuracy = 0.1), " of the complaints in these hours",
                    "\n", round(d$ratio, 2), " times as common in the spike hours")
  d
}

plot_offences <- function(offences, title, who) {
  ggplot(offences, aes(x = share, y = reorder(offence, ratio), fill = hour_group, text = hover)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    scale_fill_manual(values = pal_hours) +
    scale_x_continuous(labels = scales::percent) +
    labs(title = title,
         subtitle = paste0(who, ", 2020-2025. The ", n_top_offences, " most common offences,\n",
                           "from the most over-represented in the spike hours to the least."),
         x = "% of the complaints in each group of hours", y = NULL, fill = NULL) +
    theme(legend.position = "top") +
    guides(fill = guide_legend(reverse = TRUE))
}

# who: "victims" or "all" (the two versions of the script); level: the level clicked in P6 (NULL = all)
plot_p7 <- function(who, level) {
  if (who == "victims") {
    df <- young_tr
    title <- "The most common offences against victims,\nspike hours vs other hours"
    who_text <- "Victims on public transport"
  } else {
    df <- all_tr
    title <- "Fare evasion accounts for a higher share of complaints\nduring spike hours (27% vs 19%)"
    who_text <- "All complaints on public transport"
  }
  # app: only the level clicked in P6 (the script's titles are about every level)
  if (!is.null(level)) {
    df <- df |> filter(law_cat_cd == toupper(level))
    title <- paste0("The most common ", tolower(level), " offences,\nspike hours vs other hours")
  }
  plot_offences(prep_offences(df), title, who_text)
}


# ------------ P4. Boroughs (04_where.R, W1) ------------

# Share of each group's victims in each borough.
# Orange longer than navy = more than the borough's usual share at the spike hours

boro <- class_tr |>
  filter(!is.na(borough)) |>
  count(borough, hour_group) |>
  group_by(hour_group) |>
  mutate(share = n / sum(n)) |>
  ungroup()

p_boro <-ggplot(boro, aes(x=share, y=borough, fill=hour_group)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  scale_y_discrete(limits = rev) +
  scale_fill_manual(values = pal_hours, breaks = names(pal_hours)) + #spike hours first
  scale_x_continuous(labels = scales::percent) +
  labs(title = "Victims on Public Transport, by Borough",
       subtitle = paste0("Days with classes, 2020-2025\n",
                         "n = ", scales::comma(sum(boro$n)), " victims"),
       x = "Share of each group's victims", y = NULL, fill = NULL) +
  theme(legend.position = "top", panel.grid.major.y= element_blank())

# app: hover text, and key = the borough that a click sends to P10
p4 <- p_boro + aes(key = borough,
                   text = paste0(borough, ", ", hour_group, "\n", scales::percent(share, accuracy = 0.1),
                                 " of these hours' victims (n = ", scales::comma(n), ")"))

# ------------ P5. Under-18 victims by borough (04_where.R, W1.1) ------------

# day: the kind of day chosen in P5 (the script uses days with classes)
plot_p5 <- function(day) {
  d <- young_tr |> filter(minor, school_day == day)   # app: the kind of day chosen
  d$borough <- tools::toTitleCase(tolower(d$boro_nm))
  
  boro_u18 <- d |>
    filter(!is.na(borough)) |>
    count(borough, hour_group) |>
    group_by(hour_group) |>
    mutate(share = n / sum(n)) |>
    ungroup()
  
  p_boro_u18 <- ggplot(boro_u18, aes(x=share, y=borough, fill=hour_group)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.7) +
    scale_y_discrete(limits = rev) +
    scale_fill_manual(values = pal_hours, breaks = names(pal_hours)) + #spike hours first
    scale_x_continuous(labels = scales::percent) +
    labs(title = "Under-18 Victims on Public Transport, by Borough",
         subtitle = paste0(day, ", 2020-2025\n",
                           "n = ", scales::comma(sum(boro_u18$n)), " under-18 victims"),
         x = "Share of each group's victims", y = NULL, fill = NULL) +
    theme(legend.position = "top", panel.grid.major.y= element_blank())
  
  # app: hover text, as in P4
  p_boro_u18 + aes(text = paste0(borough, ", ", hour_group, "\n", scales::percent(share, accuracy = 0.1),
                                 " of these hours' under-18 victims (n = ", scales::comma(n), ")"))
}

# ------------ P14, P10. Share of all victims vs share of the under-18 victims at 7h and 15h ------------

# 02_rafa_hypothesis_revisited.R, 3.1 and 3.2, in our palette. Each point is a place (borough or
# precinct): x = its share of all the victims, y = its share of the under-18 victims at 7h and 15h on
# days with classes. Above the dashed line: more than its share of all victims.
PEAKS      <- c(7, 15)        # the two peaks of P1, as in the script (SPIKE_HOURS: the spike hours)
PEAKS_TEXT <- "7h and 15h"

# d: victims with a column "place"
share_data <- function(d) {
  d |>
    filter(!is.na(place)) |>
    mutate(peak = minor & school_day == "Classes" & hour %in% PEAKS) |>
    group_by(place) |>
    summarise(n_all = n(), n_peak = sum(peak), .groups = "drop") |>
    mutate(pct_all = n_all / sum(n_all), pct_peak = n_peak / sum(n_peak))
}

# n_labels: the places with the most under-18 victims at 7h and 15h get a label, the others a hover.
# app: labels alternate above and below their point (left to right), so close ones do not overlap
# (plotly ignores check_overlap and vjust)
share_plot <- function(s, title, scope, x_lab, n_labels) {
  top <- max(s$pct_all, s$pct_peak)
  lab <- s |> slice_max(n_peak, n = n_labels, with_ties = FALSE) |> arrange(pct_all) |>
    mutate(label_y = pct_peak + top * 0.05 * ifelse(row_number() %% 2 == 1, 1, -1))

  ggplot(s, aes(x = pct_all, y = pct_peak,
                text = paste0(place, "\n", scales::percent(pct_peak, accuracy = 0.1), " of the under-18 victims at ",
                              PEAKS_TEXT, " (n = ", n_peak, ")\n", scales::percent(pct_all, accuracy = 0.1),
                              " of all victims (n = ", scales::comma(n_all), ")"))) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = REF_LINE) +
    geom_point(colour = ORANGE, size = 2.5, alpha = 0.8) +
    geom_text(data = lab, aes(y = label_y, label = place), size = TEXT_SIZE, colour = TEXT) +
    scale_x_continuous(labels = scales::percent, limits = c(0, top * 1.1)) +
    scale_y_continuous(labels = scales::percent, limits = c(0, top * 1.1)) +
    labs(title = title,
         subtitle = paste0(scope, ", 2020-2025. Above the dashed line: more than its share of all victims"),
         x = x_lab, y = paste("Share of under-18 victims at", PEAKS_TEXT))
}

# P14: boroughs (3.1)
p14 <- young_tr |>
  filter(boro_nm != "(null)") |>
  mutate(place = tools::toTitleCase(tolower(boro_nm))) |>
  share_data() |>
  share_plot(paste0("Under-18 Victims at ", PEAKS_TEXT, " on Days with Classes, by Borough"),
             "Public transport", "Share of all public transport victims", n_labels = 5)

# P10: precincts (3.2). borough: the borough clicked in P4 (NULL = the whole city)
plot_p10 <- function(borough) {
  d <- young_tr |>
    filter(!is.na(addr_pct_cd)) |>
    mutate(borough = tools::toTitleCase(tolower(boro_nm)), place = paste0("Precinct ", addr_pct_cd))
  if (!is.null(borough)) d <- d |> filter(borough == !!borough)   # app: only the clicked borough

  share_plot(share_data(d),
             paste0("Under-18 Victims at ", PEAKS_TEXT, " on Days with Classes, by Precinct",
                    if (!is.null(borough)) paste0(", ", borough)),
             if (is.null(borough)) "Public transport" else paste("Public transport in", borough),
             if (is.null(borough)) "Share of all public transport victims"
             else paste0("Share of all public transport victims in ", borough),
             n_labels = 5)
}

# ------------ P8 and P9: the stations, against what is expected ------------

# Stations with fewer spike-hour victims are left out (a few victims give a large share by chance)
MIN_VICTIMS <- 20
N_STATIONS  <- 6   # stations flagged in P8 and P9 by ratio
N_GAP       <- 2   # stations flagged in P8 and P9 by percentage points above the line

# app: each station's share of the victims (y) against its share of what is expected (x), as P14 and P10.
# Above the dashed line: more victims than expected. Every station is drawn, in grey; flagged in orange
# and labelled, among those with at least MIN_VICTIMS spike-hour victims (a few victims give a large share
# by chance):
#   - the N_STATIONS with the highest ratio y / x (small stations, many times their usual share)
#   - the N_GAP furthest above the line in percentage points, y - x (large stations, e.g. Grand Central),
#     if not flagged already
# s: one row per station, with place, x, y, n_y (spike-hour victims) and hover
station_plot <- function(s, title, subtitle, x_lab, y_lab) {
  s     <- s |> mutate(id = row_number())
  ok    <- s |> filter(n_y >= MIN_VICTIMS, x > 0)
  ratio <- ok |> slice_max(y / x, n = N_STATIONS, with_ties = FALSE)
  gap   <- ok |> slice_max(y - x, n = N_GAP, with_ties = FALSE) |> filter(y > x, !id %in% ratio$id)
  rest  <- s |> filter(!id %in% c(ratio$id, gap$id))
  x_lim <- max(c(s$x * 1.05, ratio$x * 1.7, gap$x * 1.3))
  y_lim <- max(s$y) * 1.1

  # The ratio stations sit in the crowd near 0, so their labels go to a column in the empty space above
  # the line, from the top down, each joined to its point by a thin line (ordered by where each line
  # would meet the column at the fan's mean slope, so the lines do not cross).
  # The gap stations stand apart: their label sits to the right of the point.
  lab_x <- max(ratio$x) + x_lim * 0.05
  lab_y <- y_lim * (0.95 - 0.07 * (seq_len(nrow(ratio)) - 1))
  slope <- (mean(lab_y) - mean(ratio$y)) / (lab_x - mean(ratio$x))
  ratio <- ratio |> arrange(desc(y + slope * (lab_x - x))) |> mutate(lab_x = lab_x, lab_y = lab_y)
  gap   <- gap |> mutate(lab_x = x + x_lim * 0.008, lab_y = y)
  flag  <- bind_rows(ratio, gap)

  ggplot(flag, aes(x = x, y = y, text = hover)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = REF_LINE) +
    geom_point(data = rest, colour = CONTEXT, size = 1.8, alpha = 0.6) +
    geom_segment(data = ratio, aes(xend = lab_x, yend = lab_y), colour = ORANGE, linewidth = 0.3) +
    geom_point(colour = ORANGE, size = 2.5, alpha = 0.8) +
    geom_text(aes(x = lab_x + x_lim * 0.008, y = lab_y, label = place), hjust = 0, size = TEXT_SIZE, colour = TEXT) +
    scale_x_continuous(labels = scales::percent, limits = c(0, x_lim)) +
    scale_y_continuous(labels = scales::percent, limits = c(0, y_lim)) +
    labs(title = title, subtitle = subtitle, x = x_lab, y = y_lab)
}

# app: ggplotly ignores hjust and centres the text, so the labels are put to the right of their point here
labels_right <- function(w) {
  w <- plotly_build(w)
  for (i in seq_along(w$x$data)) {
    if (identical(w$x$data[[i]]$mode, "text")) w$x$data[[i]]$textposition <- "middle right"
  }
  w
}

# ------------ P8. Stations: spike hours vs other hours (04_where.R, W3) ------------

# Station names as NYPD records them, with the precinct
# (one name can be two stations, e.g. 125 STREET in precincts 25 and 26)
st_hours <- class_tr |>
  filter(prem_typ_desc == "TRANSIT - NYC SUBWAY", !is.na(station_name),
         !grepl("^DISTRICT", station_name)) |>   # transit district offices are not stations
  mutate(place = paste0(tools::toTitleCase(tolower(station_name)), " (", addr_pct_cd, ")")) |>
  group_by(place) |>
  summarise(n_x = sum(hour_group != "Spike hours"), n_y = sum(hour_group == "Spike hours"), .groups = "drop") |>
  mutate(x = n_x / sum(n_x), y = n_y / sum(n_y),
         hover = paste0(place, "\n", n_y, " victims at the spike hours (", scales::percent(y, accuracy = 0.1),
                        " of them)\n", n_x, " at other hours (", scales::percent(x, accuracy = 0.1), " of them)"))

p8 <- station_plot(st_hours,
                   "Subway Stations: Victims at the Spike Hours vs Other Hours",
                   paste0("Days with classes, 2020-2025. All stations; in orange, with at least ", MIN_VICTIMS,
                          " spike-hour victims: the ", N_STATIONS, " with the highest ratio of the two shares\n",
                          "and the ", N_GAP, " furthest above the dashed line. Above the line: more than the ",
                          "station's usual share at the spike hours"),
                   "Share of the victims at other hours", "Share of the victims at the spike hours")

# ------------ P9. Stations per rider (04_where.R, W4) ------------

# NYPD and MTA have no shared station code, and the names are written differently:
# each subway complaint goes to the nearest MTA station complex (coordinates), if within 300 m
MAX_STATION_M <- 300

complexes <- mta |>
  filter(!is.na(latitude), !is.na(longitude)) |>
  distinct(station_complex_id, .keep_all = TRUE) |>
  select(station_complex_id, station_complex, latitude, longitude)

sub_tr <- spike_tr |>
  filter(prem_typ_desc == "TRANSIT - NYC SUBWAY", !is.na(latitude), !is.na(longitude),
         !grepl("^DISTRICT", station_name))   # transit district offices are not stations

# Distance (haversine, metres) from each complaint point to each station complex
pts <- sub_tr |> distinct(latitude, longitude)
to_rad <- pi / 180
dlat <- outer(pts$latitude,  complexes$latitude,  "-") * to_rad
dlon <- outer(pts$longitude, complexes$longitude, "-") * to_rad
a <- sin(dlat / 2)^2 + outer(cos(pts$latitude * to_rad), cos(complexes$latitude * to_rad)) * sin(dlon / 2)^2
dist_m <- 2 * 6371000 * asin(pmin(sqrt(a), 1))

pts$station_complex_id <- complexes$station_complex_id[max.col(-dist_m, ties.method = "first")]
pts$dist_m <- apply(dist_m, 1, min)
pts$station_complex_id[pts$dist_m > MAX_STATION_M] <- NA

# MTA riders (paid entries) at the spike hours, on weekdays (MTA has no school calendar)
riders <- mta |>
  filter(hour %in% SPIKE_HOURS, wday_num <= 5) |>
  group_by(station_complex_id) |>
  summarise(riders = sum(riders, na.rm = TRUE), .groups = "drop")

# Spike-hour victims (days with classes) matched to each station complex, against its riders
st_victims <- sub_tr |>
  left_join(pts, by = c("latitude", "longitude")) |>
  filter(!is.na(station_complex_id)) |>
  count(station_complex_id, name = "n_y")

st_riders <- riders |>
  filter(riders > 0) |>
  left_join(st_victims, by = "station_complex_id") |>
  left_join(select(complexes, station_complex_id, station_complex), by = "station_complex_id") |>
  mutate(n_y   = coalesce(n_y, 0L),
         place = sub("/.*", "", station_complex),   # "Times Sq-42 St (N,Q,R,W,S,1,2,3,7)/42 St (A,C,E)" -> first part
         x = riders / sum(riders), y = n_y / sum(n_y),
         hover = paste0(place, "\n", n_y, " spike-hour victims (", scales::percent(y, accuracy = 0.1), " of them)\n",
                        scales::comma(riders), " riders at the spike hours (", scales::percent(x, accuracy = 0.1),
                        ")\n", scales::number(n_y / riders * 1e6, accuracy = 0.1), " victims per million riders"))

p9 <- station_plot(st_riders,
                   "Subway Stations: Spike-Hour Victims vs Riders",
                   paste0("Days with classes, 2020-2025. All stations; in orange, with at least ", MIN_VICTIMS,
                          " victims: the ", N_STATIONS, " with the most victims per rider\n",
                          "and the ", N_GAP, " furthest above the dashed line. Riders: MTA paid entries at the spike ",
                          "hours, weekdays. Above the line: more victims than its share of riders"),
                   "Share of the riders at the spike hours", "Share of the spike-hour victims")

# ------------ P8 and P9, previous view: the top stations as bars, by level (04_where.R, W3 and W4) ------------

# app: an option on P8 and P9, the N_STATIONS stations with the most spike-hour victims (P8)
# or the most per million riders (P9), each bar split by level. The total sits right of its bar
# (ggplotly ignores hjust, so the label is moved by hand).
station_bars <- function(d, totals, title, subtitle, x_lab, digits = 0) {
  gap <- max(totals$total) * 0.08
  ggplot(d, aes(x = n, y = reorder(place, total), fill = level, text = hover)) +
    geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
    geom_text(data = totals, aes(x = total + gap, y = reorder(place, total),
                                 label = scales::number(total, accuracy = 10^-digits)),
              inherit.aes = FALSE, size = TEXT_SIZE, colour = TEXT_2) +
    scale_fill_manual(values = pal_level) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = title, subtitle = subtitle, x = x_lab, y = NULL, fill = NULL) +
    theme(legend.position = "top", panel.grid.major.y = element_blank())
}

# P8 bars: spike-hour victims per station (NYPD name, precinct in brackets)
st_counts <- spike_tr |>
  filter(prem_typ_desc == "TRANSIT - NYC SUBWAY", !is.na(station_name),
         !grepl("^DISTRICT", station_name)) |>
  mutate(place = paste0(tools::toTitleCase(tolower(station_name)), " (", addr_pct_cd, ")")) |>
  count(place, level) |>
  group_by(place) |> mutate(total = sum(n)) |> ungroup()
top_counts <- st_counts |> distinct(place, total) |> slice_max(total, n = N_STATIONS, with_ties = FALSE)
st_counts  <- st_counts |> filter(place %in% top_counts$place) |>
  mutate(hover = paste0(place, ", ", level, ": ", n, " victims (", total, " in all)"))

p8_bars <- station_bars(st_counts, top_counts,
                        "Subway Stations with the Most Spike-Hour Victims",
                        paste0("Days with classes, 2020-2025, the top ", N_STATIONS, " (precinct in brackets)"),
                        "Spike-hour victims")

# P9 bars: spike-hour victims per million riders, stations with at least MIN_VICTIMS victims
st_rate <- sub_tr |>
  left_join(pts, by = c("latitude", "longitude")) |>
  filter(!is.na(station_complex_id)) |>
  count(station_complex_id, level) |>
  group_by(station_complex_id) |> mutate(victims = sum(n)) |> ungroup() |>
  left_join(riders, by = "station_complex_id") |>
  left_join(select(complexes, station_complex_id, station_complex), by = "station_complex_id") |>
  filter(riders > 0, victims >= MIN_VICTIMS) |>
  mutate(place = sub("/.*", "", station_complex),
         rate  = n / riders * 1e6,
         total = victims / riders * 1e6)
top_rate <- st_rate |> distinct(station_complex_id, place, total) |>
  slice_max(total, n = N_STATIONS, with_ties = FALSE)
st_rate  <- st_rate |> filter(station_complex_id %in% top_rate$station_complex_id) |>
  mutate(hover = paste0(place, ", ", level, ": ", scales::number(rate, accuracy = 0.1),
                        " per million riders (", n, " victims)\n",
                        scales::number(total, accuracy = 0.1), " in all, ", victims, " victims, ",
                        scales::comma(riders), " riders"))

p9_bars <- station_bars(st_rate |> mutate(n = rate), top_rate,
                        "Subway Stations with the Most Spike-Hour Victims per Rider",
                        paste0("Days with classes, 2020-2025, the top ", N_STATIONS, " with at least ", MIN_VICTIMS,
                               " victims. Riders: MTA paid entries at the spike hours, weekdays"),
                        "Spike-hour victims per million riders", digits = 1)

# ------------ P11. All complaints vs public transport, by hour (04_when_extras.R) ------------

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

# app: hover text (group keeps one line per group)
p11 <- p_hours + aes(group = group, text = paste0(group, ", ", hour, "h: ",
                                                  scales::percent(share, accuracy = 0.1), " (n = ", scales::comma(n), ")"))


# ------------ P12. Subway riders vs victims, by hour (04_when_extras.R) ------------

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

# app: hover text, as in P11
p12 <- p_crowd + aes(group = group, text = paste0(group, ", ", hour, "h: ",
                                                  scales::percent(share, accuracy = 0.1), " (n = ", scales::comma(n), ")"))


# ------------ P13. Density map (04_density_map.R) ------------

# Default location in front of the precinct 115 station house, not a real place
# (docs/data_quality.txt, section 10)
DEFAULT_LAT <- 40.75657
DEFAULT_LON <- -73.87593

# Complaints at the spike hours of class days, with real coordinates
# (no NA, no 0,0 placeholder, no default point).
# Every complaint is kept, also those with no age:
# fare evasion is almost always "UNKNOWN" age, because its victim is not a person
map_tr <- nypd_tr |>
  filter(hour_group == "Spike hours", classes == "Classes",
         !is.na(latitude), !is.na(longitude), latitude != 0,
         !(round(latitude, 5) == DEFAULT_LAT & round(longitude, 5) == DEFAULT_LON))

# app: MTA riders at the spike hours on weekdays, per station complex (riders and complexes of P9)
map_riders <- riders |>
  inner_join(complexes, by = "station_complex_id") |>
  filter(riders > 0) |>
  mutate(station = sub("/.*", "", station_complex))

# One hue each, from transparent (none) to dark (most), visible from low densities.
# list(), not c(): c() would turn the stops into text and the map refuses them
density_scale <- list(list(0,    "rgba(232, 121, 47, 0)"),
                      list(0.05, "rgba(232, 121, 47, 0.35)"),
                      list(0.4,  ORANGE),
                      list(1,    ORANGE_TEXT))
riders_scale  <- list(list(0,    "rgba(46, 117, 182, 0)"),
                      list(0.05, "rgba(46, 117, 182, 0.25)"),
                      list(0.5,  "rgba(46, 117, 182, 0.5)"),
                      list(1,    "rgba(27, 42, 74, 0.7)"))

# Street map: Esri's light grey tiles, which need no API key
base_style <- list(
  version = 8,
  sources = list(esri = list(
    type = "raster", tileSize = 256,
    tiles = list("https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}"),
    attribution = "Tiles &copy; Esri, HERE, Garmin, &copy; OpenStreetMap contributors"
  )),
  layers = list(list(id = "esri", type = "raster", source = "esri"))
)

# Where each complaint happened: the riders are subway riders only (MTA has no bus counts here),
# so only the subway complaints compare fairly with them
map_tr$place <- ifelse(map_tr$prem_typ_desc == "TRANSIT - NYC SUBWAY", "subway",
                       ifelse(grepl("^BUS ", map_tr$prem_typ_desc), "bus", "other"))

# who: "minor" (under-18 victims) or "all" (every complaint, with fare evasion)
# place: "subway", "bus" (on a bus, at a stop or a terminal) or "all" (all public transport)
plot_p13 <- function(who, place) {
  d <- if (who == "minor") map_tr |> filter(vic_age_group == "<18") else map_tr
  if (place != "all") d <- d |> filter(place == !!place)
  who_text <- paste0(if (who == "minor") "Under-18 victims" else "All complaints, with fare evasion",
                     ", ", c(subway = "subway", bus = "bus", all = "all public transport")[[place]])
  # each complaint weighs 1/zmax: a spot turns dark from about 6 under-18 victims,
  # or 40 complaints (there are about 14 times more complaints than under-18 victims)
  zmax <- if (who == "minor") 6 else 40

  plot_ly() |>
    # riders first, so the complaints are drawn on top
    add_trace(data = map_riders, type = "densitymapbox", lat = ~latitude, lon = ~longitude,
              z = ~riders, zmin = 0, zmax = quantile(map_riders$riders, 0.9), radius = 20,
              colorscale = riders_scale, showscale = FALSE, hoverinfo = "skip",
              name = "MTA riders", legendgroup = "riders", showlegend = TRUE) |>
    # the stations, to hover them (they go on and off with the riders)
    add_trace(data = map_riders, type = "scattermapbox", mode = "markers",
              lat = ~latitude, lon = ~longitude,
              marker = list(size = 5, color = NAVY, opacity = 0.6),
              text = ~paste0(station, "<br>", scales::comma(riders), " riders at the spike hours (weekdays)"),
              hoverinfo = "text", name = "Stations", legendgroup = "riders", showlegend = FALSE) |>
    add_trace(data = d, type = "densitymapbox", lat = ~latitude, lon = ~longitude,
              z = rep(1, nrow(d)), zmin = 0, zmax = zmax, radius = 12,
              colorscale = density_scale, showscale = FALSE, hoverinfo = "skip",
              name = who_text, showlegend = TRUE) |>
    layout(
      title = list(text = paste0("Complaints and Subway Riders at Spike Hours, Class Days",
                                 "<br><sup>(", who_text, ", 2020-2025, n = ", scales::comma(nrow(d)), ")</sup>"),
                   x = 0.02, xref = "container", xanchor = "left"),
      mapbox = list(style = base_style, center = list(lat = 40.72, lon = -73.93), zoom = 9.8),
      legend = list(x = 0.01, y = 0.98, bgcolor = "rgba(255, 255, 255, 0.85)"),
      margin = list(t = 70, l = 10, r = 10, b = 10)
    ) |>
    config(displaylogo = FALSE)
}


# ------------ The diagram (menu) ------------

# Every box of sugiyama_plan.jpeg, by layer (x, y: its centre)
NODES <- data.frame(
  id    = c("cal", "nypd", "mta", "join",
            "hour", "borough", "offence", "station",
            "P3", "P1", "P5", "P2", "P4", "P10", "P6", "P7", "P8", "P9", "P11", "P12", "P13", "P14", "app"),
  label = c("school calendar", "nypd.rds", "MTA ridership", "clean + join",
            "by time", "by borough", "by offence", "by station",
            "P3", "P1", "P5", "P2", "P4", "P10", "P6", "P7", "P8", "P9", "P11", "P12", "P13", "P14", "Shiny app"),
  sub   = c("", "", "", "",
            "hour, weekday, class day", "and precinct", "and severity", "and riders",
            "class days", "hourly share", "u18 boroughs", "hour×weekday", "boroughs", "precincts",
            "severity", "top offences", "stations", "per rider", "vs all crime", "MTA riders", "density map",
            "u18 vs all", ""),
  kind  = c(rep("data", 8), rep("plot", 14), "app"),
  # Rows of plots at y = 218, 312, 406, 500, 594. P1's arrows to P4, P6 and P9 run along y = 181, above P3.
  # P5 sits on the line between "when" and "where" (x = 148): it comes from P3 (age) and P4 (boroughs).
  # P14 sits under P5, on the same line. P11 and P12 sit in the free row of the "when" region;
  # P13 at the bottom of "where"
  x     = c(70, 190, 310, 190,  76, 184, 256, 328,
            112, 40, 148, 40, 184, 184, 256, 256, 328, 328, 40, 112, 184, 148, 190),
  y     = c(22, 22, 22, 68,  124, 124, 124, 124,
            218, 218, 312, 312, 218, 406, 312, 406, 312, 406, 406, 406, 594, 500, 676),
  w     = c(104, 104, 104, 110,  136, 66, 66, 66,  rep(60, 14), 120),
  h     = c(28, 28, 28, 28,  38, 38, 38, 38,  rep(46, 14), 32)
)
PLOT_IDS <- NODES$id[NODES$kind %in% c("plot", "todo")]

# The region of the plots that go deeper into each "by" box
REGIONS <- data.frame(
  id    = c("r_hour", "r_borough", "r_offence", "r_station"),
  by    = c("hour", "borough", "offence", "station"),
  label = c("when", "where", "what", "stations"),
  x = c(4, 150, 222, 294), w = c(144, 68, 68, 68), y = 160, h = 470
)
# P5 and P14 are half "when" and half "where", so they have both regions
REGION_OF <- list(P1 = "r_hour", P2 = "r_hour", P3 = "r_hour", P5 = c("r_hour", "r_borough"),
                  P14 = c("r_hour", "r_borough"),
                  P11 = "r_hour", P12 = "r_hour",
                  P4 = "r_borough", P10 = "r_borough", P13 = "r_borough",
                  P6 = "r_offence", P7 = "r_offence",
                  P8 = "r_station", P9 = "r_station")

# Every arrow (d: its SVG path)
EDGES <- data.frame(
  from = c("cal", "nypd", "mta",
           "join", "join", "join", "join",
           "hour", "borough", "offence", "station",
           "P3", "P1", "P1", "P1", "P1", "P4", "P4", "P6", "P8", "P5",
           "regions"),
  to   = c("join", "join", "join",
           "hour", "borough", "offence", "station",
           "r_hour", "r_borough", "r_offence", "r_station",
           "P5", "P2", "P4", "P6", "P9", "P5", "P10", "P7", "P9", "P14",
           "app"),
  d    = c("M70,36 V68 H133", "M190,36 V52", "M310,36 V68 H247",
           "M190,82 V94 H76 V103", "M190,82 V94 H184 V103", "M190,82 V94 H256 V103", "M190,82 V94 H328 V103",
           "M76,143 V158", "M184,143 V158", "M256,143 V158", "M328,143 V158",
           "M130,241 V287", "M40,241 V287",
           "M40,195 V181 H176 V193", "M40,195 V181 H248 V287", "M40,195 V181 H371 V406 H360",
           "M166,241 V287", "M200,241 V381",
           "M256,335 V381", "M328,335 V381", "M148,335 V475",
           "M76,630 V644 H328 M184,630 V644 M256,630 V644 M328,630 V644 M190,644 V658")
)

# The page of each box: a plot has its own page, the data boxes share one
node_page <- function(id) if (id %in% PLOT_IDS) id else if (id == "app") "home" else "data"

# The order of the story (Previous / Next)
# (P11 and P12 first: the crowd, before the shares)
# (P5 after P4: it ends "where" with the ages of "when")
STORY <- c("app", "P11", "P12", "P1", "P2", "P3", "P6", "P7", "P4", "P5", "P14", "P10", "P13", "P8", "P9")

# "P4 · boroughs", "by time"
node_name <- function(id) {
  n <- NODES[NODES$id == id, ]
  if (n$kind %in% c("plot", "todo")) paste(n$label, "·", n$sub) else n$label
}

# The plots and the "by" box that a plot comes from, and the plots it leads to
comes_from <- function(id) c(REGIONS$by[REGIONS$id %in% REGION_OF[[id]]],
                             EDGES$from[EDGES$to == id & EDGES$from %in% PLOT_IDS])
leads_to <- function(id) EDGES$to[EDGES$from == id & EDGES$to %in% PLOT_IDS]

# Sends a box to the server, as a click on the diagram does
go_js <- function(id) sprintf("Shiny.setInputValue('go', '%s', {priority: 'event'})", id)

# The diagram as SVG. now: the box that is open (orange); the boxes it comes from and
# leads to are dashed orange, and so are its arrows and its region
sugiyama_svg <- function(now) {
  near   <- if (now %in% PLOT_IDS) c(comes_from(now), leads_to(now)) else character(0)
  region <- if (now %in% PLOT_IDS) REGION_OF[[now]] else REGIONS$id[REGIONS$by == now]
  by     <- REGIONS$by[REGIONS$id %in% region]
  edge_on <- EDGES$from == now | EDGES$to == now | (EDGES$from %in% by & EDGES$to %in% region)

  r <- REGIONS
  regions <- sprintf('<g class="region%s"><rect x="%s" y="%s" width="%s" height="%s" rx="7"/><text x="%s" y="%s">%s</text></g>',
                     ifelse(r$id %in% region, " on", ""), r$x, r$y, r$w, r$h, r$x + 5, r$y + 12, r$label)

  edges <- sprintf('<path class="edge%s" d="%s" marker-end="url(#%s)"/>',
                   ifelse(edge_on, " on", ""), EDGES$d, ifelse(edge_on, "arrow-on", "arrow"))

  n <- NODES
  cls <- paste0("node n-", n$kind, ifelse(n$id == now, " on", ""), ifelse(n$id %in% near, " near", ""))
  big <- n$kind %in% c("plot", "todo")   # plot boxes: P number big, the name small
  text <- ifelse(n$sub == "",
                 sprintf('<text x="%s" y="%s" class="t1">%s</text>', n$x, n$y + 4, n$label),
                 ifelse(big,
                        sprintf('<text x="%s" y="%s" class="t1 big">%s</text><text x="%s" y="%s" class="t2">%s</text>',
                                n$x, n$y - 2, n$label, n$x, n$y + 13, n$sub),
                        sprintf('<text x="%s" y="%s" class="t1">%s</text><text x="%s" y="%s" class="t2">%s</text>',
                                n$x, n$y - 3, n$label, n$x, n$y + 11, n$sub)))
  tip <- ifelse(n$kind == "data", paste0("About: ", n$label), paste("Open", n$label))
  nodes <- sprintf('<g class="%s" onclick="%s"><title>%s</title><rect x="%s" y="%s" width="%s" height="%s" rx="6"/>%s</g>',
                   cls, go_js(n$id), tip, n$x - n$w / 2, n$y - n$h / 2, n$w, n$h, text)

  paste0(
    '<svg viewBox="0 0 380 700" class="sugiyama">',
    '<defs>',
    '<marker id="arrow" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">',
    '<path d="M0,0 L10,5 L0,10 z" fill="#A6A6A6"/></marker>',
    '<marker id="arrow-on" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">',
    '<path d="M0,0 L10,5 L0,10 z" fill="', ORANGE, '"/></marker>',
    '</defs>',
    paste(regions, collapse = ""), paste(edges, collapse = ""), paste(nodes, collapse = ""),
    '</svg>')
}


# ------------ The data boxes: what each one is ------------

days_text <- paste0(n_days$school_day, " ", n_days$n_days, collapse = ", ")

DATA_TEXT <- list(
  cal = list("School calendar",
             paste0("docs/nyc_school_calendar.csv, built from the NYC Public Schools calendars, 2019-20 to 2025-26, ",
                    "with a source for every date (04_calendar_setup.R). Every day of 2020-2025 gets one label (days: ",
                    days_text, ")."),
             c("P3", "P4", "P8", "P13")),
  nypd = list("NYPD complaints",
              paste0("NYPD Complaint Data, NYC Open Data: complaints reported from January 2020 to June 2026, ",
                     scales::comma(nrow(nypd)), " rows (data/nypd_2020_2026.rds, never modified)."),
              c("P11", "P1", "P6", "P4", "P8")),
  mta = list("MTA ridership",
             paste0("MTA Subway Hourly Ridership, data.ny.gov, 2020-2025: riders per station complex, year, weekday and hour, ",
                    length(unique(mta$station_complex_id)), " station complexes (04_download_mta.R). ",
                    "Used in P9 (riders at the spike hours on weekdays, per station complex), ",
                    "P12 (riders by hour on weekdays, against the victims) ",
                    "and P13 (the same riders as P9, on the map)."),
             c("P9", "P12", "P13")),
  join = list("Clean + join (04_setup.R)",
              paste0("\"(null)\" becomes NA; invalid age groups become NA; the times that mean \"time unknown\" ",
                     "(00:00, 00:01, 12:00) get no hour; ",
                     if (NEAREST_HOUR) "each hour is the half hour on each side of it (15h = 14:30 to 15:29). "
                     else "each hour is the file's own hour (23h = 23:00 to 23:59). ",
                     "Public transport (subway and bus premises, reported and occurred in 2020-2025) joined with the calendar: ",
                     scales::comma(nrow(nypd_tr)), " complaints, ", scales::comma(nrow(young_tr)),
                     " of them with a victim of known age and a known hour."),
              c("P1", "P6", "P4", "P8")),
  hour = list("By time",
              paste0("Hour of the day (0 to 23), weekday, and kind of day from the calendar. ",
                     "Spike hours: ", SPIKE_TEXT, " (the peaks that pass the 1.5x rule of P3, extended along the steep climb and fall around them: at least 2 points per hour)."),
              c("P11", "P12", "P1", "P2", "P3", "P5", "P14")),
  borough = list("By borough",
                 "The 5 boroughs, on days with classes, their precincts, and the complaints on the map.",
                 c("P4", "P5", "P14", "P10", "P13")),
  offence = list("By offence",
                 "Offence level (felony, misdemeanor, violation) and offence (pd_desc), spike hours vs other hours.",
                 c("P6", "P7")),
  station = list("By station",
                 paste0("Subway station, on days with classes at the spike hours: as NYPD names it (P8, its precinct ",
                        "in brackets) and per MTA rider (P9)."),
                 c("P8", "P9"))
)


# ------------ UI ------------

PLOT_H <- "500px"

css <- paste0("
body { background: #F4F5F7; }
.container-fluid { padding: 0 22px 30px; }
.topbar { background: ", NAVY, "; color: white; margin: 0 -22px 18px; padding: 14px 24px; }
.topbar h1 { font-size: 21px; font-weight: 600; margin: 0; }
.topbar p { color: #C8D2E3; margin: 3px 0 0; font-size: 13px; }
.layout { display: flex; gap: 18px; align-items: flex-start; }
.side { flex: 0 0 370px; position: sticky; top: 12px; }
.main { flex: 1; min-width: 0; max-width: 1150px; }
.card { background: white; border: 1px solid #E2E5E9; border-radius: 8px; box-shadow: 0 1px 2px rgba(0,0,0,.04); }
.card-head { padding: 9px 14px; border-bottom: 1px solid #EDEFF2; display: flex; align-items: center; gap: 8px; min-height: 44px; }
.card-body { padding: 6px 8px 0; }
.card-foot { padding: 6px 14px 10px; font-size: 12.5px; color: ", TEXT_2, "; }
.card-foot .cap { font-size: 11px; color: #8A8A8A; margin-top: 4px; }
.card-foot .radio-inline { font-size: 12.5px; }
.side .card { padding: 10px 10px 8px; }
.side h4 { margin: 2px 4px 6px; font-size: 14px; font-weight: 600; color: ", TEXT, "; }
.legend { font-size: 11.5px; color: ", TEXT_2, "; margin: 6px 4px 0; line-height: 1.7; }
.chip { display: inline-block; width: 11px; height: 11px; border-radius: 3px; vertical-align: -1px; margin: 0 4px 0 8px; }
.pnum { background: ", DARK_BLUE, "; color: white; border-radius: 4px; padding: 1px 7px; font-weight: 700; font-size: 12.5px; }
.pnum.todo { background: white; color: ", DARK_BLUE, "; border: 1px dashed ", DARK_BLUE, "; }
.pname { font-weight: 600; color: ", TEXT, "; }
.pill { margin-left: auto; background: #FBEADD; color: ", ORANGE_TEXT, "; border-radius: 12px; padding: 2px 10px; font-size: 12px; }
.pill a { color: ", ORANGE_TEXT, "; font-weight: 700; margin-left: 6px; }
.hint { margin-left: auto; font-size: 12px; }
.card-head .form-group { margin: 0 0 0 auto; }
.card-head .choices { margin-left: auto; display: flex; flex-wrap: wrap; justify-content: flex-end; column-gap: 22px; }
.card-head .choices .form-group { margin: 0; }
.card-head .radio-inline { font-size: 12.5px; }
.hint a { color: #8A8A8A; }
.page-head { display: flex; align-items: flex-end; justify-content: space-between; margin: 2px 0 8px; }
.page-head h3 { margin: 2px 0 0; font-size: 21px; color: ", TEXT, "; }
.crumb { color: ", ORANGE_TEXT, "; font-weight: 700; font-size: 13px; letter-spacing: .3px; }
.pager .btn { margin-left: 6px; }
.rel { margin: 0 0 12px; font-size: 12.5px; color: ", TEXT_2, "; }
.rel .btn { margin-left: 5px; }
.rel .sep { margin-left: 16px; }
.todo-box { height: ", PLOT_H, "; margin: 0 6px 10px; border: 2px dashed ", CONTEXT, "; border-radius: 6px;
            padding: 30px; color: ", TEXT_2, "; font-size: 14px; }
.start { display: grid; grid-template-columns: repeat(2, minmax(250px, 1fr)); gap: 12px; margin-top: 14px; max-width: 900px; }
.start .card { padding: 14px 16px; cursor: pointer; }
.start .card:hover { border-color: ", ORANGE, "; }
.start .q { font-weight: 600; color: ", TEXT, "; margin-top: 6px; font-size: 15px; }
.start .plots { color: ", TEXT_2, "; font-size: 12.5px; margin-top: 6px; }
.lead { font-size: 15px; color: ", TEXT, "; max-width: 900px; }
svg.sugiyama { width: 100%; display: block; }
.sugiyama .node { cursor: pointer; }
.sugiyama .node text { text-anchor: middle; pointer-events: none; }
.sugiyama .t1 { font-size: 10.5px; font-weight: 600; }
.sugiyama .t1.big { font-size: 13px; font-weight: 700; }
.sugiyama .t2 { font-size: 8.5px; }
.sugiyama .n-data rect { fill: #ECEDEF; stroke: #CFD3D8; }
.sugiyama .n-data text { fill: ", TEXT, "; }
.sugiyama .n-data .t2 { fill: ", TEXT_2, "; }
.sugiyama .n-plot rect { fill: ", DARK_BLUE, "; stroke: ", DARK_BLUE, "; }
.sugiyama .n-plot text { fill: white; }
.sugiyama .n-plot .t2 { fill: #D5E1F0; }
.sugiyama .n-todo rect { fill: white; stroke: ", DARK_BLUE, "; stroke-dasharray: 4 3; }
.sugiyama .n-todo text { fill: ", DARK_BLUE, "; }
.sugiyama .n-app rect { fill: ", ORANGE, "; stroke: ", ORANGE, "; }
.sugiyama .n-app text { fill: white; }
.sugiyama .node:hover rect { stroke: ", ORANGE, "; stroke-width: 2.5; }
.sugiyama .node.near rect { stroke: ", ORANGE, "; stroke-width: 2.5; stroke-dasharray: 4 3; }
.sugiyama .node.on rect { stroke: ", ORANGE, "; stroke-width: 3.5; stroke-dasharray: none; }
.sugiyama .n-app.on rect { stroke: ", NAVY, "; }
.sugiyama .edge { fill: none; stroke: #A6A6A6; stroke-width: 1.3; }
.sugiyama .edge.on { stroke: ", ORANGE, "; stroke-width: 2.4; }
.sugiyama .region rect { fill: #F7F8FA; stroke: #C4C8CE; stroke-dasharray: 5 4; }
.sugiyama .region.on rect { fill: #FDF3EC; stroke: ", ORANGE, "; }
.sugiyama .region text { font-size: 9px; fill: ", TEXT_2, "; }
")

# One plot in a card: its box of the diagram in the header, how to read it and its citation below
# right: what goes on the right of the header (the filter that a click chose)
plot_card <- function(id, output, read, caption, right = NULL, extra = NULL) {
  todo <- NODES$kind[NODES$id == id] == "todo"
  div(class = "card",
      div(class = "card-head", span(class = if (todo) "pnum todo" else "pnum", id),
          span(class = "pname", NODES$sub[NODES$id == id]), right),
      div(class = "card-body", output),
      div(class = "card-foot", read, extra,
          div(class = "cap", HTML(gsub("\n", "<br>", caption)))))
}

# A box of the diagram that is not developed yet
todo_output <- function(text) div(class = "todo-box", h4("Not developed yet"), p(text))

node_button <- function(id, class = "btn btn-default btn-xs") {
  tags$button(class = class, onclick = go_js(id), node_name(id))
}

# The top of a page: the question, Previous / Next along the story,
# and the boxes it comes from and leads to (the arrows of the diagram)
page_head <- function(id, question) {
  i <- match(id, STORY)
  prev <- STORY[i - 1]
  nxt  <- if (i < length(STORY)) STORY[i + 1] else STORY[1]
  tagList(
    div(class = "page-head",
        div(div(class = "crumb", toupper(node_name(id))), h3(question)),
        div(class = "pager",
            tags$button(class = "btn btn-default btn-sm", onclick = go_js(prev),
                        paste("←", if (prev == "app") "Start" else node_name(prev))),
            tags$button(class = "btn btn-primary btn-sm", onclick = go_js(nxt),
                        if (nxt == "app") "Back to the start" else paste("Next:", node_name(nxt), "→")))),
    div(class = "rel",
        "Comes from:", lapply(comes_from(id), node_button),
        if (length(leads_to(id))) span(class = "sep", "Leads to:", lapply(leads_to(id), node_button)))
  )
}

# One page per plot: its question, the plot, how to read it, its citation
PAGES <- list(
  P11 = list("Do complaints on public transport follow the same hours as the whole city?",
             plotlyOutput("p11", height = PLOT_H),
             paste0("Share of each group's complaints at each hour (2020-2025, complaints with a known hour). ",
                    "Counts follow the crowd: this is the pattern that the shares of P1 break. ",
                    "Grey bands: the spike hours (", SPIKE_TEXT, ")."),
             CAP_NYPD),
  P12 = list("Do the victims follow the crowd?",
             plotlyOutput("p12", height = PLOT_H),
             paste0("Share of each group's daily total at each hour, subway, weekdays. Riders: MTA paid entries. ",
                    "Where a victims line rises above the riders line, more people alone does not explain it."),
             CAP_NYPD_MTA),
  P1  = list("What times does underage crime concentrate at?",
             plotlyOutput("p1", height = PLOT_H),
             paste0("Grey bands: the spike hours (", SPIKE_TEXT, "). Dashed lines: the peak hour of each band. ",
                    "Click an hour to open it in P2."),
             CAP_NYPD),
  P2  = list("Does it happen on every weekday?",
             plotlyOutput("p2", height = PLOT_H),
             "Darker: more victims. Each column is one hour, each row one weekday.",
             CAP_NYPD, uiOutput("p2_pill", inline = TRUE)),
  P3  = list("Do the spikes follow the school calendar?",
             plotlyOutput("p3", height = PLOT_H),
             paste0("Under 18: the share of the victims who are under 18, at each hour. All ages: how the victims ",
                    "spread over the day, the age groups averaged equally or weighted by their share of victims. ",
                    "+ no person as victim: the same, with the complaints ",
                    "whose victim is a business or the State (e.g. fare evasion) as a 6th group. ",
                    "Dashed: ", PEAK_RATIO, "x the days without classes (weekends, holidays and recesses, summer; ",
                    "COVID left out); above it, the hour is a spike. ",
                    "Click the legend to show the other kinds of day."),
             CAP_NYPD_CAL,
             radioButtons("p3_who", NULL, P3_CHOICES, inline = TRUE)),
  P5  = list("Are the under-18 victims in the same boroughs?",
             plotlyOutput("p5", height = PLOT_H),
             paste0("P4 for the under-18 victims only, the age group of P3. ",
                    "Orange longer than navy: more than the borough's usual share of under-18 victims at the spike hours."),
             CAP_NYPD_CAL,
             radioButtons("p5_day", NULL, names(pal_day), inline = TRUE)),
  P14 = list("Are the under-18 victims at 7h and 15h where the other victims are?",
             plotlyOutput("p14", height = PLOT_H),
             paste0("Each point is a borough: its share of all the victims on public transport (x) and of the ",
                    "under-18 victims at 7h and 15h, the two peaks of P1, on days with classes (y). ",
                    "Above the dashed line: more than the borough's share of all victims. Hover for the numbers."),
             CAP_NYPD_CAL),
  P6  = list("Are the complaints of the spike hours more or less severe?",
             plotlyOutput("p6", height = PLOT_H),
             paste0("Spike vs other hours: share of each level among the complaints of the spike hours and of the ",
                    "other hours, all days. Across the day: share of each level's complaints at each hour. ",
                    "Click a level to open its offences in P7."),
             CAP_NYPD,
             radioButtons("p6_view", NULL, inline = TRUE,
                          c("Spike vs other hours" = "groups", "Across the day" = "day"))),
  P7  = list("Which offences are behind the spikes?",
             plotlyOutput("p7", height = PLOT_H),
             "From the most over-represented in the spike hours (top) to the least.",
             CAP_NYPD, uiOutput("p7_pill", inline = TRUE),
             radioButtons("p7_who", NULL, inline = TRUE,
                          c("Victims" = "victims", "All complaints (with fare evasion)" = "all"))),
  P4  = list("Where are the spike-hour victims, on days with classes?",
             plotlyOutput("p4", height = PLOT_H),
             "Orange longer than navy: more than the borough's usual share at the spike hours. Click a borough to open its precincts in P10.",
             CAP_NYPD_CAL),
  P10 = list("Which precincts have more than their share of the under-18 victims at 7h and 15h?",
             plotlyOutput("p10", height = PLOT_H),
             paste0("P14 for the precincts. Each point is a precinct: its share of all the victims on public ",
                    "transport (x) and of the under-18 victims at 7h and 15h on days with classes (y). ",
                    "Above the dashed line: more than its share of all victims. Labels: the 5 precincts with the ",
                    "most under-18 victims at these hours; hover for the others."),
             CAP_NYPD_CAL, uiOutput("p10_pill", inline = TRUE)),
  P13 = list("Do the spike-hour complaints gather where the subway riders are?",
             plotlyOutput("p13", height = "620px"),
             paste0("Orange: complaints at the spike hours (", SPIKE_TEXT, ") on days with classes. ",
                    "Blue: MTA riders (paid entries) at the same hours on weekdays, around each station. ",
                    "Darker means more. All complaints also counts those with no age, almost all of them fare evasion. ",
                    "The riders are subway riders only (there are no bus counts), so compare them with the subway complaints. ",
                    "Click the legend to hide a layer; hover a station for its riders."),
             paste(CAP_NYPD_CAL, CAP_MTA, sep = "\n"),
             div(class = "choices",
                 radioButtons("p13_who", NULL, inline = TRUE,
                              c("Under 18" = "minor", "All complaints (with fare evasion)" = "all")),
                 radioButtons("p13_place", NULL, inline = TRUE,
                              c("Subway" = "subway", "Bus" = "bus", "All public transport" = "all")))),
  P8  = list("Which subway stations have more victims than usual at the spike hours?",
             plotlyOutput("p8", height = PLOT_H),
             paste0("Counts: the ", N_STATIONS, " stations (NYPD name, precinct in brackets) with the most victims at the ",
                    "spike hours, ", SPIKE_TEXT, ", on days with classes, by level. ",
                    "vs other hours: each point is a station, its share of the victims at other hours (x) and at the ",
                    "spike hours (y). Above the dashed line: more than its usual share at the spike hours. In orange, ",
                    "among stations with at least ", MIN_VICTIMS, " spike-hour victims (fewer are too few to judge): the ",
                    N_STATIONS, " with the highest ratio of the two shares and the ", N_GAP, " furthest above the line. ",
                    "Hover any point for the numbers."),
             CAP_NYPD_CAL,
             radioButtons("p8_view", NULL, inline = TRUE,
                          c("Counts" = "bars", "vs other hours" = "scatter"))),
  P9  = list("Which stations have more victims than their riders explain?",
             plotlyOutput("p9", height = PLOT_H),
             paste0("Each complaint goes to the nearest MTA station complex within 300 m. Riders: MTA paid entries at ",
                    "the spike hours, ", SPIKE_TEXT, ", on weekdays. Victims: at the spike hours on days with classes. ",
                    "Per million riders: the ", N_STATIONS, " highest rates, by level, among stations with at least ",
                    MIN_VICTIMS, " victims (fewer are too few to judge). ",
                    "vs riders: each point is a station, its share of the riders (x) and of the victims (y). Above the ",
                    "dashed line: more victims than its share of riders. In orange, among stations with at least ",
                    MIN_VICTIMS, " victims: the ", N_STATIONS, " with the most victims per rider and the ", N_GAP,
                    " furthest above the line. Hover any point for the rate."),
             paste(CAP_NYPD_CAL, CAP_MTA, sep = "\n"),
             radioButtons("p9_view", NULL, inline = TRUE,
                          c("Per million riders" = "bars", "vs riders" = "scatter")))
)

plot_page <- function(id) {
  x <- PAGES[[id]]
  tabPanelBody(id, page_head(id, x[[1]]),
               plot_card(id, x[[2]], x[[3]], x[[4]], right = if (length(x) > 4) x[[5]], extra = if (length(x) > 5) x[[6]]))
}

# The start page: one card per region of the diagram
start_card <- function(first, region, question, plots) {
  div(class = "card", onclick = go_js(first),
      div(class = "crumb", region), div(class = "q", question), div(class = "plots", plots))
}

home <- tabPanelBody("home",
  div(class = "page-head",
      div(div(class = "crumb", "START"), h3("Victims on the NYC subway and buses, 2020-2025")),
      div(class = "pager", tags$button(class = "btn btn-primary btn-sm", onclick = go_js("P11"),
                                        paste("Start:", node_name("P11"), "→")))),
  p(class = "lead",
    "This app looks at the NYPD complaints with a victim on the subway and buses, from 2020 to 2025. ",
    "P11 and P12 compare them, hour by hour, with all the complaints in the city and with subway ridership. ",
    "P1 and P3 then show two times of day when the victims are unusually young, ",
    strong(SPIKE_TEXT, .noWS = "after"), ". We call them the spike hours. ",
    "The other plots look at those hours in more detail: the weekdays (P2), the offences (P6, P7), ",
    "the boroughs and precincts (P4, P5, P14, P10), a map of the complaints and the subway riders (P13) ",
    "and the subway stations (P8, P9)."),
  p(class = "lead",
    "The diagram on the left is the plan of the app. Click any box in it to open that page. ",
    "Each \"by\" box leads to the plots that split the complaints that way. ",
    "An arrow from one plot to another means that clicking the first opens the second, filtered by what you clicked. ",
    "For example, clicking an hour in P1 opens P2 for that hour."),
  div(class = "start",
      start_card("P11", "BY TIME", "What times does underage crime concentrate at? Does it follow the school calendar?",
                 "P11, P12, P1 → P2, P3 → P5"),
      start_card("P6", "BY OFFENCE", "Which offences happen at the spike hours?", "P6 → P7"),
      start_card("P4", "BY BOROUGH", "In which boroughs and precincts are the spike-hour victims?",
                 "P4 → P5 → P14, P4 → P10, P13"),
      start_card("P8", "BY STATION", "Which subway stations stand out at the spike hours, and per rider?", "P8 → P9"))
)

ui <- fluidPage(
  title = "Victims on NYC public transport",
  tags$head(tags$style(HTML(css))),

  div(class = "topbar",
      h1("Victims on NYC public transport: when, what and where"),
      p("NYPD complaints 2020-2025, with the NYC school calendar and MTA ridership. ",
        "The menu on the left is our plan: click a box to open it.")),

  div(class = "layout",
      div(class = "side",
          div(class = "card",
              h4("Our plan (Sugiyama layers)"),
              uiOutput("map"),
              div(class = "legend",
                  span(class = "chip", style = "background:#ECEDEF; border:1px solid #CFD3D8; margin-left:0"), "data",
                  span(class = "chip", style = paste0("background:", DARK_BLUE)), "plots",
                  span(class = "chip", style = paste0("background:white; border:1px dashed ", DARK_BLUE)), "not developed",
                  span(class = "chip", style = paste0("background:", ORANGE)), "app",
                  br(),
                  "Orange: the open box. Dashed orange: where it comes from and where it leads.")
          )),

      div(class = "main",
          do.call(tabsetPanel, c(list(id = "page", type = "hidden", home),
                                 lapply(PLOT_IDS, plot_page),
                                 list(tabPanelBody("data", uiOutput("data_page"))))))
  )
)


# ------------ Server ------------

server <- function(input, output, session) {

  # The box of the diagram that is open (it decides the page)
  now <- reactiveVal("app")
  observeEvent(input$go, now(input$go))
  observeEvent(now(), updateTabsetPanel(session, "page", selected = node_page(now())))

  output$map <- renderUI(HTML(sugiyama_svg(now())))

  # A data box: what it is, and buttons to the plots that use it
  output$data_page <- renderUI({
    req(node_page(now()) == "data")
    info <- DATA_TEXT[[now()]]
    tagList(
      div(class = "page-head", div(div(class = "crumb", "DATA"), h3(info[[1]]))),
      div(class = "card", style = "padding: 16px 18px; max-width: 900px;",
          p(class = "lead", info[[2]]),
          p("Used by:", lapply(info[[3]], node_button, class = "btn btn-default btn-sm")))
    )
  })

  # What each click on a plot chose (NULL = nothing chosen yet).
  # A click follows the arrow: it opens the plot that the clicked one leads to
  hour_pick    <- reactiveVal(NULL)   # P1 -> P2
  level_pick   <- reactiveVal(NULL)   # P6 -> P7
  borough_pick <- reactiveVal(NULL)   # P4 -> P10

  observeEvent(event_data("plotly_click", source = "p1", priority = "event"), {
    hour_pick(event_data("plotly_click", source = "p1")$x)        # x: the hour
    now("P2")
  })
  observeEvent(event_data("plotly_click", source = "p6", priority = "event"), {
    level_pick(event_data("plotly_click", source = "p6")$key)     # key: the level
    now("P7")
  })
  observeEvent(event_data("plotly_click", source = "p4", priority = "event"), {
    borough_pick(event_data("plotly_click", source = "p4")$key)   # key: the borough
    now("P10")
  })

  observeEvent(input$p2_reset,  hour_pick(NULL))
  observeEvent(input$p7_reset,  level_pick(NULL))
  observeEvent(input$p10_reset, borough_pick(NULL))

  # The pill in the header of a plot: what the click chose, and x to undo it
  pill <- function(value, from, hint, reset) {
    if (is.null(value)) span(class = "hint", tags$a(href = "#", onclick = go_js(from), hint))
    else span(class = "pill", paste0("from ", from, ": ", value), actionLink(reset, "×"))
  }
  output$p2_pill  <- renderUI(pill(if (!is.null(hour_pick())) paste0(hour_pick(), "h"), "P1",
                                   "← click an hour in P1", "p2_reset"))
  output$p7_pill  <- renderUI(pill(level_pick(), "P6", "← click a level in P6", "p7_reset"))
  output$p10_pill <- renderUI(pill(borough_pick(), "P4", "← click a borough in P4", "p10_reset"))

  output$p1 <- renderPlotly(to_plotly(p1, source = "p1") |> event_register("plotly_click"))
  output$p2 <- renderPlotly(to_plotly(plot_p2(hour_pick())))

  output$p13 <- renderPlotly(plot_p13(input$p13_who, input$p13_place))

  output$p11 <- renderPlotly(to_plotly(p11))

  output$p12 <- renderPlotly(to_plotly(p12))

  output$p3 <- renderPlotly({
    p <- to_plotly(p3_plots[[input$p3_who]], tooltip = c("colour", "x", "percent", "n"))
    # Only Classes and Weekend on by default, the others are a click away on the legend (04_when.R)
    for (i in seq_along(p$x$data)) {
      if (isTRUE(p$x$data[[i]]$name %in% c("Holiday/Recess", "Summer Break", "COVID"))) {
        p$x$data[[i]]$visible <- "legendonly"
      }
    }
    p
  })

  output$p6 <- renderPlotly({
    # app: spike vs other hours (the bars) or each level across the day (the lines); both send a level to P7
    p <- if (identical(input$p6_view, "day")) p6_day else p6
    to_plotly(p, source = "p6") |> event_register("plotly_click")
  })
  output$p7 <- renderPlotly(to_plotly(plot_p7(input$p7_who, level_pick())))

  output$p4  <- renderPlotly(to_plotly(p4, source = "p4") |> event_register("plotly_click"))
  output$p5  <- renderPlotly(to_plotly(plot_p5(input$p5_day)))
  # app: labels may pass the panel's edge (Staten Island, near x = 0) instead of being cut
  output$p14 <- renderPlotly(to_plotly(p14) |> plotly::style(cliponaxis = FALSE))
  output$p10 <- renderPlotly(to_plotly(plot_p10(borough_pick())) |> plotly::style(cliponaxis = FALSE))

  # app: the top stations as bars by level (default), or the scatter against what is expected
  output$p8 <- renderPlotly(if (identical(input$p8_view, "scatter")) labels_right(to_plotly(p8)) else to_plotly(p8_bars))
  output$p9 <- renderPlotly(if (identical(input$p9_view, "scatter")) labels_right(to_plotly(p9)) else to_plotly(p9_bars))

  # The plots that are clicked are drawn at the start, even on a hidden page:
  # plotly only sends clicks from a plot that is already drawn (otherwise it warns)
  for (id in c("p1", "p6", "p4")) outputOptions(output, id, suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
