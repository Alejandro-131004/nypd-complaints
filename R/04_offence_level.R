#===============================================================================
# 04_offence_level.R: which offences are behind the spikes
# Plot 1: each offence level (felony, misdemeanor, violation) across the hours, public transport
# P6: severity in the spike hours vs the other hours
# P7: the most common offences in the spike hours vs the other hours
#===============================================================================
# Data preparation written with AI help (data manipulation only).
source("R/04_setup.R")

# Exact 00:00, 00:01 and 12:00 are left out: they may stand for an unknown time
times <- c("00:00:00", "00:01:00", "12:00:00")

# Plot 1
# For each level and hour:
#   n complaints
#   share_of_level share of that level's complaints that happen in this hour
#   share_in_hour  share of this hour's complaints that are of this level
prep_levels_hour <- function(df) {
  d <- df |>
    filter(!is.na(hour), !cmplnt_fr_tm %in% times, law_cat_cd %in% LEVEL) |>
    count(law_cat_cd, hour, name = "n") |>
    tidyr::complete(law_cat_cd = LEVEL, hour = 0:23, fill = list(n = 0L)) |>
    group_by(law_cat_cd) |>
    mutate(share_of_level = n / sum(n)) |>
    group_by(hour) |>
    mutate(share_in_hour = n / sum(n)) |>
    ungroup() |>
    mutate(level = factor(law_cat_cd, levels = LEVEL, labels = c("Felony", "Misdemeanor", "Violation")),
           hour_group = ifelse(hour %in% SPIKE_HOURS, "Spike hours", "Other hours")) 
  
  # Text for the plotly hover box
  d$hover <- paste0(d$level, ", ", d$hour, "h",
                    "<br>n = ", scales::comma(d$n),
                    "<br>", scales::percent(d$share_of_level, accuracy = 0.1), " of this level's complaints",
                    "<br>", scales::percent(d$share_in_hour, accuracy = 0.1), " of this hour's complaints")
  d
}

# Totals per level, for the subtitle (n behind the percentages)
n_levels <- function(levels_hour) {
  levels_hour |> group_by(level) |> summarise(n = sum(n), .groups = "drop")
}

# Plot 1 uses share_of_level
plot_levels_hour <- function(levels_hour) {
  totals <- n_levels(levels_hour)
  ggplot(levels_hour, aes(x = hour, y = share_of_level, colour = level, group = level, text = hover)) +
    annotate("rect", xmin = SPIKE_START - 0.5, xmax = SPIKE_END + 0.5,
             ymin = 0, ymax = max(levels_hour$share_of_level) * 1.05, fill = SPIKE_BAND) +
    geom_line(linewidth = 0.9) +
    geom_point(size = 1.4) +
    scale_colour_manual(values = c(Felony = NAVY, Misdemeanor = BLUE, Violation = LIGHT_BLUE)) +
    scale_x_continuous(breaks = seq(0, 21, 3), labels = function(x) paste0(x, "h")) +
    scale_y_continuous(limits = c(0, NA), labels = scales::percent) +
    labs(
      title = "Share of complaints by hour, within each severity category",
      subtitle = paste0("Public transport, 2020-2025. Shaded: spike hours.\n",
                        paste0(totals$level, " n = ", scales::comma(totals$n), collapse = "; ")),
      x = "Hour of the day", y = "% of the category's complaints", colour = NULL
    )
}

levels_hour <- prep_levels_hour(nypd_tr)

print(n_levels(levels_hour))
head(levels_hour)

p_levels <- plot_levels_hour(levels_hour)
p_levels
save_png(p_levels, FIG_LEVELS, "1_levels_by_hour", wide = TRUE)
save_html(ggplotly(p_levels, tooltip = "text"), FIG_LEVELS, "1_levels_by_hour")



# P6
# Severity in the spike hours vs the other hours 
# % of complaints in that time group that fall into this level

prep_severity <- function(df) {
  d <- df |>
    filter(!is.na(hour), !cmplnt_fr_tm %in% times, law_cat_cd %in% LEVEL) |>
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

severity <- prep_severity(nypd_tr)
severity

# Plot
plot_severity <- function(severity) {
  ggplot(severity, aes(x = level, y = share, fill = hour_group, text = hover)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    scale_fill_manual(values = pal_hours) +
    scale_y_continuous(labels = scales::percent) +
    labs(title = "Spike hours: more misdemeanors, \nfewer felonies",
         subtitle = paste0("Public transport, 2020-2025.\nSpike hours: ",
                           paste0(SPIKE_START, "-", SPIKE_END, "h", collapse = " and "), "."),
         x = NULL, y = "% of the complaints", fill = NULL) +
    theme(legend.position = c(1,1), legend.justification = c(1,1),legend.key.size = unit(0.35, "cm"), plot.title.position = "plot")
}
  
p_severity <- plot_severity(severity)                                   
p_severity

save_png(p_severity, FIG_LEVELS, "p6_severity_spike_hours")
save_html(ggplotly(p_severity, tooltip = "text"), FIG_LEVELS, "p6_severity_spike_hours")



# P7
# The most common offences in the spike hours vs the other hours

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
  "N.Y.C. TRANSIT AUTH. R&R"       = "Transit rules (NYC Transit R&R)"
)

prep_offences <- function(df, n_top = n_top_offences) {
  d <- df |>
    filter(!is.na(hour), !cmplnt_fr_tm %in% times, !is.na(pd_desc)) |>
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
  d <- d |>
    filter(pd_desc %in% top$pd_desc) |>
    group_by(pd_desc) |>
    mutate(ratio = share[hour_group == "Spike hours"] / share[hour_group == "Other hours"]) |>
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
  
offences <- prep_offences(nypd_tr)
print(offences |> filter(hour_group == "Spike hours") |> arrange(desc(ratio)) |> select(offence, share, ratio))


# Plot
plot_offences <- function(offences) {
  ggplot(offences, aes(x = share, y = reorder(offence, ratio), fill = hour_group, text = hover)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    scale_fill_manual(values = pal_hours) +
    scale_x_continuous(labels = scales::percent) +
    labs(title = "Fare evasion accounts for a higher share of complaints\nduring spike hours (27% vs 19%)",
         subtitle = paste0("Public transport, 2020-2025. The ", n_top_offences," most common offences,\n",
                           "from the most over-represented in the spike hours to the least."),
         x = "% of the complaints in each group of hours", y = NULL, fill = NULL) +
    theme(legend.position = "top")
}

p_offences <- plot_offences(offences)                                   
p_offences

save_png(p_offences, FIG_LEVELS, "p7_top_offences", wide = TRUE)
save_html(ggplotly(p_offences, tooltip = "text"), FIG_LEVELS, "p7_top_offences")

# Possible extras:
#   - severity in public transport vs the rest of the city
#   - repeat P6 or P7 only for underage victims or only for school days, to link with 04_when.R