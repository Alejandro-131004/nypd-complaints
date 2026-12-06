#===============================================================================
# 04_where.R: where the spike-hour victims are (boroughs, precincts, stations)
# Last layer of the transit sequence:
#   when (04_when.R) -> offence level (04_offence_level.R) -> where (this file)
#
# Group studied: public transport victims of every age (04_when.R 2.2 showed the
# spike hours are not only an under-18 issue), on days with classes
#   Spike hours (ORANGE): SPIKE_HOURS, 6-9h and 13-17h
#   Other hours (NAVY):   the comparison, same days
#
# W1 boroughs: share of the city's spike-hour victims vs share of its other-hour victims
# W2 boroughs: severity of the spike-hour complaints (felony, misdemeanor, violation)
# W3 precincts: the 10 with the most spike-hour victims, by severity
# W4 stations: the 10 subway stations with the most spike-hour victims, by severity
# W5 stations per rider: spike-hour victims per million MTA entries, weekdays
#===============================================================================
# Data preparation and the station matching (W4, W5) written with AI help.
source("R/04_setup.R")

# ------------ Data ------------

# Victims with a valid age group and a known hour (same rows as young_tr in 04_when.R),
# on days with classes only
vic_tr <- nypd_tr |> filter(vic_age_group %in% names(pal_age), !is.na(hour))
class_tr <- vic_tr |> filter(classes == "Classes")

# Offence levels, same colours as 1_levels_by_hour (04_offence_level.R)
LEVEL_NAMES <- c("Felony", "Misdemeanor", "Violation")
pal_level <- c(Felony = NAVY, Misdemeanor = BLUE, Violation = LIGHT_BLUE)
class_tr$level <- factor(class_tr$law_cat_cd, levels = LEVEL, labels = LEVEL_NAMES)

# "STATEN ISLAND" -> "Staten Island"
nice_boro <- function(x) tools::toTitleCase(tolower(x))

# Subtitle text with the number of victims behind each group
n_text <- function(d) {
  paste0("n = ", scales::comma(sum(d$hour_group == "Spike hours")), " spike-hour and ",
         scales::comma(sum(d$hour_group == "Other hours")), " other-hour victims")
}

# plotly drops subtitles, so in the HTML the subtitle goes under the title (as in 04_when.R)
to_html <- function(p) {
  p <- p + labs(title = paste0(gsub("\n", " ", p$labels$title), "<br><sup>",
                               gsub("\n", " ", p$labels$subtitle), "</sup>"),
                subtitle = NULL)
  ggplotly(p, tooltip = "text")
}

# Legend on top with small keys (so it fits a one-column figure), no horizontal grid
legend_top <- theme(legend.position = "top", legend.justification = "left",
                    legend.key.size = unit(0.35, "cm"),
                    legend.text = element_text(size = rel(0.8)),
                    panel.grid.major.y = element_blank(),
                    plot.margin = margin(5.5, 12, 5.5, 5.5))
