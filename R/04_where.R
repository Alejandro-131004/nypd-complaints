#===============================================================================
# 04_where.R: where the spike-hour victims are (boroughs, precincts, stations)
# Last layer of the transit sequence:
#   when (04_when.R) -> offence level (04_offence_level.R) -> where (this file)
#
# Victims of every age on public transport, on days with classes
# (04_when.R 2.2: the spike hours are not only an under-18 issue)
#   Spike hours (ORANGE): 6-9h and 13-17h
#   Other hours (NAVY):   the comparison, same days
#
# W1 boroughs: share of the spike-hour victims vs share of the other-hour victims
# W2 boroughs: severity of the spike-hour complaints
# W3 precincts: the 10 with the most spike-hour victims, by severity
# W4 subway stations: the 10 with the most spike-hour victims, by severity
# W5 subway stations per rider (MTA), the only interactive one
#===============================================================================
# Station matching (W4, W5) written with AI help.
source("R/04_setup.R")


# ------------ Data ------------

# Victims with a valid age group and a known hour, on days with classes
vic_tr   <- nypd_tr |> filter(vic_age_group %in% names(pal_age), !is.na(hour))
class_tr <- vic_tr |> filter(classes == "Classes")

# "STATEN ISLAND" -> "Staten Island"
class_tr$borough <- tools::toTitleCase(tolower(class_tr$boro_nm))

# Offence level, with the same colours as 1_levels_by_hour (04_offence_level.R)
class_tr$level <- factor(class_tr$law_cat_cd, levels = LEVEL,
                         labels = c("Felony", "Misdemeanor", "Violation"))
pal_level <- c(Felony = NAVY, Misdemeanor = BLUE, Violation = LIGHT_BLUE)

# Only the spike hours (W2, W3, W4)
spike_tr <- class_tr |> filter(hour_group == "Spike hours", !is.na(level))


# ------------ W1. Boroughs: spike hours vs other hours ------------

# Share of each group's victims in each borough.
# Orange longer than navy = more than the borough's usual share at the spiker hours

boro <- class_tr |> 
  filter(!is.na(borough)) |>
  count(bourgh, hour_group) |>
  group_by(hout_group) |>
  mutate(share = n / sum(n)) |>
  ungroup()
boro

p_boro <-ggplot(boro, aes(x=share, y=bourghm, fill=hour_group)) + 
  geom_col(position = position_dodge(width = 0.8), width = 0.7) + 
  scale_y_discrete(limits = rev) + 
  scale_fill_manual(values = pal_hours, breaks = names(pal_hours)) + #spike hours first
  scale_x_continuous(labels = scales::percent) + 
  labs(title = "Victims on Public Transport, by Borough",
       subtitle = paste0("Days with classes, 2020-2025\n",
                         "n= ", scales::comma(sum(boro$n)), " victims"),
       x = "Share of each group's victims", y = NULL, fill = NULL) + 
  THEME(legend.position = "top", panel.grid.major.y= element_blank())
p_boro

save_png(p_boro, FIG_WHERE, "1_boroughs", caption = CAP_NYPD_CAL)




















