#===============================================================================
# 04_offence_level.R: which offences are behind the spikes
#   Plot 1: each offence level (felony, misdemeanor, violation) across the hours, public transport
#===============================================================================
# Data preparation written with AI help (data manipulation only).
source("R/04_setup.R")

#----------------------------------------------------
# Plot 1
# For each level and hour:
#   n complaints
#   share_of_level share of that level's complaints that happen in this hour
#   share_in_hour  share of this hour's complaints that are of this level
#----------------------------------------------------
prep_levels_hour <- function(df) {
  d <- df |>
    filter(!is.na(hour), law_cat_cd %in% LEVEL) |>
    count(law_cat_cd, hour, name = "n") |>
    tidyr::complete(law_cat_cd = LEVEL, hour = 0:23, fill = list(n = 0L)) |>
    group_by(law_cat_cd) |>
    mutate(share_of_level = n / sum(n)) |>
    group_by(hour) |>
    mutate(share_in_hour = n / sum(n)) |>
    ungroup() |>
    mutate(level = factor(law_cat_cd, levels = LEVEL, labels = c("Felony", "Misdemeanor", "Violation")),
           hour_group = ifelse(hour %in% SPIKE_HOURS, "Spike hours", "Other hours")) #
  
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

# Choose which share to show (share_of_level or share_in_hour).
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


# Próximos plots (a fazer)

# Prioridade:
# P6: gravidade nas horas de pico vs outras horas (diagrama)
#   % de felony / misdemeanor / violation em cada hour_group (os dados já têm hour_group)

# P7: que ofensas específicas estão por trás dos picos, vem do P6 (diagrama + plano do Rafa)
#   % de cada ofensa (ofns_desc ou pd_desc) nas horas de pico vs outras horas,

# Extras possíveis (só se houver tempo):
#   - gravidade nos transportes (plano do Rafa: confirmar com ele se é por tipo de transporte,
#     metro/autocarro/paragem com prem_typ_desc, ou transportes vs resto da cidade)
#   - repetir o P6 ou o P7 só para vítimas menores ou só para dias de aulas, para ligar ao 04_when.R
#
# O Plot 1 (níveis ao longo das horas, plano do Rafa) não estava no diagrama: decidir se fica ou se é substituído pelo P6