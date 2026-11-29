# Hypothesis 4: interactive figures

library(ggplot2)
library(plotly)

# Run the H4 script first, so felony_top, monthly and the colours already exist
source("R/Hypothesis_4.R")

# Folder for the interactive figures
fig_dir <- "fig/03_interactive/hypothesis_4"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

# -------------------------------------------------------------
# Interactive 1. Station ranking
# -------------------------------------------------------------

# The numbers next to the bars move into the hover box
# The legend names the two groups in words, and clicking an entry hides that group
ranking <- ggplot(felony_top |>
                    mutate(status = ifelse(missed, "Missed by the total", "Also in the top 15 by all complaints")),
                  aes(x = felonies, y = reorder(station, felonies), fill = status,
                      text = paste0(station,
                        "\nFelonies: ",felonies, " (#", rank_felonies, ")", 
                        "\nAll complaints: ", scales::comma(total), " (#", rank_total, ")", 
                        "\nFare evasion and transit rules: ", pct_fare_rule, "% of its complaints"))) +
  geom_col(width = 0.7) +
  scale_fill_manual(values = c("Also in the top 15 by all complaints" = "grey75", "Missed by the total" = dv_blue), name = NULL) +
  labs(title = paste0("The total misses ", n_missed, " of the ", n_top_stations, " subway stations with the most felonies") , x = paste0("Felonies, ", min(recent_years), "-", max(recent_years)), y = NULL) +
  theme_minimal(base_size = 12) 

fig_1 <- ggplotly(ranking, tooltip = "text")
fig_1 

htmlwidgets::saveWidget(fig_1, file.path(fig_dir, "h4_interactive_ranking.html"), selfcontained = TRUE)

# -------------------------------------------------------------
# Interactive 2. Complaints per month
# -------------------------------------------------------------

# A long time series.
# The unified hover shows both groups in the same month, and the range slider zooms into a period, such as the jump of October 2023.
fig_2 <- plot_ly(monthly, x = ~month, y = ~n, color = ~group,
                   colors = c("Fare evasion and transit rules" = dv_orange, "Felonies" = dv_dark),
        type = "scatter", mode = "lines",
        hovertemplate = "%{y:,} complaints<extra>%{fullData.name}</extra>") |>
  layout(
    title = "Fare evasion and transit rules jumped in October 2023, felonies stayed flat",
    hovermode = "x unified",
    xaxis = list(title = "Month of report"),
    yaxis = list(title = "Complaints per month")) |>
  rangeslider()
fig_2

htmlwidgets::saveWidget(fig_2, file.path(fig_dir,"h4_interactive_monthly.html"), selfcontained = TRUE)

