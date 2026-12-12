#===============================================================================
# app.R: Shiny app, follows the Sugiyama diagram (www/sugiyama_plan.jpeg)
#
# Each tab is one arrow of the diagram: the plot above the arrow on the left,
# the plot it leads to on the right. A click on the left plot changes the right one.
#   P1 -> P2   When        click an hour in P1: it is outlined in P2      (04_when.R)
#   P3 -> P5   Class days  P5 not developed yet                           (04_when.R)
#   P6 -> P7   What        click a level in P6: P7 shows its offences     (04_offence_level.R)
#   P4 -> P10  Where       click a borough in P4: P10 shows its precincts (04_where.R)
#   P8 -> P9   Stations    P9 not developed yet                           (04_where.R)
# P1 -> P4, P6, P9: these plots use the spike hours found in P1 (SPIKE_START, SPIKE_END in 04_setup.R)
#
# Each plot: the same dplyr + ggplot code as its script, then ggplotly().
# Changes to the scripts' code are marked "app:".
# To run it, from the project's folder: shiny::runApp("app")
#===============================================================================
# App structure and the clicks between plots written with AI help (Claude).
library(shiny)

# runApp("app") starts inside app/: go back to the project's root, so the setup finds R/ and data/
if (basename(getwd()) == "app") setwd("..")
source("R/04_setup.R")


# ------------ Data: the same rows as the 04 scripts ------------

# Victims with a valid age group and a known hour (young_tr in 04_when.R, vic_tr in the others)
young_tr <- nypd_tr |> filter(vic_age_group %in% names(pal_age), !is.na(hour))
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

# Only the spike hours (P10, P8)
spike_tr <- class_tr |> filter(hour_group == "Spike hours", !is.na(level))

# "6-9h and 13-17h", for the texts
SPIKE_TEXT <- paste0(SPIKE_START, "-", SPIKE_END, "h", collapse = " and ")


# ------------ P1. Hourly share (04_when.R, 1.1) ------------

minor_pct <- young_tr |> group_by(hour) |> summarise(percentage = mean(minor),
             n_minor = sum(minor), n_all = n(), .groups = "drop")

# app: hover text
minor_pct$hover <- paste0(minor_pct$hour, "h: ", scales::percent(minor_pct$percentage, accuracy = 0.1),
                          " under 18<br>(", scales::comma(minor_pct$n_minor), " of ",
                          scales::comma(minor_pct$n_all), " victims)")

# app: group = 1 keeps one line (the hover text would split it)
# app: the band goes from 0 to the top of the plot (ggplotly drops a band with -Inf/Inf)
p1 <- ggplot(minor_pct, aes(x = hour, y = percentage, text = hover, group = 1)) +
  annotate("rect", xmin = SPIKE_START - 0.5, xmax = SPIKE_END + 0.5,
           ymin = 0, ymax = max(minor_pct$percentage) * 1.05, fill = SPIKE_BAND) +
  geom_line(colour = ORANGE) +
  geom_point(colour = ORANGE) +
  scale_x_hours +   # app: every hour marked, as in the interactive plots
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(title = paste0("P1. Underage Victims on Public Transport",
                      "<br><sup>(per time of day, 2020-2025, n = ",
                      scales::comma(sum(minor_pct$n_minor)), " underage of ",
                      scales::comma(sum(minor_pct$n_all)), " victims)</sup>"),
       x = "Time of Day", y = "Percentage of Underage Victims")


# ------------ P2. Hour x weekday (04_when.R, 3) ------------

all_week <- young_tr |> count(weekday, hour)
all_week$weekday <- factor(all_week$weekday, levels = rev(week))
all_week$hover <- paste0(all_week$weekday, ", ", all_week$hour, "h: ", scales::comma(all_week$n), " victims")

# hour: the hour clicked in P1 (NULL = none)
plot_week <- function(hour) {
  p <- ggplot(all_week, aes(x = hour, y = weekday, fill = n, text = hover)) +
    geom_tile(colour = "white") +
    scale_fill_gradient(low = "white", high = ORANGE_TEXT, labels = scales::comma) +
    scale_x_hours +   # app: every hour marked
    labs(title = paste0("P2. Victims on Public Transport, by Weekday",
                        "<br><sup>(per time of day, totals 2020-2025, n = ",
                        scales::comma(sum(all_week$n)), " victims)</sup>"),
         x = "Time of Day", y = NULL, fill = "Victims") +
    theme(panel.grid = element_blank())

  # app: the hour clicked in P1, outlined
  if (!is.null(hour)) {
    p <- p + annotate("rect", xmin = hour - 0.5, xmax = hour + 0.5, ymin = 0.5, ymax = 7.5,
                      fill = NA, colour = NAVY, linewidth = 1)
  }
  p
}


# ------------ P3. Class days (04_when.R, 2) ------------

minor_days <- young_tr |>
  filter(school_day %in% names(pal_day)) |> group_by(school_day, hour) |>
  summarise(n_all = n(), n_minor = sum(minor), percentage = n_minor / n_all, .groups = "drop")
minor_days$school_day <- factor(minor_days$school_day, levels = names(pal_day))
minor_days$percent <- scales::percent(minor_days$percentage, accuracy = 0.1)

# expected value for Classes: all days without classes together (NO_CLASS_DAYS in the setup)
no_class_minor <- young_tr |> filter(school_day %in% NO_CLASS_DAYS) |> group_by(hour) |>
  summarise(percentage = mean(minor), .groups = "drop")

p3 <- ggplot(minor_days, aes(x = hour, y = percentage, colour = school_day,
                             group = school_day, percent = percent, n = n_minor)) +
  # app: band from 0 to the top of the plot, as in P1
  annotate("rect", xmin = SPIKE_START - 0.5, xmax = SPIKE_END + 0.5,
           ymin = 0, ymax = max(minor_days$percentage) * 1.05, fill = SPIKE_BAND) +
  peak_line(no_class_minor, "percentage", "days without classes", pal_day) +
  geom_line() +
  geom_point() +
  scale_x_hours +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(title = paste0("P3. Underage Victims on Public Transport, by Kind of Day",
                      "<br><sup>(per time of day, 2020-2025, n = ",
                      scales::comma(sum(minor_days$n_minor)), " underage victims)</sup>"),
       x = "Time of Day", y = "Percentage of Underage Victims", colour = "Kind of day")


# ------------ P6. Severity (04_offence_level.R) ------------

prep_severity <- function(df) {
  d <- df |>
    filter(law_cat_cd %in% LEVEL) |>
    count(law_cat_cd, hour_group, name = "n") |>
    group_by(hour_group) |>
    mutate(share = n / sum(n)) |>
    ungroup() |>
    mutate(level = factor(law_cat_cd, levels = LEVEL, labels = c("Felony", "Misdemeanor", "Violation")))

  d$hover <- paste0(d$hour_group, ", ", d$level,
                    "\nn = ", scales::comma(d$n),
                    "\n", scales::percent(d$share, accuracy = 0.1), " of the complaints in these hours")
  d
}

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

# app: P6 title (plotly drops the subtitle); key = the level that a click sends to P7
p6 <- plot_severity(prep_severity(young_tr)) +
  aes(key = level) +
  labs(title = paste0("P6. Spike hours: more misdemeanors, fewer felonies",
                      "<br><sup>(victims on public transport, 2020-2025, spike hours: ", SPIKE_TEXT, ")</sup>"))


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

  top <- d |>
    group_by(pd_desc) |>
    summarise(total = sum(n), .groups = "drop") |>
    arrange(desc(total)) |>
    slice_head(n = n_top)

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


# ------------ P4. Boroughs (04_where.R, W1) ------------

boro <- class_tr |>
  filter(!is.na(borough)) |>
  count(borough, hour_group) |>
  group_by(hour_group) |>
  mutate(share = n / sum(n)) |>
  ungroup()

# app: hover text
boro$hover <- paste0(boro$borough, ", ", boro$hour_group, "<br>",
                     scales::percent(boro$share, accuracy = 0.1), " of these hours' victims (n = ",
                     scales::comma(boro$n), ")")

# app: key = the borough that a click sends to P10
p4 <- ggplot(boro, aes(x = share, y = borough, fill = hour_group, text = hover, key = borough)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  scale_y_discrete(limits = rev) +
  scale_fill_manual(values = pal_hours, breaks = names(pal_hours)) +
  scale_x_continuous(labels = scales::percent) +
  labs(title = paste0("P4. Victims on Public Transport, by Borough",
                      "<br><sup>(days with classes, 2020-2025, n = ", scales::comma(sum(boro$n)), " victims)</sup>"),
       x = "Share of each group's victims", y = NULL, fill = NULL) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())


# ------------ P10. Precincts (04_where.R, W2) ------------

# borough: the borough clicked in P4 (NULL = the whole city)
plot_precincts <- function(borough) {
  d <- spike_tr
  if (!is.null(borough)) d <- d |> filter(borough == !!borough)   # app: only the clicked borough

  pct <- d |>
    filter(!is.na(addr_pct_cd)) |>
    mutate(precinct = paste0("Precinct ", addr_pct_cd, ", ", borough)) |>
    count(precinct, level) |>
    group_by(precinct) |>
    mutate(total = sum(n)) |>
    ungroup()

  top_pct <- pct |> distinct(precinct, total) |> slice_max(total, n = 10, with_ties = FALSE)
  pct <- pct |> filter(precinct %in% top_pct$precinct)

  where <- if (is.null(borough)) "the whole city" else borough
  ggplot(pct, aes(x = n, y = reorder(precinct, total), fill = level,
                  text = paste0(precinct, "\n", level, ": ", n, " of ", total, " victims"))) +
    geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
    geom_text(data = top_pct, aes(x = total, y = reorder(precinct, total), label = total),
              inherit.aes = FALSE, hjust = -0.2, size = TEXT_SIZE, colour = TEXT_2,
              nudge_x = max(top_pct$total) * 0.04) +   # app: plotly ignores hjust
    scale_fill_manual(values = pal_level) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
    labs(title = paste0("P10. Precincts with the Most Spike-Hour Victims, ", where,
                        "<br><sup>(public transport, days with classes, 2020-2025, the top 10)</sup>"),
         x = "Spike-hour victims", y = NULL, fill = NULL) +
    theme(legend.position = "top", panel.grid.major.y = element_blank())
}


# ------------ P8. Stations (04_where.R, W3) ------------

st <- spike_tr |>
  filter(prem_typ_desc == "TRANSIT - NYC SUBWAY", !is.na(station_name),
         !grepl("^DISTRICT", station_name)) |>   # transit district offices are not stations
  mutate(station = paste0(tools::toTitleCase(tolower(station_name)), " (", addr_pct_cd, ")")) |>
  count(station, level) |>
  group_by(station) |>
  mutate(total = sum(n)) |>
  ungroup()

top_st <- st |> distinct(station, total) |> slice_max(total, n = 10, with_ties = FALSE)
st <- st |> filter(station %in% top_st$station)

# app: hover text, as in P10
p8 <- ggplot(st, aes(x = n, y = reorder(station, total), fill = level,
                     text = paste0(station, "\n", level, ": ", n, " of ", total, " victims"))) +
  geom_col(width = 0.75, position = position_stack(reverse = TRUE)) +
  geom_text(data = top_st, aes(x = total, y = reorder(station, total), label = total),
            inherit.aes = FALSE, hjust = -0.2, size = TEXT_SIZE, colour = TEXT_2,
            nudge_x = max(top_st$total) * 0.04) +   # app: plotly ignores hjust
  scale_fill_manual(values = pal_level) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = paste0("P8. Subway Stations with the Most Spike-Hour Victims",
                      "<br><sup>(days with classes, 2020-2025, the top 10, precinct in brackets)</sup>"),
       x = "Spike-hour victims", y = NULL, fill = NULL) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())


# ------------ UI ------------

PLOT_H <- "460px"

# The line above the right plot: what the click on the left plot changed, and a reset link
arrow_note <- function(id) {
  div(style = paste0("color:", TEXT_2, "; min-height: 24px;"),
      "← ", textOutput(paste0(id, "_note"), inline = TRUE), " ",
      actionLink(paste0(id, "_reset"), "Reset"))
}

# A plot of the diagram that is not developed yet
placeholder <- function(title, text) {
  div(style = paste0("height:", PLOT_H, "; border: 2px dashed ", CONTEXT,
                     "; border-radius: 6px; padding: 30px; color:", TEXT_2, ";"),
      h4(title), p("Not developed yet."), p(text))
}

ui <- navbarPage(
  "NYPD complaints on public transport",

  tabPanel("Plan",
           fluidPage(
             fluidRow(
               column(6, img(src = "sugiyama_plan.jpeg", width = "100%")),
               column(6,
                      h3("How the app follows our diagram"),
                      p("The diagram goes from the data (top) to the four ways of grouping it,",
                        "then to the plots and this app (bottom)."),
                      p("Each tab is one arrow between two plots: the plot above the arrow is on the left,",
                        "the plot it leads to is on the right. Click the left plot to change the right one."),
                      tags$ul(
                        tags$li(strong("P1 → P2, When:"), " click an hour in P1, it is outlined in P2"),
                        tags$li(strong("P3 → P5, Class days:"), " P5 not developed yet"),
                        tags$li(strong("P6 → P7, What:"), " click a level in P6, P7 shows its offences"),
                        tags$li(strong("P4 → P10, Where:"), " click a borough in P4, P10 shows its precincts"),
                        tags$li(strong("P8 → P9, Stations:"), " P9 not developed yet")
                      ),
                      p("The arrows from P1 to P4, P6 and P9: these plots use the spike hours found in P1, ",
                        strong(SPIKE_TEXT), ".")
               )
             )
           )
  ),

  tabPanel("P1 → P2  When",
           fluidPage(
             h3("When are victims on public transport at an anomalous risk?"),
             fluidRow(
               column(6, div(style = "min-height: 24px;"), plotlyOutput("p1", height = PLOT_H)),
               column(6, arrow_note("p2"), plotlyOutput("p2", height = PLOT_H))
             )
           )
  ),

  tabPanel("P3 → P5  Class days",
           fluidPage(
             h3("Do the spikes follow the school calendar?"),
             fluidRow(
               column(6, p(style = paste0("color:", TEXT_2, "; min-height: 24px;"),
                           "Click a kind of day in the legend to show or hide it."),
                      plotlyOutput("p3", height = PLOT_H)),
               column(6, div(style = "min-height: 24px;"),
                      placeholder("P5. Under-18 victims by borough",
                                  "It will show the boroughs of the under-18 victims, for the kind of day chosen in P3."))
             )
           )
  ),

  tabPanel("P6 → P7  What",
           fluidPage(
             h3("Which offences are behind the spikes?"),
             fluidRow(
               column(6, div(style = "min-height: 24px;"), plotlyOutput("p6", height = PLOT_H)),
               column(6, arrow_note("p7"), plotlyOutput("p7", height = PLOT_H),
                      radioButtons("p7_who", NULL, inline = TRUE,
                                   c("Victims" = "victims", "All complaints (with fare evasion)" = "all")))
             )
           )
  ),

  tabPanel("P4 → P10  Where",
           fluidPage(
             h3("Where are the spike-hour victims, on days with classes?"),
             fluidRow(
               column(6, div(style = "min-height: 24px;"), plotlyOutput("p4", height = PLOT_H)),
               column(6, arrow_note("p10"), plotlyOutput("p10", height = PLOT_H))
             )
           )
  ),

  tabPanel("P8 → P9  Stations",
           fluidPage(
             h3("Which subway stations have the most spike-hour victims?"),
             fluidRow(
               column(6, div(style = "min-height: 24px;"), plotlyOutput("p8", height = PLOT_H)),
               column(6, div(style = "min-height: 24px;"),
                      placeholder("P9. Spike-hour victims per rider",
                                  paste0("It will divide each station's spike-hour victims by its MTA riders ",
                                         "at the same hours (data/mta_hourly.rds, already loaded by 04_setup.R), ",
                                         "using the spike hours of P1 (", SPIKE_TEXT, ").")))
             )
           )
  )
)


# ------------ Server ------------

server <- function(input, output, session) {

  # What each click chose (NULL = nothing chosen yet)
  hour_pick    <- reactiveVal(NULL)   # P1 -> P2
  level_pick   <- reactiveVal(NULL)   # P6 -> P7
  borough_pick <- reactiveVal(NULL)   # P4 -> P10

  # The last click on each plot that leads to another
  observeEvent(event_data("plotly_click", source = "p1", priority = "event"), {
    hour_pick(event_data("plotly_click", source = "p1")$x)        # x: the hour
  })
  observeEvent(event_data("plotly_click", source = "p6", priority = "event"), {
    level_pick(event_data("plotly_click", source = "p6")$key)     # key: the level
  })
  observeEvent(event_data("plotly_click", source = "p4", priority = "event"), {
    borough_pick(event_data("plotly_click", source = "p4")$key)   # key: the borough
  })

  observeEvent(input$p2_reset,  hour_pick(NULL))
  observeEvent(input$p7_reset,  level_pick(NULL))
  observeEvent(input$p10_reset, borough_pick(NULL))

  # P1 -> P2. When
  output$p1 <- renderPlotly({
    ggplotly(p1, tooltip = "text", source = "p1") |> event_register("plotly_click")
  })
  output$p2_note <- renderText({
    if (is.null(hour_pick())) "Click an hour in P1 to outline it here."
    else paste0("Outlined: ", hour_pick(), "h, clicked in P1.")
  })
  output$p2 <- renderPlotly({
    ggplotly(plot_week(hour_pick()), tooltip = "text")
  })

  # P3 -> P5. Class days
  output$p3 <- renderPlotly({
    p <- ggplotly(p3, tooltip = c("colour", "x", "percent", "n"))
    # Only Classes and Weekend on by default (as in 04_when.R)
    for (i in seq_along(p$x$data)) {
      if (isTRUE(p$x$data[[i]]$name %in% c("Holiday/Recess", "Summer Break", "COVID"))) {
        p$x$data[[i]]$visible <- "legendonly"
      }
    }
    p
  })

  # P6 -> P7. What
  output$p6 <- renderPlotly({
    ggplotly(p6, tooltip = "text", source = "p6") |> event_register("plotly_click")
  })
  output$p7_note <- renderText({
    if (is.null(level_pick())) "Click a level in P6 to keep only its offences. Now: every level."
    else paste0("Now: ", tolower(level_pick()), " complaints only, clicked in P6.")
  })
  output$p7 <- renderPlotly({
    df  <- if (input$p7_who == "victims") young_tr else all_tr
    who <- if (input$p7_who == "victims") "Victims on public transport" else "All complaints on public transport"
    level <- level_pick()
    if (!is.null(level)) df <- df |> filter(law_cat_cd == toupper(level))

    title <- paste0("P7. The ", n_top_offences, " Most Common ",
                    if (!is.null(level)) paste0(level, " "), "Offences",
                    "<br><sup>(", tolower(who), ", 2020-2025, most over-represented in the spike hours on top)</sup>")
    ggplotly(plot_offences(prep_offences(df), title, who), tooltip = "text")
  })

  # P4 -> P10. Where
  output$p4 <- renderPlotly({
    ggplotly(p4, tooltip = "text", source = "p4") |> event_register("plotly_click")
  })
  output$p10_note <- renderText({
    if (is.null(borough_pick())) "Click a borough in P4 to see its precincts. Now: the whole city."
    else paste0("Now: ", borough_pick(), ", clicked in P4.")
  })
  output$p10 <- renderPlotly({
    ggplotly(plot_precincts(borough_pick()), tooltip = "text")
  })

  # P8 -> P9. Stations (P9 not developed yet)
  output$p8 <- renderPlotly({
    ggplotly(p8, tooltip = "text")
  })

  # The plots that are clicked are drawn at the start, even in a hidden tab:
  # plotly only sends clicks from a plot that is already drawn (otherwise it warns)
  for (id in c("p1", "p6", "p4")) outputOptions(output, id, suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
