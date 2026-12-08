#===============================================================================
# app.R: Shiny app, follows the diagram 
#   1. Overview  P1 hourly share -> P3 class days (04_when.R)
#   2. When      P2 hour x weekday (04_when.R)
#   3. What      P6 severity -> P7 top offences (04_offence_level.R)
#   4. Where     P4 boroughs -> P10 precincts (04_where.R)
#                P8 stations -> P9 per rider (map)
#                P5 under-18 by borough
#
# Each plot: one plotlyOutput() in the ui and one renderPlotly() in the server with the same dplyr + ggplot code as its script, then ggplotly().
# Filters (inputs) to be decided later.
#===============================================================================
# App structure written with AI help (no plots).
library(shiny)

# runApp("app") starts inside app/: go back to the project's root, so the setup finds R/ and data/
if (basename(getwd()) == "app") setwd("..")
source("R/04_setup.R")

# ------------ UI ------------
# One plot: its title, a short text and the plot
plot_box <- function(id, title, text = NULL) {
  tagList(
    h3(title),
    if (!is.null(text)) p(text),
    plotlyOutput(id),
    hr()
  )
}

ui <- navbarPage(
  "NYPD complaints on public transport",
  
  tabPanel("1. Overview",
           fluidPage(
             img(src = "sugiyama_plan.jpeg", width = "60%"),   # where each plot sits in the diagram
             plot_box("p1", "P1. Hourly share"),
             plot_box("p3", "P3. Class days")
           )
  ),
  
  tabPanel("2. When",
           fluidPage(
             plot_box("p2", "P2. Hour x weekday")
           )
  ),
  
  tabPanel("3. What",
           fluidPage(
             plot_box("p6", "P6. Severity"),
             plot_box("p7", "P7. Top offences")
           )
  ),
  
  tabPanel("4. Where",
           fluidPage(
             plot_box("p4",  "P4. Boroughs"),
             plot_box("p10", "P10. Precincts"),
             plot_box("p8",  "P8. Stations"),
             plot_box("p9",  "P9. Per rider (map)"),   # the map may need leafletOutput() instead
             plot_box("p5",  "P5. Under-18 victims by borough")
           )
  )
)

# ------------ Server ------------
server <- function(input, output) {
  
  # 1. Overview
  output$p1 <- renderPlotly({ NULL })   
  output$p3 <- renderPlotly({ NULL })   
  
  # 2. When
  output$p2 <- renderPlotly({ NULL })   
  
  # 3. What
  output$p6 <- renderPlotly({ NULL })   
  output$p7 <- renderPlotly({ NULL })   
  
  # 4. Where
  output$p4  <- renderPlotly({ NULL })  
  output$p10 <- renderPlotly({ NULL })  
  output$p8  <- renderPlotly({ NULL })  
  output$p9  <- renderPlotly({ NULL })  
  output$p5  <- renderPlotly({ NULL })  
}

shinyApp(ui, server)