library(shiny)
library(readxl)

ui <- navbarPage(
  "Production Planning",
  tabPanel("Learning Curve", learning_ui("learning")),
  tabPanel("Forecasting", forecasting_ui("forecasting")),
  tabPanel("Aggregate Planning", aggregate_planning_ui("aggregate_planning"))
)

server <- function(input, output, session) {
  learning_server("learning")
  forecasting_server("forecasting")
  aggregate_planning_server("aggregate_planning")
}

shinyApp(ui, server)