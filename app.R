library(shiny)
library(readxl)
library(writexl)

ui <- navbarPage(
  "Production Planning",
  tabPanel("Learning Curve", learning_ui("learning")),
  tabPanel("Forecasting", forecasting_ui("forecasting")),
  tabPanel("Aggregate Planning", aggregate_planning_ui("aggregate_planning")),
  tabPanel("Facility Layout", facility_layout_ui("facility_layout")),
  tabPanel("Facility Location", facility_location_ui("facility_location")),
  tabPanel("Inventory Planning", inventory_planning_ui("inventory_planning"))
)

server <- function(input, output, session) {
  learning_server("learning")
  forecasting_server("forecasting")
  aggregate_planning_server("aggregate_planning")
  facility_layout_server("facility_layout")
  facility_location_server("facility_location")
  inventory_planning_server("inventory_planning")
}

shinyApp(ui, server)
