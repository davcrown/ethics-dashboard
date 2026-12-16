# Rice University (RUPD) Safety Analytics
#
# Shiny loads everything in R/ before this file:
#   lookups.R  charge, location and disposition groupings    overview.R, charts.R, map.R, tables.R, notices.R  what each tab shows
#   privacy.R  rules for small counts and sensitive charges
#   data.R     loads and cleans the CSVs in data/            ui.R, server.R             layout and filters
library(shiny)
library(leaflet)
library(plotly)
library(ggplot2)
library(dplyr)
library(lubridate)
library(readr)
library(tidyr)
library(stringr)
library(DT)

dashboard <- load_dashboard("data")

shinyApp(build_ui(dashboard), build_server(dashboard))
