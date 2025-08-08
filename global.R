# # Load server detail objects into the global workspace.


# Define the app title.
applicationTitle <- "Public Data Browser"
internalSiteVersion <- T

library(shiny)
library(shinyjs)
library(shinycssloaders)
library(shinyWidgets)

library(bs4Dash)

library(dplyr)
library(data.table)
library(DT)
library(feather)

library(echarts4r)

