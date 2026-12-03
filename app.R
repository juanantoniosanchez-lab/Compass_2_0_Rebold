# ---- app.R ----

# Cargar librerías
if (!require("shiny")) install.packages("shiny")
if (!require("shinydashboard")) install.packages("shinydashboard")
if (!require("shinyjs")) install.packages("shinyjs")


# Cargar librerías
library(shiny)
library(shinydashboard)
library(shinyjs)

source("ui.R")
source("server.R")
source("login_module.R")

# Lanzar app
shinyApp(ui = ShinyUi, server = ShinyServer)
