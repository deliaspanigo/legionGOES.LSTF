library(shiny)
library(shinyjs)
library(dplyr)
library(httr)
library(xml2)
library(stringr)
library(DT)
devtools::load_all()
#source("R/mod_goes_downloader.R")

ui <- fluidPage(
  shinyjs::useShinyjs(),

  titlePanel("Mi app principal"),

  mod_goes_lstf_01_ui("goesLSTF")
)

server <- function(input, output, session) {

  mod_goes_lstf_01_server("goesLSTF")

}

shinyApp(ui = ui, server = server)
