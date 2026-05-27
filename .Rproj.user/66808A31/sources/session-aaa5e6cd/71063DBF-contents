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

  mod_goes_lstf_06_python_ui("goesLSTF")
)

server <- function(input, output, session) {

  # str_folder_data_raw <-  "C:/Users/Legion/AppData/Local/LegionGOES_lab_0.0.3/data_raw"
  # str_folder_data_proc <-  "C:/Users/Legion/AppData/Local/LegionGOES_lab_0.0.3/data_proc"
  cfg <- legionGOES.config::legion_config_bootstrap()
  str_folder_path_data_raw <- cfg$paths$data_raw_dir

  mod_goes_lstf_06_python_server(id = "goesLSTF", str_folder_path_data_raw = str_folder_path_data_raw)

}

shinyApp(ui = ui, server = server)
