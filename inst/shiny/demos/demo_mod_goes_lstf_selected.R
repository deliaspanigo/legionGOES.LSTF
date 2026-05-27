# ============================================================
# APP COMPLETA DE EJEMPLO
# ============================================================
devtools::load_all()
ui <- fluidPage(
  mod_goes_lstf_selected_ui(id = "earth")
)

server <- function(input, output, session) {

  # str_folder_data_raw <-   "C:/Users/Legion/AppData/Local/LegionGOES_LAB_0.3.0/data_raw"
  # ststr_folder_path_data_rawr_folder_data_proc <-  "C:/Users/Legion/AppData/Local/LegionGOES_LAB_0.3.0/data_proc"
  cfg <- legionGOES.config::legion_config_bootstrap()
  str_folder_path_data_raw <- cfg$paths$data_raw_dir

  mod_goes_lstf_selected_server(id = "earth", str_folder_path_data_raw = str_folder_path_data_raw)
}

shinyApp(ui, server)
