# ==============================================================================
# MODULO SELECTOR - GOES LSTF
# Cambiar aquí qué versión LSTF está "en cancha".
# ==============================================================================

#' Selector UI - GOES LSTF
#'
#' @param id ID del módulo Shiny.
#'
#' @export
mod_goes_lstf_selected_ui <- function(id) {
  ns <- shiny::NS(id)

  mod_goes_lstf_04_python_ui(ns("lstf_core"))
}


#' Selector Server - GOES LSTF
#'
#' @param id ID del módulo Shiny.
#' @param str_folder_path_data_raw Carpeta data_raw.
#'
#' @export
mod_goes_lstf_selected_server <- function(id, str_folder_path_data_raw) {
  shiny::moduleServer(id, function(input, output, session) {

    mod_goes_lstf_04_python_server(
      id = "lstf_core",
      str_folder_path_data_raw = str_folder_path_data_raw
    )

  })
}
