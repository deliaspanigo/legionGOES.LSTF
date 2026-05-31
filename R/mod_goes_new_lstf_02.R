# library(shiny)
# library(bslib)
# library(leaflet)
# library(DT)
#
# library(legionGOES.downloader)
#
# # ==============================================================================
# # SOURCE MODULES / HELPERS
# # ==============================================================================
#
# if (file.exists("mod_lstf_map_01.R")) {
#   source("mod_lstf_map_01.R")
# } else {
#   source(file.path("R", "mod_lstf_map_01.R"))
# }
#
# if (file.exists("mod_goes_03_run_python.R")) {
#   source("mod_goes_03_run_python.R")
# } else {
#   source(file.path("R", "mod_goes_03_run_python.R"))
# }
#
# if (file.exists("mod_lstf_maps_cyan.R")) {
#   source("mod_lstf_maps_cyan.R")
# } else {
#   source(file.path("R", "mod_lstf_maps_cyan.R"))
# }
#
# if (file.exists("fn_get_proc_file_names.R")) {
#   source("fn_get_proc_file_names.R")
# } else {
#   source(file.path("R", "fn_get_proc_file_names.R"))
# }
#
# # ==============================================================================
# # UI
# # ==============================================================================
#
# ui <- page_fillable(
#   theme = bs_theme(version = 5),
#   padding = 0,
#
#   div(
#     class = "d-flex flex-column vh-100 overflow-hidden",
#     style = "min-height: 0;",
#
#     div(
#       class = "d-flex align-items-center px-3 py-2 border-bottom flex-shrink-0",
#
#       h2("LSTF", class = "m-0 me-4"),
#
#       uiOutput("botones")
#     ),
#
#     div(
#       class = "flex-shrink-0",
#       uiOutput("detalle_mapa")
#     ),
#
#     div(
#       class = "flex-grow-1 overflow-hidden",
#       style = "min-height: 0;",
#
#       # ------------------------------------------------------------------------
#       # ORANGE MODULES
#       # IMPORTANT:
#       # These modules are mounted once and only hidden/shown.
#       # Do not put them inside renderUI(), otherwise they get destroyed.
#       # ------------------------------------------------------------------------
#
#       conditionalPanel(
#         condition = "output.es_parametros",
#         class = "h-100",
#         style = "height: 100%; min-height: 0; overflow: hidden; padding: 8px;",
#         legionGOES.downloader::mod_goes_01_params_ui("goes_params")
#       ),
#
#       conditionalPanel(
#         condition = "output.es_descarga",
#         class = "h-100",
#         style = "height: 100%; min-height: 0; overflow: hidden; padding: 8px;",
#         legionGOES.downloader::mod_goes_02_download_ui("goes_download")
#       ),
#
#       conditionalPanel(
#         condition = "output.es_run_python",
#         class = "h-100",
#         style = "height: 100%; min-height: 0; overflow: hidden; padding: 8px;",
#         mod_goes_03_run_python_ui("goes_run")
#       ),
#
#       # ------------------------------------------------------------------------
#       # MAP MODULES
#       # Also mounted once and only hidden/shown.
#       # ------------------------------------------------------------------------
#
#       conditionalPanel(
#         condition = "output.es_mapa_01",
#         class = "h-100",
#         style = "height: 100%; min-height: 0; overflow: hidden;",
#         mod_lstf_map_01_ui("map_01")
#       ),
#
#       conditionalPanel(
#         condition = "output.es_mapa_02",
#         class = "h-100",
#         style = "height: 100%; min-height: 0; overflow: hidden;",
#         mod_lstf_map_02_ui("map_02")
#       ),
#
#       conditionalPanel(
#         condition = "output.es_mapa_03",
#         class = "h-100",
#         style = "height: 100%; min-height: 0; overflow: hidden;",
#         mod_lstf_map_03_ui("map_03")
#       )
#     )
#   )
# )
#
# # ==============================================================================
# # SERVER
# # ==============================================================================
#
# server <- function(input, output, session) {
#
#   ######################################
#   # CONFIG
#   ######################################
#
#   cfg <- legionGOES.config::legion_config_bootstrap()
#
#   str_folder_path_data_raw <- cfg$paths$data_raw_dir
#   str_folder_path_data_proc <- cfg$paths$data_proc_dir
#
#   python_exe <- cfg$paths$python_exe
#   python_code <- cfg$paths$python_code
#
#   if (is.null(python_code) || !nzchar(python_code)) {
#     python_code <- file.path(cfg$paths$legion_home, "python_code")
#   }
#
#   Sys.setenv(
#     LEGION_GOES_PYTHON_EXE  = python_exe,
#     LEGION_GOES_PYTHON_CODE = python_code
#   )
#
#   ######################################
#   # MODULE 01: PARAMETERS
#   ######################################
#
#   goes_params <- legionGOES.downloader::mod_goes_01_params_server(
#     id = "goes_params"
#   )
#
#   ######################################
#   # MODULE 02: DOWNLOAD
#   ######################################
#
#   goes_download <- legionGOES.downloader::mod_goes_02_download_server(
#     id = "goes_download",
#     params_r = goes_params,
#     data_raw_dir = str_folder_path_data_raw,
#     max_pages = 20
#   )
#
#   ######################################
#   # DOWNLOAD STATE
#   ######################################
#
#   goes_download_state <- reactive({
#     goes_download()
#   })
#
#   goes_download_files_table <- reactive({
#
#     x <- goes_download_state()
#
#     if (is.null(x$files)) {
#       return(data.frame())
#     }
#
#     x$files
#   })
#
#   goes_download_status_table <- reactive({
#
#     x <- goes_download_state()
#
#     if (is.null(x$status)) {
#       return(data.frame())
#     }
#
#     x$status
#   })
#
#   goes_local_files_from_download_table <- reactive({
#
#     files_tbl <- goes_download_files_table()
#
#     if (is.null(files_tbl) || nrow(files_tbl) == 0) {
#       return(character())
#     }
#
#     if (!"local_path" %in% names(files_tbl)) {
#       return(character())
#     }
#
#     ok <- rep(TRUE, nrow(files_tbl))
#
#     if ("local_found" %in% names(files_tbl)) {
#       ok <- ok & !is.na(files_tbl$local_found) & files_tbl$local_found
#     }
#
#     if ("size_match" %in% names(files_tbl)) {
#       ok <- ok & !is.na(files_tbl$size_match) & files_tbl$size_match
#     }
#
#     out <- files_tbl$local_path[ok]
#
#     out <- unique(as.character(out))
#     out <- out[nzchar(out)]
#     out <- out[file.exists(out)]
#
#     out
#   })
#
#   goes_local_files_from_download_status <- reactive({
#
#     status_tbl <- goes_download_status_table()
#
#     if (is.null(status_tbl) || nrow(status_tbl) == 0) {
#       return(character())
#     }
#
#     if (!all(c("destination", "status") %in% names(status_tbl))) {
#       return(character())
#     }
#
#     out <- status_tbl$destination[status_tbl$status == "ok"]
#
#     out <- unique(as.character(out))
#     out <- out[nzchar(out)]
#     out <- out[file.exists(out)]
#
#     out
#   })
#
#   ######################################
#   # LSTF NC FILES TO PROCESS
#   ######################################
#
#   goes_lstf_nc_files_to_process <- reactive({
#
#     out <- c(
#       goes_local_files_from_download_table(),
#       goes_local_files_from_download_status()
#     )
#
#     out <- unique(as.character(out))
#     out <- out[nzchar(out)]
#     out <- out[file.exists(out)]
#
#     out <- out[
#       grepl(
#         pattern = "ABI-L2-LSTF.*\\.nc$",
#         x = basename(out),
#         ignore.case = TRUE
#       )
#     ]
#
#     if (length(out) == 0) {
#       return(character())
#     }
#
#     normalizePath(out, winslash = "/", mustWork = TRUE)
#   })
#
#   ######################################
#   # MODULE 03: RUN PYTHON
#   ######################################
#
#   goes_run <- mod_goes_03_run_python_server(
#     id = "goes_run",
#     files_r = goes_lstf_nc_files_to_process,
#     data_proc_dir = str_folder_path_data_proc,
#     python_exe = python_exe,
#     python_code = python_code
#   )
#
#   ######################################
#   # PROCESSED OUTPUTS FROM MANIFESTS
#   ######################################
#
#   goes_proc_outputs <- reactive({
#
#     fn_get_proc_outputs(
#       nc_files = goes_lstf_nc_files_to_process(),
#       data_proc_dir = str_folder_path_data_proc
#     )
#   })
#
#   goes_map_01_png_outputs <- reactive({
#
#     x <- goes_proc_outputs()
#
#     if (is.null(x) || nrow(x) == 0) {
#       return(data.frame())
#     }
#
#     x <- x[
#       x$fnp == "fnp01" &
#         grepl("\\.png$", x$file_name, ignore.case = TRUE) &
#         grepl("^(goes_native|wgs84|mercator)", x$alias, ignore.case = TRUE) &
#         x$exists,
#       ,
#       drop = FALSE
#     ]
#
#     if (nrow(x) == 0) {
#       return(data.frame())
#     }
#
#     x
#   })
#
#   ######################################
#   # MODULES 04-06: MAPS
#   ######################################
#
#   map_01 <- mod_lstf_map_01_server(
#     id = "map_01",
#     files_r = goes_map_01_png_outputs
#   )
#
#   map_02 <-   map_01 <- mod_lstf_map_02_server(
#     id = "map_02",
#     files_r = goes_map_01_png_outputs
#   )
#
#   map_03 <- mod_lstf_map_03_server("map_03")
#
#   ######################################
#   # NAVIGATION STATE
#   ######################################
#
#   seleccion <- reactiveVal("v1")
#
#   observeEvent(input$btn1, {
#     seleccion("v1")
#   })
#
#   observeEvent(input$btn2, {
#     seleccion("v2")
#   })
#
#   observeEvent(input$btn3, {
#     seleccion("v3")
#   })
#
#   observeEvent(input$btn4, {
#     seleccion("v4")
#   })
#
#   observeEvent(input$btn5, {
#     seleccion("v5")
#   })
#
#   observeEvent(input$btn6, {
#     seleccion("v6")
#   })
#
#   ######################################
#   # VIEW FLAGS
#   ######################################
#
#   output$es_parametros <- reactive({
#     seleccion() == "v1"
#   })
#
#   output$es_descarga <- reactive({
#     seleccion() == "v2"
#   })
#
#   output$es_run_python <- reactive({
#     seleccion() == "v3"
#   })
#
#   output$es_mapa <- reactive({
#     seleccion() %in% c("v4", "v5", "v6")
#   })
#
#   output$es_mapa_01 <- reactive({
#     seleccion() == "v4"
#   })
#
#   output$es_mapa_02 <- reactive({
#     seleccion() == "v5"
#   })
#
#   output$es_mapa_03 <- reactive({
#     seleccion() == "v6"
#   })
#
#   outputOptions(output, "es_parametros", suspendWhenHidden = FALSE)
#   outputOptions(output, "es_descarga", suspendWhenHidden = FALSE)
#   outputOptions(output, "es_run_python", suspendWhenHidden = FALSE)
#   outputOptions(output, "es_mapa", suspendWhenHidden = FALSE)
#   outputOptions(output, "es_mapa_01", suspendWhenHidden = FALSE)
#   outputOptions(output, "es_mapa_02", suspendWhenHidden = FALSE)
#   outputOptions(output, "es_mapa_03", suspendWhenHidden = FALSE)
#
#   ######################################
#   # BUTTONS
#   ######################################
#
#   boton_circular <- function(id, color, activo) {
#
#     estilo_base <- paste(
#       "width: 42px;",
#       "height: 42px;",
#       "padding: 0;",
#       "border-radius: 50%;"
#     )
#
#     estilo_activo <- if (activo) {
#       "box-shadow: 0 0 0 5px #198754;"
#     } else {
#       ""
#     }
#
#     actionButton(
#       inputId = id,
#       label = "",
#       class = paste("m-1 border-0", color),
#       style = paste(estilo_base, estilo_activo)
#     )
#   }
#
#   output$botones <- renderUI({
#     div(
#       class = "d-flex align-items-center",
#
#       boton_circular(
#         id = "btn1",
#         color = "btn-warning",
#         activo = seleccion() == "v1"
#       ),
#
#       boton_circular(
#         id = "btn2",
#         color = "btn-warning",
#         activo = seleccion() == "v2"
#       ),
#
#       boton_circular(
#         id = "btn3",
#         color = "btn-warning",
#         activo = seleccion() == "v3"
#       ),
#
#       div(
#         class = "vr mx-3",
#         style = "height: 42px;"
#       ),
#
#       boton_circular(
#         id = "btn4",
#         color = "btn-info",
#         activo = seleccion() == "v4"
#       ),
#
#       boton_circular(
#         id = "btn5",
#         color = "btn-info",
#         activo = seleccion() == "v5"
#       ),
#
#       boton_circular(
#         id = "btn6",
#         color = "btn-info",
#         activo = seleccion() == "v6"
#       )
#     )
#   })
#
#   ######################################
#   # HEADER DETAIL
#   ######################################
#
#   output$detalle_mapa <- renderUI({
#     switch(
#       seleccion(),
#
#       "v1" = div(
#         class = "px-3 py-2 bg-light border-bottom",
#         strong("Parameters"),
#         span(" — select GOES position, products, date and time.")
#       ),
#
#       "v2" = div(
#         class = "px-3 py-2 bg-light border-bottom",
#         strong("Download"),
#         span(" — list and download the selected GOES NetCDF files.")
#       ),
#
#       "v3" = div(
#         class = "px-3 py-2 bg-light border-bottom",
#         strong("Run Python"),
#         span(" — execute the LSTF Python pipeline for the downloaded LSTF NetCDF files.")
#       ),
#
#       "v4" = div(
#         class = "px-3 py-2 bg-light border-bottom",
#         strong("Map 1: PNG overlay viewer"),
#         span(" — view generated WGS84, Mercator or GOES original PNG outputs.")
#       ),
#
#       "v5" = div(
#         class = "px-3 py-2 bg-light border-bottom",
#         strong("Map 2: CartoDB Positron"),
#         span(" — clean light map, useful for overlaying data.")
#       ),
#
#       "v6" = div(
#         class = "px-3 py-2 bg-light border-bottom",
#         strong("Map 3: Esri World Imagery"),
#         span(" — satellite imagery.")
#       )
#     )
#   })
# }
#
# shinyApp(ui, server)
