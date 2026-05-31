library(shiny)
library(bslib)
library(leaflet)
library(DT)

library(legionGOES.downloader)

devtools::load_all()
# source("R/mod_goes_03_run_python.R")
# Si estos dos archivos todavía NO están dentro de un paquete,
# dejalos activados:
# source("R/goes_lstf_python_runner.R")
# source("R/mod_run_python.R")

ui <- page_fillable(
  theme = bs_theme(version = 5),
  padding = 0,

  div(
    class = "d-flex flex-column vh-100",

    div(
      class = "d-flex align-items-center px-3 py-2 border-bottom",

      h2("LSTF", class = "m-0 me-4"),

      uiOutput("botones")
    ),

    uiOutput("detalle_mapa"),

    div(
      class = "flex-grow-1",

      conditionalPanel(
        condition = "!output.es_mapa",
        class = "h-100",
        uiOutput("vista_naranja")
      ),

      conditionalPanel(
        condition = "output.es_mapa",
        class = "h-100",
        leafletOutput("mapa", width = "100%", height = "100%")
      )
    )
  )
)

server <- function(input, output, session) {

  ######################################
  # CONFIG
  ######################################

  cfg <- legionGOES.config::legion_config_bootstrap()

  str_folder_path_data_raw <- cfg$paths$data_raw_dir
  str_folder_path_data_proc <- cfg$paths$data_proc_dir

  python_exe <- cfg$paths$python_exe
  python_code <- cfg$paths$python_code

  if (is.null(python_code) || !nzchar(python_code)) {
    python_code <- file.path(cfg$paths$legion_home, "python_code")
  }

  Sys.setenv(
    LEGION_GOES_PYTHON_EXE  = python_exe,
    LEGION_GOES_PYTHON_CODE = python_code
  )

  ######################################
  # MODULE 01: PARAMETERS
  ######################################

  goes_params <- legionGOES.downloader::mod_goes_01_params_server(
    id = "goes_params"
  )

  ######################################
  # MODULE 02: DOWNLOAD
  ######################################

  goes_download <- legionGOES.downloader::mod_goes_02_download_server(
    id = "goes_download",
    params_r = goes_params,
    data_raw_dir = str_folder_path_data_raw,
    max_pages = 20
  )

  ######################################
  # MODULE 03: RUN PYTHON
  ######################################

  goes_run <- mod_goes_03_run_python_server(
    id = "goes_run",

    files_r = reactive({
      files <- list.files(
        path = str_folder_path_data_raw,
        pattern = "ABI-L2-LSTF.*\\.nc$",
        recursive = TRUE,
        full.names = TRUE,
        ignore.case = TRUE
      )

      files <- unique(normalizePath(
        files,
        winslash = "/",
        mustWork = FALSE
      ))

      files[file.exists(files)]
    }),

    data_proc_dir = str_folder_path_data_proc,
    python_exe = python_exe,
    python_code = python_code
  )

  ######################################
  # NAVIGATION STATE
  ######################################

  seleccion <- reactiveVal("v1")

  estados <- reactiveValues(
    v4 = list(lng = -64.1888, lat = -31.4201, zoom = 12),
    v5 = list(lng = -58.3816, lat = -34.6037, zoom = 12),
    v6 = list(lng = -68.8458, lat = -32.8895, zoom = 12)
  )

  guardar_estado_actual <- function() {
    vista <- isolate(seleccion())

    if (!vista %in% c("v4", "v5", "v6")) {
      return()
    }

    centro <- isolate(input$mapa_center)
    zoom <- isolate(input$mapa_zoom)

    if (is.null(centro) || is.null(zoom)) {
      return()
    }

    estados[[vista]] <- list(
      lng = centro$lng,
      lat = centro$lat,
      zoom = zoom
    )
  }

  observeEvent(input$btn1, {
    guardar_estado_actual()
    seleccion("v1")
  })

  observeEvent(input$btn2, {
    guardar_estado_actual()
    seleccion("v2")
  })

  observeEvent(input$btn3, {
    guardar_estado_actual()
    seleccion("v3")
  })

  observeEvent(input$btn4, {
    guardar_estado_actual()
    seleccion("v4")
  })

  observeEvent(input$btn5, {
    guardar_estado_actual()
    seleccion("v5")
  })

  observeEvent(input$btn6, {
    guardar_estado_actual()
    seleccion("v6")
  })

  output$es_mapa <- reactive({
    seleccion() %in% c("v4", "v5", "v6")
  })

  outputOptions(output, "es_mapa", suspendWhenHidden = FALSE)

  ######################################
  # BUTTONS
  ######################################

  boton_circular <- function(id, color, activo) {

    estilo_base <- paste(
      "width: 42px;",
      "height: 42px;",
      "padding: 0;",
      "border-radius: 50%;"
    )

    estilo_activo <- if (activo) {
      "box-shadow: 0 0 0 5px #198754;"
    } else {
      ""
    }

    actionButton(
      inputId = id,
      label = "",
      class = paste("m-1 border-0", color),
      style = paste(estilo_base, estilo_activo)
    )
  }

  output$botones <- renderUI({
    div(
      class = "d-flex align-items-center",

      boton_circular(
        id = "btn1",
        color = "btn-warning",
        activo = seleccion() == "v1"
      ),

      boton_circular(
        id = "btn2",
        color = "btn-warning",
        activo = seleccion() == "v2"
      ),

      boton_circular(
        id = "btn3",
        color = "btn-warning",
        activo = seleccion() == "v3"
      ),

      div(
        class = "vr mx-3",
        style = "height: 42px;"
      ),

      boton_circular(
        id = "btn4",
        color = "btn-info",
        activo = seleccion() == "v4"
      ),

      boton_circular(
        id = "btn5",
        color = "btn-info",
        activo = seleccion() == "v5"
      ),

      boton_circular(
        id = "btn6",
        color = "btn-info",
        activo = seleccion() == "v6"
      )
    )
  })

  ######################################
  # HEADER DETAIL
  ######################################

  output$detalle_mapa <- renderUI({
    switch(
      seleccion(),

      "v1" = div(
        class = "px-3 py-2 bg-light border-bottom",
        strong("Parameters"),
        span(" — select GOES position, products, date and time.")
      ),

      "v2" = div(
        class = "px-3 py-2 bg-light border-bottom",
        strong("Download"),
        span(" — list and download the selected GOES NetCDF files.")
      ),

      "v3" = div(
        class = "px-3 py-2 bg-light border-bottom",
        strong("Run Python"),
        span(" — execute the LSTF Python pipeline for local LSTF NetCDF files.")
      ),

      "v4" = div(
        class = "px-3 py-2 bg-light border-bottom",
        strong("Map 1: OpenStreetMap"),
        span(" — classic base map, useful as a general reference.")
      ),

      "v5" = div(
        class = "px-3 py-2 bg-light border-bottom",
        strong("Map 2: CartoDB Positron"),
        span(" — clean light map, useful for overlaying data.")
      ),

      "v6" = div(
        class = "px-3 py-2 bg-light border-bottom",
        strong("Map 3: Esri World Imagery"),
        span(" — satellite imagery.")
      )
    )
  })

  ######################################
  # ORANGE VIEWS
  ######################################

  output$vista_naranja <- renderUI({
    switch(
      seleccion(),

      "v1" = div(
        class = "h-100 p-2",
        legionGOES.downloader::mod_goes_01_params_ui("goes_params")
      ),

      "v2" = div(
        class = "h-100 p-2",
        legionGOES.downloader::mod_goes_02_download_ui("goes_download")
      ),

      "v3" = div(
        class = "h-100 p-2",
        mod_goes_03_run_python_ui("goes_run")
      )
    )
  })

  ######################################
  # MAPS
  ######################################

  output$mapa <- renderLeaflet({
    leaflet() |>
      addTiles() |>
      setView(lng = -64.1888, lat = -31.4201, zoom = 12)
  })

  cargar_mapa <- function(vista) {

    estado <- isolate(estados[[vista]])

    mapa <- leafletProxy("mapa") |>
      clearTiles() |>
      clearMarkers() |>
      clearShapes()

    if (vista == "v4") {

      mapa |>
        addTiles() |>
        setView(
          lng = estado$lng,
          lat = estado$lat,
          zoom = estado$zoom
        ) |>
        addMarkers(
          lng = -64.1888,
          lat = -31.4201,
          popup = "Map 1: OpenStreetMap - Córdoba"
        )

    } else if (vista == "v5") {

      mapa |>
        addProviderTiles(providers$CartoDB.Positron) |>
        setView(
          lng = estado$lng,
          lat = estado$lat,
          zoom = estado$zoom
        ) |>
        addCircleMarkers(
          lng = -58.3816,
          lat = -34.6037,
          radius = 10,
          popup = "Map 2: CartoDB Positron - Buenos Aires"
        )

    } else if (vista == "v6") {

      mapa |>
        addProviderTiles(providers$Esri.WorldImagery) |>
        setView(
          lng = estado$lng,
          lat = estado$lat,
          zoom = estado$zoom
        ) |>
        addMarkers(
          lng = -68.8458,
          lat = -32.8895,
          popup = "Map 3: Esri World Imagery - Mendoza"
        )
    }
  }

  observeEvent(seleccion(), {
    vista <- isolate(seleccion())

    if (!vista %in% c("v4", "v5", "v6")) {
      return()
    }

    session$onFlushed(function() {
      cargar_mapa(vista)
    }, once = TRUE)
  })
}

shinyApp(ui, server)
