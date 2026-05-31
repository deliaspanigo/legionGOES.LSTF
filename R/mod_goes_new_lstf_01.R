library(shiny)
library(bslib)
library(leaflet)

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

  output$detalle_mapa <- renderUI({
    switch(
      seleccion(),

      "v1" = div(
        class = "px-3 py-2 bg-light border-bottom",
        strong("Vista naranja 1"),
        span(" — pantalla inicial.")
      ),

      "v2" = div(
        class = "px-3 py-2 bg-light border-bottom",
        strong("Vista naranja 2"),
        span(" — segunda vista auxiliar.")
      ),

      "v3" = div(
        class = "px-3 py-2 bg-light border-bottom",
        strong("Vista naranja 3"),
        span(" — tercera vista auxiliar.")
      ),

      "v4" = div(
        class = "px-3 py-2 bg-light border-bottom",
        strong("Mapa 1: OpenStreetMap"),
        span(" — mapa base clásico, útil como referencia general.")
      ),

      "v5" = div(
        class = "px-3 py-2 bg-light border-bottom",
        strong("Mapa 2: CartoDB Positron"),
        span(" — mapa claro y limpio, muy bueno para superponer datos.")
      ),

      "v6" = div(
        class = "px-3 py-2 bg-light border-bottom",
        strong("Mapa 3: Esri World Imagery"),
        span(" — imagen satelital.")
      )
    )
  })

  output$vista_naranja <- renderUI({
    switch(
      seleccion(),

      "v1" = div(
        class = "h-100 d-flex align-items-center justify-content-center",
        card(
          card_header("Vista naranja 1"),
          p("Esta puede ser la pantalla principal o de inicio.")
        )
      ),

      "v2" = div(
        class = "h-100 d-flex align-items-center justify-content-center",
        card(
          card_header("Vista naranja 2"),
          p("Esta puede ser otra pantalla de información, controles o configuración.")
        )
      ),

      "v3" = div(
        class = "h-100 d-flex align-items-center justify-content-center",
        card(
          card_header("Vista naranja 3"),
          p("Esta puede ser una tercera pantalla auxiliar.")
        )
      )
    )
  })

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
          popup = "Mapa 1: OpenStreetMap - Córdoba"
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
          popup = "Mapa 2: CartoDB Positron - Buenos Aires"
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
          popup = "Mapa 3: Esri World Imagery - Mendoza"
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
