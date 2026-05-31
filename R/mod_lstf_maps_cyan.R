# ==============================================================================
# MODULES: LSTF MAPS
# File: R/mod_lstf_maps.R
# ==============================================================================



# ==============================================================================
# MAP 03: Esri World Imagery
# ==============================================================================

#' UI for LSTF map 03
#'
#' @param id Shiny module ID.
#'
#' @return Shiny UI.
#'
#' @export
mod_lstf_map_03_ui <- function(id) {

  ns <- shiny::NS(id)

  shiny::div(
    class = "h-100",
    style = "height: 100%; min-height: 0; overflow: hidden;",
    leaflet::leafletOutput(
      outputId = ns("map"),
      width = "100%",
      height = "100%"
    )
  )
}


#' Server for LSTF map 03
#'
#' @param id Shiny module ID.
#'
#' @return Invisible NULL.
#'
#' @export
mod_lstf_map_03_server <- function(id) {

  shiny::moduleServer(id, function(input, output, session) {

    output$map <- leaflet::renderLeaflet({
      leaflet::leaflet() |>
        leaflet::addProviderTiles(leaflet::providers$Esri.WorldImagery) |>
        leaflet::setView(
          lng = -68.8458,
          lat = -32.8895,
          zoom = 12
        ) |>
        leaflet::addMarkers(
          lng = -68.8458,
          lat = -32.8895,
          popup = "Map 3: Esri World Imagery - Mendoza"
        )
    })

    invisible(NULL)
  })
}
