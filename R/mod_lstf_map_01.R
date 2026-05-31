# ==============================================================================
# MAP 01: PNG OVERLAY VIEWER
# File: R/mod_lstf_map_01.R
# ==============================================================================

# ==============================================================================
# UI
# ==============================================================================

#' UI for LSTF map 01
#'
#' @param id Shiny module ID.
#' @return Shiny UI.
#' @export
mod_lstf_map_01_ui <- function(id) {

  ns <- shiny::NS(id)

  shiny::tagList(

    shiny::tags$style(
      shiny::HTML(
        sprintf(
          "
          #%s .leaflet-container {
            background: #f8fafc !important;
          }
          ",
          ns("map")
        )
      )
    ),

    shiny::div(
      id = ns("module_container"),
      style = paste(
        "display: flex;",
        "flex-direction: row;",
        "width: 100%;",
        "height: 100vh;",
        "margin: 0;",
        "padding: 0;",
        "box-sizing: border-box;",
        "overflow: hidden;"
      ),

      shiny::div(
        id = ns("sidebar_panel"),
        style = paste(
          "width: 380px;",
          "min-width: 380px;",
          "height: 100%;",
          "background: #ffffff;",
          "border-right: 1px solid #e0e0e0;",
          "padding: 20px;",
          "box-sizing: border-box;",
          "overflow-y: auto;",
          "display: flex;",
          "flex-direction: column;",
          "gap: 15px;"
        ),

        shiny::h6(
          "PNG Overlay Controls",
          style = "margin: 0 0 5px 0; font-weight: bold; color: #333333;"
        ),

        shiny::selectInput(
          inputId = ns("map_type"),
          label = "Map type / PNG projection",
          choices = c(
            "WGS84 / EPSG:4326" = "wgs84",
            "Web Mercator / EPSG:3857" = "mercator",
            "GOES original" = "goes"
          ),
          selected = "wgs84",
          width = "100%"
        ),

        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'wgs84'", ns("map_type")),
          shiny::selectInput(
            inputId = ns("base_map_wgs84"),
            label = "WGS84 background",
            choices = c(
              "None" = "none",
              "Light graticule" = "wgs84_grid_light",
              "Dark graticule" = "wgs84_grid_dark",
              "Blue ocean graticule" = "wgs84_blue"
            ),
            selected = "wgs84_grid_light",
            width = "100%"
          )
        ),

        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'mercator'", ns("map_type")),
          shiny::selectInput(
            inputId = ns("base_map_mercator"),
            label = "Mercator background",
            choices = c(
              "None" = "none",
              "CartoDB Positron" = "cartodb_positron",
              "CartoDB Dark Matter" = "cartodb_dark",
              "CartoDB Voyager" = "cartodb_voyager",
              "OpenStreetMap" = "osm",
              "Esri World Imagery" = "esri_world_imagery",
              "OpenTopoMap" = "opentopomap"
            ),
            selected = "cartodb_positron",
            width = "100%"
          )
        ),

        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'goes'", ns("map_type")),
          shiny::selectInput(
            inputId = ns("base_map_goes"),
            label = "GOES background",
            choices = c(
              "None" = "none",
              "Light square grid" = "goes_grid_light",
              "Dark square grid" = "goes_grid_dark"
            ),
            selected = "goes_grid_light",
            width = "100%"
          )
        ),

        shiny::selectInput(
          inputId = ns("hour_key"),
          label = "Hour",
          choices = character(0),
          width = "100%"
        ),

        shiny::checkboxInput(
          inputId = ns("show_png"),
          label = "Show PNG layer",
          value = TRUE
        ),

        shiny::checkboxInput(
          inputId = ns("show_bounds"),
          label = "Show PNG bounds",
          value = TRUE
        ),

        shiny::sliderInput(
          inputId = ns("opacity"),
          label = "Opacity",
          min = 0,
          max = 1,
          value = 0.85,
          step = 0.05,
          width = "100%"
        ),

        shiny::actionButton(
          inputId = ns("refresh_files"),
          label = "Refresh PNG list",
          class = "btn btn-sm btn-info",
          style = "width: 100%;"
        ),

        shiny::actionButton(
          inputId = ns("show_files"),
          label = "Show files being shown",
          class = "btn btn-sm btn-secondary",
          style = "width: 100%;"
        ),

        shiny::div(
          style = paste(
            "font-size: 11px;",
            "color: #666666;",
            "line-height: 1.3;",
            "margin-top: auto;",
            "word-break: break-word;",
            "border-top: 1px solid #eeeeee;",
            "padding-top: 10px;"
          ),
          shiny::textOutput(ns("selected_file_info"))
        )
      ),

      shiny::div(
        id = ns("map_container"),
        style = paste(
          "flex-grow: 1;",
          "height: 100%;",
          "position: relative;",
          "background: #f8fafc;"
        ),
        leaflet::leafletOutput(
          outputId = ns("map"),
          width = "100%",
          height = "100%"
        )
      )
    )
  )
}


# ==============================================================================
# SERVER
# ==============================================================================

#' Server for LSTF map 01
#'
#' @param id Shiny module ID.
#' @param files_r Reactive returning generated PNG files or a data.frame with path.
#' @return List of reactives.
#' @export
mod_lstf_map_01_server <- function(id, files_r) {

  shiny::moduleServer(id, function(input, output, session) {

    files_cache <- shiny::reactiveVal(base::data.frame())
    refresh_counter <- shiny::reactiveVal(0L)

    resource_prefix <- base::paste0(
      "lstf_png_",
      base::gsub("[^A-Za-z0-9]", "_", id)
    )

    resource_env <- new.env(parent = emptyenv())

    `%||%` <- function(x, y) {
      if (base::is.null(x) || base::length(x) == 0) y else x
    }

    # --------------------------------------------------------------------------
    # Helpers
    # --------------------------------------------------------------------------

    normalize_files <- function(x) {

      if (base::is.null(x)) {
        return(base::character())
      }

      if (base::is.data.frame(x)) {

        possible_cols <- base::c(
          "path",
          "file_path",
          "local_path",
          "output_path",
          "destination"
        )

        hit <- possible_cols[possible_cols %in% base::names(x)]

        if (base::length(hit) == 0) {
          return(base::character())
        }

        x <- x[[hit[[1]]]]
      }

      if (base::is.list(x) && !base::is.data.frame(x)) {
        x <- base::unlist(x, recursive = TRUE, use.names = FALSE)
      }

      x <- base::unique(base::as.character(x))
      x <- x[base::nzchar(x)]
      x <- x[base::file.exists(x)]

      if (base::length(x) == 0) {
        return(base::character())
      }

      base::normalizePath(x, winslash = "/", mustWork = TRUE)
    }


    classify_png_map_type <- function(path, alias = NA_character_) {

      text <- base::tolower(
        base::paste(
          base::basename(path),
          path,
          alias,
          collapse = " "
        )
      )

      if (base::grepl("wgs84|wgs_84|epsg4326|4326", text)) {
        return("wgs84")
      }

      if (base::grepl("mercator|webmercator|web_mercator|epsg3857|3857", text)) {
        return("mercator")
      }

      if (base::grepl("goes_native|crs-goes|goeseast|goeswest|native|full_disk|fulldisk", text)) {
        return("goes")
      }

      "unknown"
    }


    parse_goes_start_time <- function(path) {

      b <- base::basename(path)

      m <- base::regexpr("s[0-9]{13,14}", b)

      if (m[[1]] < 0) {
        return(base::as.POSIXct(base::file.info(path)$mtime, tz = "UTC"))
      }

      token <- base::regmatches(b, m)
      token <- base::sub("^s", "", token)

      date0 <- base::as.POSIXct(
        base::paste(
          base::substr(token, 1, 4),
          base::substr(token, 5, 7)
        ),
        format = "%Y %j",
        tz = "UTC"
      )

      date0 +
        base::as.numeric(base::substr(token, 8, 9)) * 3600 +
        base::as.numeric(base::substr(token, 10, 11)) * 60 +
        base::as.numeric(base::substr(token, 12, 13))
    }


    get_png_bounds <- function(map_type, path) {

      if (base::identical(map_type, "wgs84")) {
        return(
          base::list(
            south = -90,
            west = -180,
            north = 90,
            east = 180
          )
        )
      }

      if (base::identical(map_type, "mercator")) {
        return(
          base::list(
            south = -85.05113,
            west = -180,
            north = 85.05113,
            east = 180
          )
        )
      }

      if (base::identical(map_type, "goes")) {
        return(
          base::list(
            south = -1,
            west = -1,
            north = 1,
            east = 1
          )
        )
      }

      base::list(
        south = -90,
        west = -180,
        north = 90,
        east = 180
      )
    }


    make_png_url <- function(path) {

      if (base::is.na(path) || !base::file.exists(path)) {
        return(NULL)
      }

      dir_path <- base::normalizePath(
        base::dirname(path),
        winslash = "/",
        mustWork = TRUE
      )

      file_name <- base::basename(path)

      prefix_key <- base::gsub("[^A-Za-z0-9_]", "_", dir_path)

      if (!base::exists(prefix_key, envir = resource_env, inherits = FALSE)) {

        prefix <- base::paste0(
          resource_prefix,
          "_",
          base::length(base::ls(envir = resource_env)) + 1L
        )

        shiny::addResourcePath(
          prefix = prefix,
          directoryPath = dir_path
        )

        base::assign(
          x = prefix_key,
          value = prefix,
          envir = resource_env
        )
      }

      prefix <- base::get(prefix_key, envir = resource_env, inherits = FALSE)

      base::paste0(
        prefix,
        "/",
        utils::URLencode(file_name, reserved = TRUE),
        "?v=",
        base::as.numeric(base::file.info(path)$mtime)
      )
    }


    add_png_overlay <- function(
    map,
    path,
    bounds,
    opacity = 0.85,
    show_bounds = TRUE
    ) {

      if (
        base::is.null(path) ||
        base::is.na(path) ||
        !base::nzchar(path) ||
        !base::file.exists(path)
      ) {
        return(map)
      }

      url <- make_png_url(path)

      if (base::is.null(url) || base::is.na(url) || !base::nzchar(url)) {
        return(map)
      }

      htmlwidgets::onRender(
        map,
        sprintf(
          "
          function(el, x) {

            var map = this;

            if (!map.getPane('lstfPngPane')) {
              map.createPane('lstfPngPane');
              map.getPane('lstfPngPane').style.zIndex = 650;
              map.getPane('lstfPngPane').style.pointerEvents = 'none';
            }

            if (!map.getPane('lstfBoundsPane')) {
              map.createPane('lstfBoundsPane');
              map.getPane('lstfBoundsPane').style.zIndex = 700;
              map.getPane('lstfBoundsPane').style.pointerEvents = 'none';
            }

            var bounds = [
              [%f, %f],
              [%f, %f]
            ];

            var img = L.imageOverlay(
              '%s',
              bounds,
              {
                opacity: %f,
                interactive: false,
                pane: 'lstfPngPane'
              }
            );

            img.addTo(map);

            if (img.bringToFront) {
              img.bringToFront();
            }

            if (%s) {
              var rect = L.rectangle(
                bounds,
                {
                  color: '#ff0000',
                  weight: 2,
                  opacity: 1,
                  fill: false,
                  interactive: false,
                  pane: 'lstfBoundsPane'
                }
              );

              rect.addTo(map);
            }

            setTimeout(function() {
              map.invalidateSize();
              map.fitBounds(bounds);
            }, 100);
          }
          ",
          bounds$south,
          bounds$west,
          bounds$north,
          bounds$east,
          url,
          opacity,
          if (isTRUE(show_bounds)) "true" else "false"
        )
      )
    }


    add_wgs84_background <- function(m, background = "wgs84_grid_light") {

      if (base::identical(background, "none")) {
        return(m)
      }

      ocean_fill <- switch(
        background,
        "wgs84_grid_dark" = "#111827",
        "wgs84_blue" = "#dbeafe",
        "#f8fafc"
      )

      grid_color <- switch(
        background,
        "wgs84_grid_dark" = "#64748b",
        "wgs84_blue" = "#2563eb",
        "#94a3b8"
      )

      axis_color <- switch(
        background,
        "wgs84_grid_dark" = "#f97316",
        "wgs84_blue" = "#1d4ed8",
        "#334155"
      )

      label_color <- switch(
        background,
        "wgs84_grid_dark" = "#e5e7eb",
        "#334155"
      )

      m <- m |>
        leaflet::addRectangles(
          lng1 = -180,
          lat1 = -90,
          lng2 = 180,
          lat2 = 90,
          fillColor = ocean_fill,
          fillOpacity = 1,
          color = grid_color,
          weight = 1,
          opacity = 1,
          group = "wgs84_background"
        )

      for (lon in seq(-180, 180, by = 30)) {
        m <- m |>
          leaflet::addPolylines(
            lng = c(lon, lon),
            lat = c(-90, 90),
            color = if (lon == 0) axis_color else grid_color,
            weight = if (lon == 0) 2 else 1,
            opacity = 0.75,
            group = "wgs84_background"
          )
      }

      for (lat in seq(-90, 90, by = 30)) {
        m <- m |>
          leaflet::addPolylines(
            lng = c(-180, 180),
            lat = c(lat, lat),
            color = if (lat == 0) axis_color else grid_color,
            weight = if (lat == 0) 2 else 1,
            opacity = 0.75,
            group = "wgs84_background"
          )
      }

      m <- m |>
        leaflet::addRectangles(
          lng1 = -180,
          lat1 = -90,
          lng2 = 180,
          lat2 = 90,
          fill = FALSE,
          color = axis_color,
          weight = 2,
          opacity = 1,
          group = "wgs84_background"
        )

      label_data <- base::data.frame(
        lng = c(-170, -170, 5),
        lat = c(82, 4, -84),
        label = c("WGS84 / EPSG:4326", "Equator", "Prime meridian"),
        stringsAsFactors = FALSE
      )

      m |>
        leaflet::addLabelOnlyMarkers(
          lng = label_data$lng,
          lat = label_data$lat,
          label = label_data$label,
          labelOptions = leaflet::labelOptions(
            noHide = TRUE,
            direction = "right",
            textOnly = TRUE,
            style = list(
              "color" = label_color,
              "font-size" = "12px",
              "font-weight" = "bold"
            )
          ),
          group = "wgs84_background"
        )
    }


    add_goes_background <- function(m, background = "goes_grid_light") {

      if (base::identical(background, "none")) {
        return(m)
      }

      fill_color <- switch(
        background,
        "goes_grid_dark" = "#111827",
        "#f8fafc"
      )

      grid_color <- switch(
        background,
        "goes_grid_dark" = "#64748b",
        "#94a3b8"
      )

      axis_color <- switch(
        background,
        "goes_grid_dark" = "#f97316",
        "#334155"
      )

      label_color <- switch(
        background,
        "goes_grid_dark" = "#e5e7eb",
        "#334155"
      )

      theta <- seq(0, 2 * pi, length.out = 361)
      circle_lng <- cos(theta)
      circle_lat <- sin(theta)

      m <- m |>
        leaflet::addRectangles(
          lng1 = -1,
          lat1 = -1,
          lng2 = 1,
          lat2 = 1,
          fillColor = fill_color,
          fillOpacity = 1,
          color = axis_color,
          weight = 2,
          opacity = 1,
          group = "goes_background"
        )

      for (v in seq(-1, 1, by = 0.25)) {
        m <- m |>
          leaflet::addPolylines(
            lng = c(v, v),
            lat = c(-1, 1),
            color = if (abs(v) < 1e-9) axis_color else grid_color,
            weight = if (abs(v) < 1e-9) 2 else 1,
            opacity = 0.65,
            group = "goes_background"
          ) |>
          leaflet::addPolylines(
            lng = c(-1, 1),
            lat = c(v, v),
            color = if (abs(v) < 1e-9) axis_color else grid_color,
            weight = if (abs(v) < 1e-9) 2 else 1,
            opacity = 0.65,
            group = "goes_background"
          )
      }

      m <- m |>
        leaflet::addPolylines(
          lng = circle_lng,
          lat = circle_lat,
          color = axis_color,
          weight = 3,
          opacity = 1,
          group = "goes_background"
        ) |>
        leaflet::addLabelOnlyMarkers(
          lng = -0.95,
          lat = 0.92,
          label = "GOES native square canvas",
          labelOptions = leaflet::labelOptions(
            noHide = TRUE,
            direction = "right",
            textOnly = TRUE,
            style = list(
              "color" = label_color,
              "font-size" = "12px",
              "font-weight" = "bold"
            )
          ),
          group = "goes_background"
        )

      m
    }


    make_files_table <- function(x) {

      if (base::is.data.frame(x)) {

        if (!"path" %in% base::names(x)) {
          return(base::data.frame())
        }

        df <- x

        df$path <- base::as.character(df$path)
        df <- df[base::nzchar(df$path), , drop = FALSE]
        df <- df[base::file.exists(df$path), , drop = FALSE]
        df <- df[
          base::grepl("\\.png$", df$path, ignore.case = TRUE),
          ,
          drop = FALSE
        ]

        if (base::nrow(df) == 0) {
          return(base::data.frame())
        }

        df$path <- base::normalizePath(
          df$path,
          winslash = "/",
          mustWork = TRUE
        )

        if (!"file_name" %in% base::names(df)) {
          df$file_name <- base::basename(df$path)
        }

        if (!"alias" %in% base::names(df)) {
          df$alias <- df$file_name
        }

        if (!"fnp" %in% base::names(df)) {
          df$fnp <- NA_character_
        }

        df$map_type <- base::vapply(
          seq_len(base::nrow(df)),
          function(i) {
            classify_png_map_type(
              path = df$path[[i]],
              alias = df$alias[[i]]
            )
          },
          base::character(1)
        )

        start_times <- base::as.POSIXct(
          base::vapply(
            df$path,
            function(p) base::as.numeric(parse_goes_start_time(p)),
            base::numeric(1)
          ),
          origin = "1970-01-01",
          tz = "UTC"
        )

        df$hour_key <- base::format(
          start_times,
          "%Y%m%d%H%M%S",
          tz = "UTC"
        )

        df$hour_label <- base::format(
          start_times,
          "%Y-%m-%d %H:%M:%S UTC",
          tz = "UTC"
        )

        df$palette_rank <- ifelse(
          base::grepl("color", df$alias, ignore.case = TRUE),
          1L,
          2L
        )

        df <- df[
          df$map_type %in% base::c("wgs84", "mercator", "goes"),
          ,
          drop = FALSE
        ]

        df <- df[
          base::order(
            df$hour_key,
            df$map_type,
            df$palette_rank,
            df$alias
          ),
          ,
          drop = FALSE
        ]

        base::rownames(df) <- NULL
        return(df)
      }

      paths <- normalize_files(x)

      paths <- paths[
        base::grepl("\\.png$", paths, ignore.case = TRUE)
      ]

      if (base::length(paths) == 0) {
        return(base::data.frame())
      }

      start_times <- base::as.POSIXct(
        base::vapply(
          paths,
          function(p) base::as.numeric(parse_goes_start_time(p)),
          base::numeric(1)
        ),
        origin = "1970-01-01",
        tz = "UTC"
      )

      out <- base::data.frame(
        fnp = NA_character_,
        alias = base::basename(paths),
        path = paths,
        file_name = base::basename(paths),
        map_type = base::vapply(
          paths,
          classify_png_map_type,
          base::character(1)
        ),
        hour_key = base::format(start_times, "%Y%m%d%H%M%S", tz = "UTC"),
        hour_label = base::format(
          start_times,
          "%Y-%m-%d %H:%M:%S UTC",
          tz = "UTC"
        ),
        stringsAsFactors = FALSE
      )

      out <- out[
        out$map_type %in% base::c("wgs84", "mercator", "goes"),
        ,
        drop = FALSE
      ]

      out <- out[base::order(out$hour_key, out$map_type), , drop = FALSE]
      base::rownames(out) <- NULL

      out
    }

    # --------------------------------------------------------------------------
    # Reactives
    # --------------------------------------------------------------------------

    current_base_map <- shiny::reactive({

      map_type_now <- input$map_type %||% "wgs84"

      if (base::identical(map_type_now, "wgs84")) {
        return(input$base_map_wgs84 %||% "wgs84_grid_light")
      }

      if (base::identical(map_type_now, "mercator")) {
        return(input$base_map_mercator %||% "cartodb_positron")
      }

      if (base::identical(map_type_now, "goes")) {
        return(input$base_map_goes %||% "goes_grid_light")
      }

      "none"
    })


    selected_png <- shiny::reactive({

      df <- files_cache()

      if (base::is.null(df) || base::nrow(df) == 0) {
        return(NA_character_)
      }

      map_type_now <- input$map_type %||% "wgs84"

      shiny::req(input$hour_key)

      x <- df[
        df$map_type == map_type_now &
          df$hour_key == input$hour_key,
        ,
        drop = FALSE
      ]

      if (base::nrow(x) == 0) {
        return(NA_character_)
      }

      if ("alias" %in% base::names(x)) {
        x$rank <- ifelse(
          base::grepl("color", x$alias, ignore.case = TRUE),
          1L,
          2L
        )

        x <- x[base::order(x$rank, x$alias), , drop = FALSE]
      }

      x$path[[1]]
    })


    selected_row <- shiny::reactive({

      df <- files_cache()
      path <- selected_png()

      if (
        base::is.null(df) ||
        base::nrow(df) == 0 ||
        base::is.na(path) ||
        !base::nzchar(path)
      ) {
        return(base::data.frame())
      }

      df[df$path == path, , drop = FALSE]
    })

    # --------------------------------------------------------------------------
    # Load / refresh files
    # --------------------------------------------------------------------------

    shiny::observe({
      refresh_counter()
      files_cache(make_files_table(files_r()))
    })


    shiny::observeEvent(input$refresh_files, {
      refresh_counter(refresh_counter() + 1L)
    })


    shiny::observeEvent(
      {
        files_cache()
        input$map_type
      },
      {
        df <- files_cache()
        map_type_now <- input$map_type %||% "wgs84"

        if (base::is.null(df) || base::nrow(df) == 0) {
          shiny::updateSelectInput(
            session = session,
            inputId = "hour_key",
            choices = character(0)
          )
          return()
        }

        x <- df[df$map_type == map_type_now, , drop = FALSE]

        if (base::nrow(x) == 0) {
          shiny::updateSelectInput(
            session = session,
            inputId = "hour_key",
            choices = character(0)
          )
          return()
        }

        x <- x[base::order(x$hour_key, decreasing = TRUE), , drop = FALSE]
        x <- x[!base::duplicated(x$hour_key), , drop = FALSE]

        choices <- stats::setNames(
          object = x$hour_key,
          nm = x$hour_label
        )

        selected_now <- shiny::isolate(input$hour_key)

        if (
          base::is.null(selected_now) ||
          !selected_now %in% x$hour_key
        ) {
          selected_now <- x$hour_key[[1]]
        }

        shiny::updateSelectInput(
          session = session,
          inputId = "hour_key",
          choices = choices,
          selected = selected_now
        )
      }
    )

    # --------------------------------------------------------------------------
    # Render complete map: background + PNG together
    # --------------------------------------------------------------------------

    output$map <- leaflet::renderLeaflet({

      map_type_now <- input$map_type %||% "wgs84"
      base_map_now <- current_base_map()

      path_now <- selected_png()
      show_png_now <- base::isTRUE(input$show_png)
      show_bounds_now <- base::isTRUE(input$show_bounds)
      opacity_now <- input$opacity %||% 0.85

      valid_path <- !base::is.null(path_now) &&
        !base::is.na(path_now) &&
        base::nzchar(path_now) &&
        base::file.exists(path_now)

      bounds_now <- if (valid_path) {
        get_png_bounds(map_type_now, path_now)
      } else {
        get_png_bounds(map_type_now, NA_character_)
      }

      if (base::identical(map_type_now, "wgs84")) {

        m <- leaflet::leaflet(
          options = leaflet::leafletOptions(
            crs = leaflet::leafletCRS(
              crsClass = "L.CRS.EPSG4326"
            ),
            worldCopyJump = FALSE,
            minZoom = 0,
            maxZoom = 8,
            zoomSnap = 0.25,
            zoomDelta = 0.25
          )
        )

        m <- add_wgs84_background(
          m = m,
          background = base_map_now
        )

        m <- m |>
          leaflet::setMaxBounds(
            lng1 = -180,
            lat1 = -90,
            lng2 = 180,
            lat2 = 90
          )

        if (show_png_now && valid_path) {
          m <- add_png_overlay(
            map = m,
            path = path_now,
            bounds = bounds_now,
            opacity = opacity_now,
            show_bounds = show_bounds_now
          )
        } else {
          m <- m |>
            leaflet::fitBounds(
              lng1 = -180,
              lat1 = -90,
              lng2 = 180,
              lat2 = 90
            )
        }

        return(m)
      }

      if (base::identical(map_type_now, "mercator")) {

        m <- leaflet::leaflet(
          options = leaflet::leafletOptions(
            worldCopyJump = FALSE,
            minZoom = 1,
            maxZoom = 18
          )
        )

        m <- switch(
          base_map_now,
          "cartodb_positron" = m |>
            leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron),
          "cartodb_dark" = m |>
            leaflet::addProviderTiles(leaflet::providers$CartoDB.DarkMatter),
          "cartodb_voyager" = m |>
            leaflet::addProviderTiles(leaflet::providers$CartoDB.Voyager),
          "osm" = m |>
            leaflet::addProviderTiles(leaflet::providers$OpenStreetMap.Mapnik),
          "esri_world_imagery" = m |>
            leaflet::addProviderTiles(leaflet::providers$Esri.WorldImagery),
          "opentopomap" = m |>
            leaflet::addProviderTiles(leaflet::providers$OpenTopoMap),
          m
        )

        m <- m |>
          leaflet::setMaxBounds(
            lng1 = -180,
            lat1 = -85.05113,
            lng2 = 180,
            lat2 = 85.05113
          )

        if (show_png_now && valid_path) {
          m <- add_png_overlay(
            map = m,
            path = path_now,
            bounds = bounds_now,
            opacity = opacity_now,
            show_bounds = show_bounds_now
          )
        } else {
          m <- m |>
            leaflet::setView(
              lng = -60,
              lat = 0,
              zoom = 2
            )
        }

        return(m)
      }

      if (base::identical(map_type_now, "goes")) {

        m <- leaflet::leaflet(
          options = leaflet::leafletOptions(
            crs = leaflet::leafletCRS(
              crsClass = "L.CRS.Simple"
            ),
            worldCopyJump = FALSE,
            minZoom = -3,
            maxZoom = 8,
            zoomSnap = 0.25,
            zoomDelta = 0.25
          )
        )

        m <- add_goes_background(
          m = m,
          background = base_map_now
        )

        m <- m |>
          leaflet::setMaxBounds(
            lng1 = -1,
            lat1 = -1,
            lng2 = 1,
            lat2 = 1
          )

        if (show_png_now && valid_path) {
          m <- add_png_overlay(
            map = m,
            path = path_now,
            bounds = bounds_now,
            opacity = opacity_now,
            show_bounds = show_bounds_now
          )
        } else {
          m <- m |>
            leaflet::fitBounds(
              lng1 = -1,
              lat1 = -1,
              lng2 = 1,
              lat2 = 1
            )
        }

        return(m)
      }

      leaflet::leaflet()
    })

    # --------------------------------------------------------------------------
    # Modal: files being shown
    # --------------------------------------------------------------------------

    shiny::observeEvent(input$show_files, {

      df <- files_cache()

      if (base::is.null(df) || base::nrow(df) == 0) {

        shiny::showModal(
          shiny::modalDialog(
            title = "Files being shown in Map 01",
            "No files found.",
            easyClose = TRUE,
            size = "l"
          )
        )

        return()
      }

      cols <- base::intersect(
        base::c(
          "fnp",
          "alias",
          "map_type",
          "hour_label",
          "file_name",
          "path"
        ),
        base::names(df)
      )

      shiny::showModal(
        shiny::modalDialog(
          title = "Files being shown in Map 01",
          DT::DTOutput(session$ns("shown_files_table")),
          easyClose = TRUE,
          size = "xl"
        )
      )

      output$shown_files_table <- DT::renderDT({
        DT::datatable(
          df[, cols, drop = FALSE],
          rownames = FALSE,
          filter = "top",
          options = list(
            pageLength = 10,
            scrollX = TRUE
          )
        )
      })
    })

    # --------------------------------------------------------------------------
    # Info text
    # --------------------------------------------------------------------------

    output$selected_file_info <- shiny::renderText({

      df <- files_cache()
      map_type_now <- input$map_type %||% "wgs84"
      path <- selected_png()

      if (base::is.null(df) || base::nrow(df) == 0) {
        return("No PNG files found.")
      }

      if (base::is.na(path) || !base::file.exists(path)) {
        return(
          base::paste0(
            "No PNG available for map_type = ",
            map_type_now,
            " and selected hour."
          )
        )
      }

      row <- selected_row()

      alias_txt <- if (
        base::nrow(row) > 0 &&
        "alias" %in% base::names(row)
      ) {
        row$alias[[1]]
      } else {
        NA_character_
      }

      fnp_txt <- if (
        base::nrow(row) > 0 &&
        "fnp" %in% base::names(row)
      ) {
        row$fnp[[1]]
      } else {
        NA_character_
      }

      b <- get_png_bounds(map_type_now, path)

      base::paste0(
        "FNP: ", fnp_txt,
        " | alias: ", alias_txt,
        " | file: ", base::basename(path),
        " | size: ", base::round(base::file.info(path)$size / 1024^2, 3), " MB",
        " | bounds: W ", b$west,
        ", S ", b$south,
        ", E ", b$east,
        ", N ", b$north
      )
    })

    # --------------------------------------------------------------------------
    # Return reactives
    # --------------------------------------------------------------------------

    base::list(
      files = shiny::reactive({
        files_cache()
      }),

      selected_png = shiny::reactive({
        selected_png()
      }),

      selected_row = shiny::reactive({
        selected_row()
      }),

      map_type = shiny::reactive({
        input$map_type
      }),

      base_map = shiny::reactive({
        current_base_map()
      }),

      hour_key = shiny::reactive({
        input$hour_key
      })
    )
  })
}
