# ==============================================================================
# MAP 02: PNG ANIMATION VIEWER
# File: R/mod_lstf_map_02.R
# ==============================================================================

# ==============================================================================
# UI
# ==============================================================================

#' UI for LSTF map 02
#'
#' @param id Shiny module ID.
#' @return Shiny UI.
#' @export
mod_lstf_map_02_ui <- function(id) {

  ns <- shiny::NS(id)

  shiny::tagList(

    shiny::tags$style(
      shiny::HTML(
        paste0(
          "#", ns("map"), " .leaflet-container {",
          "  background: #f8fafc !important;",
          "}",

          "#", ns("module_container"), " {",
          "  height: 100vh;",
          "  min-height: 0;",
          "  overflow: hidden;",
          "}",

          "#", ns("module_container"), " .bslib-sidebar-layout {",
          "  height: 100%;",
          "  min-height: 0;",
          "}",

          "#", ns("module_container"), " .main {",
          "  height: 100%;",
          "  min-height: 0;",
          "  overflow: hidden;",
          "}",

          "#", ns("module_container"), " .sidebar {",
          "  overflow-y: auto;",
          "}",

          ".lstf-map02-button-grid {",
          "  display: grid;",
          "  grid-template-columns: 1fr 1fr;",
          "  gap: 8px;",
          "}",

          ".lstf-map02-button-wide {",
          "  grid-column: span 2;",
          "}"
        )
      )
    ),

    shiny::tags$script(
      shiny::HTML(
        sprintf(
          "
          (function() {

            function getMapObject() {

              var widget = null;
              var map = null;

              if (typeof HTMLWidgets !== 'undefined') {
                widget = HTMLWidgets.find('#%s');

                if (widget && typeof widget.getMap === 'function') {
                  map = widget.getMap();
                }
              }

              if (!map) {
                var el = document.getElementById('%s');

                if (el && el._leaflet_map) {
                  map = el._leaflet_map;
                }
              }

              return map;
            }

            function ensurePanes(map) {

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
            }

            function removeCurrentOverlay(map) {

              if (map._lstfPngOverlay) {
                map.removeLayer(map._lstfPngOverlay);
                map._lstfPngOverlay = null;
              }

              if (map._lstfBoundsOverlay) {
                map.removeLayer(map._lstfBoundsOverlay);
                map._lstfBoundsOverlay = null;
              }
            }

            function setOverlay(msg, attemptsLeft) {

              var map = getMapObject();

              if (!map) {
                if (attemptsLeft > 0) {
                  setTimeout(function() {
                    setOverlay(msg, attemptsLeft - 1);
                  }, 100);
                }
                return;
              }

              ensurePanes(map);
              removeCurrentOverlay(map);

              if (!msg || !msg.show || !msg.url) {
                return;
              }

              var bounds = [
                [msg.south, msg.west],
                [msg.north, msg.east]
              ];

              map._lstfPngOverlay = L.imageOverlay(
                msg.url,
                bounds,
                {
                  opacity: msg.opacity || 1,
                  interactive: false,
                  pane: 'lstfPngPane'
                }
              );

              map._lstfPngOverlay.addTo(map);

              if (map._lstfPngOverlay.bringToFront) {
                map._lstfPngOverlay.bringToFront();
              }

              if (msg.showBounds) {
                map._lstfBoundsOverlay = L.rectangle(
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

                map._lstfBoundsOverlay.addTo(map);
              }

              if (msg.fit) {
                setTimeout(function() {
                  map.invalidateSize();
                  map.fitBounds(bounds);
                }, 80);
              } else {
                setTimeout(function() {
                  map.invalidateSize();
                }, 80);
              }
            }

            function removeOverlay(msg, attemptsLeft) {

              var map = getMapObject();

              if (!map) {
                if (attemptsLeft > 0) {
                  setTimeout(function() {
                    removeOverlay(msg, attemptsLeft - 1);
                  }, 100);
                }
                return;
              }

              removeCurrentOverlay(map);
            }

            function fitCurrentOverlay(msg, attemptsLeft) {

              var map = getMapObject();

              if (!map) {
                if (attemptsLeft > 0) {
                  setTimeout(function() {
                    fitCurrentOverlay(msg, attemptsLeft - 1);
                  }, 100);
                }
                return;
              }

              if (!msg) {
                return;
              }

              var bounds = [
                [msg.south, msg.west],
                [msg.north, msg.east]
              ];

              map.invalidateSize();
              map.fitBounds(bounds);
            }

            Shiny.addCustomMessageHandler('%s', function(msg) {
              setOverlay(msg, 40);
            });

            Shiny.addCustomMessageHandler('%s', function(msg) {
              removeOverlay(msg, 40);
            });

            Shiny.addCustomMessageHandler('%s', function(msg) {
              fitCurrentOverlay(msg, 40);
            });

          })();
          ",
          ns("map"),
          ns("map"),
          ns("set_png_overlay"),
          ns("remove_png_overlay"),
          ns("fit_png_overlay")
        )
      )
    ),

    shiny::div(
      id = ns("module_container"),

      bslib::layout_sidebar(
        fillable = TRUE,

        sidebar = bslib::sidebar(
          width = 390,
          title = "PNG animation controls",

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
            inputId = ns("palette_filter"),
            label = "PNG type",
            choices = c(
              "Color only" = "color",
              "Grey only" = "grey",
              "All" = "all"
            ),
            selected = "color",
            width = "100%"
          ),

          shiny::selectInput(
            inputId = ns("delay_seconds"),
            label = "Delay",
            choices = c(
              "0.25 seconds" = "0.25",
              "0.5 seconds" = "0.5",
              "1 second" = "1",
              "2 seconds" = "2",
              "5 seconds" = "5"
            ),
            selected = "1",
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

          shiny::hr(),

          shiny::div(
            class = "lstf-map02-button-grid",

            shiny::actionButton(
              inputId = ns("first_frame"),
              label = "FIRST",
              class = "btn btn-sm btn-outline-primary"
            ),

            shiny::actionButton(
              inputId = ns("previous_frame"),
              label = "Previous",
              class = "btn btn-sm btn-outline-primary"
            ),

            shiny::actionButton(
              inputId = ns("play_animation"),
              label = "PLAY",
              class = "btn btn-sm btn-success"
            ),

            shiny::actionButton(
              inputId = ns("pause_animation"),
              label = "PAUSE",
              class = "btn btn-sm btn-warning"
            ),

            shiny::actionButton(
              inputId = ns("next_frame"),
              label = "Next",
              class = "btn btn-sm btn-outline-primary"
            ),

            shiny::actionButton(
              inputId = ns("last_frame"),
              label = "LAST",
              class = "btn btn-sm btn-outline-primary"
            )
          ),

          shiny::actionButton(
            inputId = ns("fit_bounds"),
            label = "Fit PNG bounds",
            class = "btn btn-sm btn-dark",
            style = "width: 100%; margin-top: 8px;"
          ),

          shiny::hr(),

          shiny::actionButton(
            inputId = ns("refresh_files"),
            label = "Refresh PNG list",
            class = "btn btn-sm btn-info",
            style = "width: 100%;"
          ),

          shiny::actionButton(
            inputId = ns("show_files"),
            label = "Show files being animated",
            class = "btn btn-sm btn-secondary",
            style = "width: 100%; margin-top: 8px;"
          ),

          shiny::hr(),

          shiny::textOutput(ns("animation_status")),
          shiny::br(),
          shiny::textOutput(ns("selected_file_info"))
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

#' Server for LSTF map 02
#'
#' @param id Shiny module ID.
#' @param files_r Reactive returning generated PNG files or a data.frame with path.
#' @return List of reactives.
#' @export
mod_lstf_map_02_server <- function(id, files_r) {

  shiny::moduleServer(id, function(input, output, session) {

    files_cache <- shiny::reactiveVal(base::data.frame())
    refresh_counter <- shiny::reactiveVal(0L)

    current_index <- shiny::reactiveVal(1L)
    playing <- shiny::reactiveVal(FALSE)

    resource_prefix <- base::paste0(
      "lstf_png_anim_",
      base::gsub("[^A-Za-z0-9]", "_", id)
    )

    resource_env <- new.env(parent = emptyenv())

    `%||%` <- function(x, y) {
      if (base::is.null(x) || base::length(x) == 0) y else x
    }

    # --------------------------------------------------------------------------
    # Helpers
    # --------------------------------------------------------------------------

    mark_map_ready <- function(m) {

      htmlwidgets::onRender(
        m,
        sprintf(
          "
          function(el, x) {
            var map = this;

            setTimeout(function() {
              map.invalidateSize();
              Shiny.setInputValue('%s', Date.now(), {priority: 'event'});
            }, 150);
          }
          ",
          session$ns("map_ready")
        )
      )
    }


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


    classify_palette <- function(path, alias = NA_character_) {

      text <- base::tolower(
        base::paste(
          base::basename(path),
          path,
          alias,
          collapse = " "
        )
      )

      if (base::grepl("color|colour", text)) {
        return("color")
      }

      if (base::grepl("grey|gray", text)) {
        return("grey")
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


    send_png_overlay <- function(fit = FALSE) {

      map_type_now <- input$map_type %||% "wgs84"
      path_now <- selected_png()
      opacity_now <- input$opacity %||% 0.85
      show_png_now <- base::isTRUE(input$show_png)
      show_bounds_now <- base::isTRUE(input$show_bounds)

      valid_path <- !base::is.null(path_now) &&
        !base::is.na(path_now) &&
        base::nzchar(path_now) &&
        base::file.exists(path_now)

      if (!show_png_now || !valid_path) {

        session$sendCustomMessage(
          type = session$ns("remove_png_overlay"),
          message = list()
        )

        return(invisible(NULL))
      }

      url <- make_png_url(path_now)
      b <- get_png_bounds(map_type_now, path_now)

      session$sendCustomMessage(
        type = session$ns("set_png_overlay"),
        message = list(
          show = TRUE,
          url = url,
          south = b$south,
          west = b$west,
          north = b$north,
          east = b$east,
          opacity = opacity_now,
          showBounds = show_bounds_now,
          fit = isTRUE(fit)
        )
      )

      invisible(NULL)
    }


    send_fit_bounds <- function() {

      map_type_now <- input$map_type %||% "wgs84"
      path_now <- selected_png()

      valid_path <- !base::is.null(path_now) &&
        !base::is.na(path_now) &&
        base::nzchar(path_now) &&
        base::file.exists(path_now)

      if (!valid_path) {
        return(invisible(NULL))
      }

      b <- get_png_bounds(map_type_now, path_now)

      session$sendCustomMessage(
        type = session$ns("fit_png_overlay"),
        message = list(
          south = b$south,
          west = b$west,
          north = b$north,
          east = b$east
        )
      )

      invisible(NULL)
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

        df$palette <- base::vapply(
          seq_len(base::nrow(df)),
          function(i) {
            classify_palette(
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

        df <- df[
          df$map_type %in% base::c("wgs84", "mercator", "goes"),
          ,
          drop = FALSE
        ]

        df <- df[
          base::order(
            df$hour_key,
            df$map_type,
            df$palette,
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
        palette = base::vapply(
          paths,
          classify_palette,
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

      out <- out[
        base::order(out$hour_key, out$map_type, out$palette),
        ,
        drop = FALSE
      ]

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


    sequence_table <- shiny::reactive({

      df <- files_cache()

      if (base::is.null(df) || base::nrow(df) == 0) {
        return(base::data.frame())
      }

      map_type_now <- input$map_type %||% "wgs84"
      palette_now <- input$palette_filter %||% "color"

      out <- df[df$map_type == map_type_now, , drop = FALSE]

      if (!base::identical(palette_now, "all")) {
        out <- out[out$palette == palette_now, , drop = FALSE]
      }

      if (base::nrow(out) == 0) {
        return(base::data.frame())
      }

      out <- out[base::order(out$hour_key, out$alias), , drop = FALSE]
      base::rownames(out) <- NULL

      out
    })


    selected_frame <- shiny::reactive({

      x <- sequence_table()

      if (base::is.null(x) || base::nrow(x) == 0) {
        return(base::data.frame())
      }

      idx <- current_index()

      if (base::is.null(idx) || base::is.na(idx)) {
        idx <- 1L
      }

      idx <- max(1L, min(as.integer(idx), base::nrow(x)))

      x[idx, , drop = FALSE]
    })


    selected_png <- shiny::reactive({

      x <- selected_frame()

      if (base::is.null(x) || base::nrow(x) == 0) {
        return(NA_character_)
      }

      x$path[[1]]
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
        sequence_table()
        input$map_type
        input$palette_filter
      },
      {
        x <- sequence_table()

        if (base::is.null(x) || base::nrow(x) == 0) {
          current_index(1L)
          playing(FALSE)
          return()
        }

        idx <- current_index()

        if (base::is.null(idx) || base::is.na(idx) || idx < 1L) {
          idx <- 1L
        }

        if (idx > base::nrow(x)) {
          idx <- base::nrow(x)
        }

        current_index(as.integer(idx))
      }
    )

    # --------------------------------------------------------------------------
    # Animation controls
    # --------------------------------------------------------------------------

    shiny::observeEvent(input$first_frame, {
      playing(FALSE)
      current_index(1L)
    })


    shiny::observeEvent(input$previous_frame, {
      playing(FALSE)

      x <- sequence_table()

      if (base::is.null(x) || base::nrow(x) == 0) {
        current_index(1L)
        return()
      }

      current_index(max(1L, current_index() - 1L))
    })


    shiny::observeEvent(input$play_animation, {
      x <- sequence_table()

      if (base::is.null(x) || base::nrow(x) == 0) {
        playing(FALSE)
        current_index(1L)
        return()
      }

      playing(TRUE)
    })


    shiny::observeEvent(input$pause_animation, {
      playing(FALSE)
    })


    shiny::observeEvent(input$next_frame, {
      playing(FALSE)

      x <- sequence_table()

      if (base::is.null(x) || base::nrow(x) == 0) {
        current_index(1L)
        return()
      }

      current_index(min(base::nrow(x), current_index() + 1L))
    })


    shiny::observeEvent(input$last_frame, {
      playing(FALSE)

      x <- sequence_table()

      if (base::is.null(x) || base::nrow(x) == 0) {
        current_index(1L)
        return()
      }

      current_index(base::nrow(x))
    })


    shiny::observe({

      if (!base::isTRUE(playing())) {
        return()
      }

      delay_seconds <- suppressWarnings(as.numeric(input$delay_seconds %||% "1"))

      if (base::is.na(delay_seconds) || delay_seconds <= 0) {
        delay_seconds <- 1
      }

      shiny::invalidateLater(
        millis = delay_seconds * 1000,
        session = session
      )

      x <- sequence_table()

      if (base::is.null(x) || base::nrow(x) == 0) {
        playing(FALSE)
        current_index(1L)
        return()
      }

      idx <- current_index()

      if (base::is.null(idx) || base::is.na(idx)) {
        idx <- 1L
      }

      idx <- as.integer(idx)

      if (idx >= base::nrow(x)) {
        current_index(1L)
      } else {
        current_index(idx + 1L)
      }
    })

    # --------------------------------------------------------------------------
    # Render base map only
    # --------------------------------------------------------------------------

    output$map <- leaflet::renderLeaflet({

      map_type_now <- input$map_type %||% "wgs84"
      base_map_now <- current_base_map()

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

        return(
          mark_map_ready(
            m |>
              leaflet::setMaxBounds(
                lng1 = -180,
                lat1 = -90,
                lng2 = 180,
                lat2 = 90
              ) |>
              leaflet::fitBounds(
                lng1 = -180,
                lat1 = -90,
                lng2 = 180,
                lat2 = 90
              )
          )
        )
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

        return(
          mark_map_ready(
            m |>
              leaflet::setMaxBounds(
                lng1 = -180,
                lat1 = -85.05113,
                lng2 = 180,
                lat2 = 85.05113
              ) |>
              leaflet::setView(
                lng = -60,
                lat = 0,
                zoom = 2
              )
          )
        )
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

        return(
          mark_map_ready(
            m |>
              leaflet::setMaxBounds(
                lng1 = -1,
                lat1 = -1,
                lng2 = 1,
                lat2 = 1
              ) |>
              leaflet::fitBounds(
                lng1 = -1,
                lat1 = -1,
                lng2 = 1,
                lat2 = 1
              )
          )
        )
      }

      mark_map_ready(leaflet::leaflet())
    })

    # --------------------------------------------------------------------------
    # Update PNG overlay only
    # --------------------------------------------------------------------------

    shiny::observe({

      input$map_ready
      selected_png()
      input$opacity
      input$show_png
      input$show_bounds
      current_index()

      send_png_overlay(fit = FALSE)
    })


    shiny::observeEvent(input$fit_bounds, {
      send_fit_bounds()
    })


    shiny::observeEvent(input$map_ready, {
      send_png_overlay(fit = TRUE)
    })

    # --------------------------------------------------------------------------
    # Modal: files being animated
    # --------------------------------------------------------------------------

    shiny::observeEvent(input$show_files, {

      df <- sequence_table()

      if (base::is.null(df) || base::nrow(df) == 0) {

        shiny::showModal(
          shiny::modalDialog(
            title = "Files being animated in Map 02",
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
          "palette",
          "hour_label",
          "file_name",
          "path"
        ),
        base::names(df)
      )

      shiny::showModal(
        shiny::modalDialog(
          title = "Files being animated in Map 02",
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

    output$animation_status <- shiny::renderText({

      x <- sequence_table()

      if (base::is.null(x) || base::nrow(x) == 0) {
        return("Frame: 0 / 0 | stopped")
      }

      state <- if (base::isTRUE(playing())) {
        "playing"
      } else {
        "paused"
      }

      base::paste0(
        "Frame: ",
        current_index(),
        " / ",
        base::nrow(x),
        " | ",
        state
      )
    })


    output$selected_file_info <- shiny::renderText({

      frame_now <- selected_frame()
      path <- selected_png()

      if (base::is.null(frame_now) || base::nrow(frame_now) == 0) {
        return("No PNG files found.")
      }

      if (base::is.na(path) || !base::file.exists(path)) {
        return("No valid PNG selected.")
      }

      base::paste0(
        "FNP: ", frame_now$fnp[[1]],
        " | alias: ", frame_now$alias[[1]],
        " | time: ", frame_now$hour_label[[1]],
        " | file: ", base::basename(path),
        " | size: ", base::round(base::file.info(path)$size / 1024^2, 3), " MB"
      )
    })

    # --------------------------------------------------------------------------
    # Return reactives
    # --------------------------------------------------------------------------

    base::list(
      files = shiny::reactive({
        files_cache()
      }),

      sequence = shiny::reactive({
        sequence_table()
      }),

      selected_frame = shiny::reactive({
        selected_frame()
      }),

      selected_png = shiny::reactive({
        selected_png()
      }),

      current_index = shiny::reactive({
        current_index()
      }),

      playing = shiny::reactive({
        playing()
      }),

      map_type = shiny::reactive({
        input$map_type
      }),

      base_map = shiny::reactive({
        current_base_map()
      })
    )
  })
}
