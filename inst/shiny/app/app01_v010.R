library(shiny)
library(leaflet)
library(sf)
library(rnaturalearth)
library(colourpicker)

library("legionGOES.config")
library("legionGOES.downloader")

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

# ============================================================
# UTILIDAD GENERAL
# ============================================================

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

# ============================================================
# DATA_PROC FOLDER CONFIGURATION
# ============================================================

# The app searches directly inside cfg$paths$data_proc_dir.
# It also filters files so everything shown comes from one
# same LSTF-related subfolder. This avoids mixing PNG files, charts,
# CSV files, or JSON files from different runs/folders.
DATA_PROC_ROOT <- str_folder_path_data_proc

if (is.null(DATA_PROC_ROOT) || !nzchar(DATA_PROC_ROOT) || !dir.exists(DATA_PROC_ROOT)) {
  warning("Configured data_proc folder was not found in cfg$paths$data_proc_dir.")
  DATA_DIRS <- character()
} else {
  DATA_DIRS <- normalizePath(DATA_PROC_ROOT, winslash = "/", mustWork = TRUE)
}

RESOURCE_TABLE <- data.frame(
  prefix = character(),
  directory = character(),
  stringsAsFactors = FALSE
)

if (length(DATA_DIRS) > 0) {
  addResourcePath(
    prefix = "data_proc_files",
    directoryPath = DATA_DIRS[[1]]
  )

  RESOURCE_TABLE <- data.frame(
    prefix = "data_proc_files",
    directory = DATA_DIRS[[1]],
    stringsAsFactors = FALSE
  )
}

# Keep this variable for compatibility with the PNG module.
PNG_RESOURCE_PREFIX <- if (nrow(RESOURCE_TABLE) > 0) {
  RESOURCE_TABLE$prefix[1]
} else {
  "data_proc_files"
}

make_relative_path <- function(path, root) {
  if (is.null(path) || is.na(path) || !nzchar(path)) {
    return("")
  }

  if (is.null(root) || is.na(root) || !nzchar(root)) {
    return(basename(path))
  }

  path_norm <- normalizePath(path, winslash = "/", mustWork = FALSE)
  root_norm <- normalizePath(root, winslash = "/", mustWork = FALSE)

  root_with_slash <- paste0(root_norm, "/")

  if (startsWith(path_norm, root_with_slash)) {
    return(substr(path_norm, nchar(root_with_slash) + 1, nchar(path_norm)))
  }

  if (identical(path_norm, root_norm)) {
    return(basename(path_norm))
  }

  basename(path_norm)
}

url_encode_relative_path <- function(rel_path) {
  if (is.null(rel_path) || is.na(rel_path) || !nzchar(rel_path)) {
    return("")
  }

  parts <- strsplit(rel_path, "/", fixed = TRUE)[[1]]

  paste(
    vapply(
      parts,
      function(x) {
        utils::URLencode(x, reserved = TRUE)
      },
      character(1)
    ),
    collapse = "/"
  )
}

detect_lstf_group <- function(path, data_proc_root, product = NULL) {
  if (is.null(path) || is.na(path) || !nzchar(path)) {
    return(NA_character_)
  }

  if (is.null(data_proc_root) || is.na(data_proc_root) || !nzchar(data_proc_root)) {
    return(NA_character_)
  }

  dir_path <- dirname(normalizePath(path, winslash = "/", mustWork = FALSE))
  root_norm <- normalizePath(data_proc_root, winslash = "/", mustWork = FALSE)

  rel_dir <- make_relative_path(dir_path, root_norm)
  parts <- strsplit(rel_dir, "/", fixed = TRUE)[[1]]
  parts <- parts[nzchar(parts)]

  if (length(parts) == 0) {
    if (!is.null(product) && identical(toupper(product), "LSTF")) {
      return(dir_path)
    }

    return(NA_character_)
  }

  lstf_idx <- which(tolower(parts) == "lstf" | grepl("lstf", parts, ignore.case = TRUE))

  if (length(lstf_idx) > 0) {
    idx <- lstf_idx[1]
    # Group = LSTF folder + its first subfolder, if present.
    # This way all visible files belong to the same
    # LSTF subfolder, even if it has internal subfolders.
    group_end <- min(length(parts), idx + 1L)
    group_rel <- paste(parts[seq_len(group_end)], collapse = "/")

    return(
      normalizePath(
        file.path(root_norm, group_rel),
        winslash = "/",
        mustWork = FALSE
      )
    )
  }

  if (!is.null(product) && identical(toupper(product), "LSTF")) {
    return(dir_path)
  }

  NA_character_
}

format_lstf_group_label <- function(group_path) {
  if (is.null(group_path) || is.na(group_path) || !nzchar(group_path)) {
    return("")
  }

  rel <- make_relative_path(group_path, DATA_PROC_ROOT)

  if (!nzchar(rel)) {
    return(basename(group_path))
  }

  rel
}

# ============================================================
# FILE INVENTORY FUNCTIONS
# ============================================================

extract_goes_key <- function(filename) {
  x <- basename(filename)
  m <- regexpr("s[0-9]{13,15}", x)

  if (m[1] == -1) {
    return(NA_character_)
  }

  regmatches(x, m)
}

detect_product <- function(filename) {
  x <- basename(filename)

  if (grepl("_LSTF-", x, ignore.case = TRUE)) {
    return("LSTF")
  }

  m <- regexpr("_[A-Za-z0-9]+-fnp[0-9]+", x)

  if (m[1] == -1) {
    return(NA_character_)
  }

  token <- regmatches(x, m)
  token <- sub("^_", "", token)
  token <- sub("-fnp[0-9]+$", "", token)

  token
}

detect_goes_position <- function(path) {
  x <- toupper(basename(path))
  p <- toupper(path)

  if (grepl("EAST", x, fixed = TRUE) || grepl("GOESEAST", x, fixed = TRUE) ||
      grepl("_G16_", x, fixed = TRUE) || grepl("_G19_", x, fixed = TRUE) ||
      grepl("GOES16", p, fixed = TRUE) || grepl("GOES19", p, fixed = TRUE) ||
      grepl("NOAA-GOES16", p, fixed = TRUE) || grepl("NOAA-GOES19", p, fixed = TRUE)) {
    return("EAST")
  }

  if (grepl("WEST", x, fixed = TRUE) || grepl("GOESWEST", x, fixed = TRUE) ||
      grepl("_G17_", x, fixed = TRUE) || grepl("_G18_", x, fixed = TRUE) ||
      grepl("GOES17", p, fixed = TRUE) || grepl("GOES18", p, fixed = TRUE) ||
      grepl("NOAA-GOES17", p, fixed = TRUE) || grepl("NOAA-GOES18", p, fixed = TRUE)) {
    return("WEST")
  }

  NA_character_
}

detect_png_crs <- function(filename) {
  x <- basename(filename)

  if (grepl("CRS-WGS84", x, ignore.case = TRUE)) {
    return("wgs84")
  }

  if (grepl("CRS-Mercator", x, ignore.case = TRUE)) {
    return("mercator")
  }

  if (grepl("CRS-GoesEAST", x, ignore.case = TRUE)) {
    return("goes_east")
  }

  NA_character_
}

detect_asset_type <- function(filename) {
  x <- basename(filename)
  ext <- tolower(tools::file_ext(x))

  if (!is.na(detect_png_crs(x)) && ext == "png") {
    return("map_png")
  }

  if (grepl("Histogram-Plotly\\.html$", x, ignore.case = TRUE)) {
    return("histogram_html")
  }

  if (grepl("Histogram-Plotly\\.png$", x, ignore.case = TRUE)) {
    return("histogram_png")
  }

  if (grepl("Histogram-Plotly\\.json$", x, ignore.case = TRUE)) {
    return("histogram_json")
  }

  if (grepl("Boxplot-Plotly\\.html$", x, ignore.case = TRUE)) {
    return("boxplot_html")
  }

  if (grepl("Boxplot-Plotly\\.png$", x, ignore.case = TRUE)) {
    return("boxplot_png")
  }

  if (grepl("Boxplot-Plotly\\.json$", x, ignore.case = TRUE)) {
    return("boxplot_json")
  }

  if (grepl("General-Info\\.csv$", x, ignore.case = TRUE)) {
    return("general_info_csv")
  }

  if (grepl("General-Info\\.json$", x, ignore.case = TRUE)) {
    return("general_info_json")
  }

  if (grepl("Pixel-Info\\.csv$", x, ignore.case = TRUE)) {
    return("pixel_info_csv")
  }

  if (grepl("Pixel-Info\\.json$", x, ignore.case = TRUE)) {
    return("pixel_info_json")
  }

  if (grepl("Position-Stats.*\\.csv$", x, ignore.case = TRUE)) {
    return("position_stats_csv")
  }

  if (grepl("Position-Stats.*\\.json$", x, ignore.case = TRUE)) {
    return("position_stats_json")
  }

  if (grepl("Dispersion-Stats.*\\.csv$", x, ignore.case = TRUE)) {
    return("dispersion_stats_csv")
  }

  if (grepl("Dispersion-Stats.*\\.json$", x, ignore.case = TRUE)) {
    return("dispersion_stats_json")
  }

  NA_character_
}

format_goes_key_label <- function(key) {
  if (is.na(key) || !nzchar(key)) {
    return("")
  }

  digits <- sub("^s", "", key)

  if (nchar(digits) < 13) {
    return(key)
  }

  year <- substr(digits, 1, 4)
  doy <- substr(digits, 5, 7)
  hhmmss <- substr(digits, 8, 13)

  date_value <- tryCatch(
    {
      as.Date(as.integer(doy) - 1, origin = paste0(year, "-01-01"))
    },
    error = function(e) {
      NA
    }
  )

  if (is.na(date_value)) {
    return(key)
  }

  hh <- substr(hhmmss, 1, 2)
  mm <- substr(hhmmss, 3, 4)
  ss <- substr(hhmmss, 5, 6)

  paste0(
    format(date_value, "%Y-%m-%d"),
    " ",
    hh, ":", mm, ":", ss,
    "  |  ",
    key
  )
}

scan_file_inventory <- function(data_dirs, data_proc_root = DATA_PROC_ROOT) {
  empty_inventory <- data.frame(
    key = character(),
    product = character(),
    position = character(),
    crs = character(),
    asset_type = character(),
    path = character(),
    basename = character(),
    source_dir = character(),
    lstf_group = character(),
    lstf_group_label = character(),
    rel_path = character(),
    stringsAsFactors = FALSE
  )

  if (length(data_dirs) == 0) {
    return(empty_inventory)
  }

  files <- unlist(
    lapply(
      data_dirs,
      function(d) {
        list.files(
          path = d,
          pattern = "\\.(png|html|json|csv)$",
          full.names = TRUE,
          ignore.case = TRUE,
          recursive = TRUE
        )
      }
    ),
    use.names = FALSE
  )

  if (length(files) == 0) {
    return(empty_inventory)
  }

  paths <- normalizePath(files, winslash = "/", mustWork = TRUE)

  product_vec <- vapply(paths, detect_product, character(1))
  lstf_group_vec <- vapply(
    seq_along(paths),
    function(i) {
      detect_lstf_group(
        path = paths[[i]],
        data_proc_root = data_proc_root,
        product = product_vec[[i]]
      )
    },
    character(1)
  )

  inv <- data.frame(
    key = vapply(paths, extract_goes_key, character(1)),
    product = product_vec,
    position = vapply(paths, detect_goes_position, character(1)),
    crs = vapply(paths, detect_png_crs, character(1)),
    asset_type = vapply(paths, detect_asset_type, character(1)),
    path = paths,
    basename = basename(paths),
    source_dir = dirname(paths),
    lstf_group = lstf_group_vec,
    lstf_group_label = vapply(lstf_group_vec, format_lstf_group_label, character(1)),
    rel_path = vapply(paths, make_relative_path, character(1), root = data_proc_root),
    stringsAsFactors = FALSE
  )

  # Keep only detectable LSTF files with timestamp and known type.
  # Require lstf_group to guarantee subfolders are not mixed.
  inv <- inv[
    !is.na(inv$key) &
      nzchar(inv$key) &
      !is.na(inv$asset_type) &
      nzchar(inv$asset_type) &
      !is.na(inv$product) &
      toupper(inv$product) == "LSTF" &
      !is.na(inv$lstf_group) &
      nzchar(inv$lstf_group),
    ,
    drop = FALSE
  ]

  inv <- inv[
    order(
      inv$lstf_group_label,
      inv$key,
      inv$product,
      inv$asset_type,
      inv$crs,
      inv$basename
    ),
    ,
    drop = FALSE
  ]

  rownames(inv) <- NULL

  inv
}

path_to_resource_url <- function(path) {
  if (is.null(path) || is.na(path) || !nzchar(path) || nrow(RESOURCE_TABLE) == 0) {
    return(NULL)
  }

  path_norm <- normalizePath(path, winslash = "/", mustWork = FALSE)

  idx <- which(
    vapply(
      seq_len(nrow(RESOURCE_TABLE)),
      function(i) {
        root_norm <- RESOURCE_TABLE$directory[[i]]
        root_with_slash <- paste0(root_norm, "/")

        identical(path_norm, root_norm) || startsWith(path_norm, root_with_slash)
      },
      logical(1)
    )
  )

  if (length(idx) == 0) {
    return(NULL)
  }

  i <- idx[which.max(nchar(RESOURCE_TABLE$directory[idx]))]
  root_norm <- RESOURCE_TABLE$directory[[i]]
  rel_path <- make_relative_path(path_norm, root_norm)

  paste0(
    RESOURCE_TABLE$prefix[[i]],
    "/",
    url_encode_relative_path(rel_path)
  )
}

get_asset_path <- function(inventory, key, asset_type, product = NULL, crs = NULL) {
  if (is.null(key) || is.na(key) || !nzchar(key)) {
    return(NULL)
  }

  x <- inventory[
    inventory$key == key & inventory$asset_type == asset_type,
    ,
    drop = FALSE
  ]

  if (!is.null(product)) {
    x <- x[is.na(x$product) | x$product == product, , drop = FALSE]
  }

  if (!is.null(crs)) {
    x <- x[!is.na(x$crs) & x$crs == crs, , drop = FALSE]
  }

  if (nrow(x) == 0) {
    return(NULL)
  }

  x$path[1]
}

get_png_path <- function(inventory, key, crs) {
  get_asset_path(
    inventory = inventory,
    key = key,
    asset_type = "map_png",
    product = NULL,
    crs = crs
  )
}

read_csv_safe <- function(path) {
  if (is.null(path) || is.na(path) || !file.exists(path)) {
    return(NULL)
  }

  tryCatch(
    {
      read.csv(
        file = path,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    },
    error = function(e) {
      NULL
    }
  )
}

csv_table_ui <- function(path, empty_message = "File not found.") {
  df <- read_csv_safe(path)

  if (is.null(df) || nrow(df) == 0) {
    return(
      div(
        style = "font-size:12px; color:#777;",
        empty_message
      )
    )
  }

  header <- tags$tr(
    lapply(
      names(df),
      function(nm) {
        tags$th(nm)
      }
    )
  )

  rows <- lapply(
    seq_len(nrow(df)),
    function(i) {
      tags$tr(
        lapply(
          df[i, , drop = FALSE],
          function(value) {
            tags$td(as.character(value))
          }
        )
      )
    }
  )

  tags$table(
    class = "info-table",
    tags$thead(header),
    tags$tbody(rows)
  )
}

all_file_inventory <- scan_file_inventory(DATA_DIRS, data_proc_root = DATA_PROC_ROOT)

# The app must not use every processed file by default.
# These initial choices stay empty until the user explicitly chooses one action
# in the top FASTER EXAMPLE menu:
#   1) Download and Process LAST file Online
#   2) Use Local Processed Files
png_inventory <- all_file_inventory[FALSE, , drop = FALSE]

lstf_folder_choices <- c("No active data selection yet. Use the top menu first." = "")
lstf_selected_default <- ""
png_choices <- c("No active data selection yet. Use the top menu first." = "")
png_selected_default <- ""

get_keys_for_lstf_group <- function(inventory, lstf_group) {
  if (is.null(inventory) || nrow(inventory) == 0) {
    return(character())
  }

  if (is.null(lstf_group) || is.na(lstf_group) || !nzchar(lstf_group)) {
    return(character())
  }

  x <- inventory[
    inventory$lstf_group == lstf_group,
    ,
    drop = FALSE
  ]

  keys <- sort(unique(x$key))
  keys <- keys[!is.na(keys) & nzchar(keys)]

  keys
}

filter_inventory_by_position <- function(inventory, position = NULL) {
  if (is.null(inventory) || nrow(inventory) == 0) {
    return(inventory)
  }

  if (is.null(position) || is.na(position) || !nzchar(position)) {
    return(inventory[FALSE, , drop = FALSE])
  }

  position <- toupper(as.character(position[[1]]))

  if (!position %in% c("EAST", "WEST")) {
    return(inventory[FALSE, , drop = FALSE])
  }

  if (!"position" %in% names(inventory)) {
    return(inventory[FALSE, , drop = FALSE])
  }

  out <- inventory[
    !is.na(inventory$position) &
      nzchar(inventory$position) &
      inventory$position == position,
    ,
    drop = FALSE
  ]

  out
}

# ============================================================
# BASE MAP UI MODULE
# ============================================================

baseMapUI <- function(id, height = "100vh", right_menu_ui = NULL, top_menu_ui = NULL, bottom_menu_ui = NULL, map_overlays_ui = NULL) {
  ns <- NS(id)

  CRS_INICIAL <- "wgs84"
  MAPA_CONTINUO_INICIAL <- "si"

  MAPA_WGS84_INICIAL <- "NASA GIBS Blue Marble NG"

  COLOR_FONDO_MAPA_INICIAL <- "#d8eef7"
  COLOR_LINEAS_INICIAL <- "#111111"
  GROSOR_LINEAS_INICIAL <- 0.5

  mercator_choices <- c(
    "OpenStreetMap",
    "CartoDB Positron",
    "Esri World Imagery"
  )

  wgs84_choices <- c(
    "NASA GIBS Blue Marble NG",
    "Classic school map",
    "Pastel school map",
    "Gray school map",
    "EOX Sentinel-2 Cloudless 2023 - WGS84",
    "NASA GIBS VIIRS luces nocturnas 2012",
    "OSM WMS - terrestris calles/rutas"
  )

  map_container_id <- ns("map_container")
  map_id <- ns("map")
  left_menu_id <- ns("leftMenu")
  right_menu_id <- ns("rightMenu")
  top_menu_id <- ns("topMenu")
  bottom_menu_id <- ns("bottomMenu")
  map_info_button_id <- ns("mapInfoButton")
  map_info_panel_id <- ns("mapInfoPanel")
  close_map_info_id <- ns("closeMapInfo")

  bg_message_handler <- ns("setMapBgColor")
  png_overlay_message_handler <- ns("setPngOverlay")

  top_menu_content <- if (is.null(top_menu_ui)) {
    div(
      class = "help-text-small",
      "Top menu reserved."
    )
  } else {
    top_menu_ui
  }

  bottom_menu_content <- if (is.null(bottom_menu_ui)) {
    div(
      class = "help-text-small",
      "Bottom menu reserved."
    )
  } else {
    bottom_menu_ui
  }

  tagList(
    tags$head(
      tags$style(HTML(sprintf("
        #%s {
          --map-bg-color: %s;
          position: relative;
          width: 100%%;
          height: %s;
          background: var(--map-bg-color);
          overflow: hidden;
          margin: 0;
          padding: 0;
        }

        #%s #%s {
          width: 100%% !important;
          height: 100%% !important;
          background: var(--map-bg-color) !important;
        }

        #%s .leaflet-container {
          background: var(--map-bg-color) !important;
        }

        #%s .leaflet-control-attribution {
          display: none !important;
        }

        #%s .leaflet-tile {
          border: none !important;
          outline: none !important;
        }

        #%s #%s,
        #%s #%s {
          position: absolute;
          top: 0;
          width: 360px;
          height: 100%%;
          background: rgba(255, 255, 255, 0.98);
          z-index: 9999;
          box-shadow: 0 0 18px rgba(0, 0, 0, 0.25);
          padding: 18px;
          transition: transform 0.25s ease-in-out;
          overflow-y: auto;
        }

        #%s #%s {
          left: 0;
          transform: translateX(-100%%);
        }

        #%s #%s {
          right: 0;
          transform: translateX(100%%);
        }

        #%s #%s.open,
        #%s #%s.open {
          transform: translateX(0);
        }

        #%s .menu-header {
          display: flex;
          justify-content: space-between;
          align-items: center;
          margin-bottom: 18px;
          border-bottom: 1px solid #ddd;
          padding-bottom: 10px;
        }

        #%s .menu-title {
          font-size: 20px;
          font-weight: bold;
        }

        #%s .close-menu {
          border: none;
          background: #eeeeee;
          font-size: 22px;
          width: 34px;
          height: 34px;
          border-radius: 50%%;
          cursor: pointer;
          line-height: 30px;
        }

        #%s .close-menu:hover {
          background: #dddddd;
        }

        #%s .menu-section {
          margin-top: 18px;
          padding-top: 12px;
          border-top: 1px solid #eeeeee;
        }

        #%s .help-text-small {
          color: #666666;
          font-size: 12px;
          margin-top: 8px;
        }

        #%s #%s {
          position: absolute;
          top: 16px;
          right: 16px;
          z-index: 8000;
          width: 42px;
          height: 42px;
          border-radius: 50%%;
          border: none;
          background: rgba(255, 255, 255, 0.95);
          box-shadow: 0 2px 8px rgba(0, 0, 0, 0.35);
          font-size: 22px;
          font-weight: bold;
          cursor: pointer;
        }

        #%s #%s:hover {
          background: white;
        }

        #%s #%s {
          position: absolute;
          top: 68px;
          right: 16px;
          z-index: 8000;
          width: 330px;
          background: rgba(255, 255, 255, 0.98);
          border-radius: 10px;
          box-shadow: 0 2px 12px rgba(0, 0, 0, 0.35);
          padding: 14px;
          display: none;
        }

        #%s #%s.open {
          display: block;
        }

        #%s .map-info-header {
          display: flex;
          justify-content: space-between;
          align-items: center;
          border-bottom: 1px solid #ddd;
          padding-bottom: 8px;
          margin-bottom: 10px;
        }

        #%s .map-info-title {
          font-size: 17px;
          font-weight: bold;
        }

        #%s #%s {
          border: none;
          background: #eeeeee;
          font-size: 20px;
          width: 30px;
          height: 30px;
          border-radius: 50%%;
          cursor: pointer;
          line-height: 26px;
        }

        #%s #%s:hover {
          background: #dddddd;
        }

        #%s .info-row {
          margin-bottom: 8px;
          font-size: 14px;
        }

        #%s .info-label {
          font-weight: bold;
        }
      ",
                              map_container_id, COLOR_FONDO_MAPA_INICIAL, height,
                              map_container_id, map_id,
                              map_container_id,
                              map_container_id,
                              map_container_id,
                              map_container_id, left_menu_id,
                              map_container_id, right_menu_id,
                              map_container_id, left_menu_id,
                              map_container_id, right_menu_id,
                              map_container_id, left_menu_id,
                              map_container_id, right_menu_id,
                              map_container_id,
                              map_container_id,
                              map_container_id,
                              map_container_id,
                              map_container_id,
                              map_container_id,
                              map_container_id, map_info_button_id,
                              map_container_id, map_info_button_id,
                              map_container_id, map_info_panel_id,
                              map_container_id, map_info_panel_id,
                              map_container_id,
                              map_container_id,
                              map_container_id, close_map_info_id,
                              map_container_id, close_map_info_id,
                              map_container_id,
                              map_container_id
      ))),

      tags$style(HTML(paste0(
        "#", map_container_id, " #", top_menu_id, ",\n",
        "#", map_container_id, " #", bottom_menu_id, " {\n",
        "  position: absolute;\n",
        "  left: 50%;\n",
        "  width: min(760px, calc(100% - 80px));\n",
        "  max-height: 42%;\n",
        "  background: rgba(255, 255, 255, 0.98);\n",
        "  z-index: 9999;\n",
        "  box-shadow: 0 0 18px rgba(0, 0, 0, 0.25);\n",
        "  padding: 18px;\n",
        "  overflow-y: auto;\n",
        "  transition: transform 0.25s ease-in-out;\n",
        "}\n\n",
        "#", map_container_id, " #", top_menu_id, " {\n",
        "  top: 0;\n",
        "  transform: translate(-50%, -100%);\n",
        "}\n\n",
        "#", map_container_id, " #", bottom_menu_id, " {\n",
        "  bottom: 0;\n",
        "  transform: translate(-50%, 100%);\n",
        "}\n\n",
        "#", map_container_id, " #", top_menu_id, ".open,\n",
        "#", map_container_id, " #", bottom_menu_id, ".open {\n",
        "  transform: translate(-50%, 0);\n",
        "}\n"
      ))),

      {
        js_code <- paste0(
          "\n        (function() {\n          document.addEventListener('DOMContentLoaded', function() {\n\n            const EDGE_PX = 26;\n            const HOT_ZONE_TOP_RATIO = 0.35;\n            const HOT_ZONE_BOTTOM_RATIO = 0.65;\n\n            const mapContainer = document.getElementById('",
          map_container_id,
          "');\n            const leftMenu = document.getElementById('",
          left_menu_id,
          "');\n            const rightMenu = document.getElementById('",
          right_menu_id,
          "');\n\n            if (!mapContainer || !leftMenu || !rightMenu) {\n              return;\n            }\n\n            function setMapBgColor(color) {\n              mapContainer.style.setProperty('--map-bg-color', color);\n              mapContainer.style.backgroundColor = color;\n\n              const mapElement = document.getElementById('",
          map_id,
          "');\n\n              if (mapElement) {\n                mapElement.style.backgroundColor = color;\n              }\n\n              mapContainer.querySelectorAll('.leaflet-container').forEach(function(el) {\n                el.style.backgroundColor = color;\n              });\n            }\n\n            if (window.Shiny) {\n              Shiny.addCustomMessageHandler('",
          bg_message_handler,
          "', function(color) {\n                setMapBgColor(color);\n              });\n\n              Shiny.addCustomMessageHandler('",
          png_overlay_message_handler,
          "', function(msg) {\n\n                function applyPngOverlay(attempt) {\n                  attempt = attempt || 1;\n\n                  if (!window.HTMLWidgets || !window.L) {\n                    if (attempt < 50) {\n                      setTimeout(function() {\n                        applyPngOverlay(attempt + 1);\n                      }, 100);\n                    }\n                    return;\n                  }\n\n                  const widget = HTMLWidgets.find('#' + msg.map_id);\n\n                  if (!widget || !widget.getMap) {\n                    if (attempt < 50) {\n                      setTimeout(function() {\n                        applyPngOverlay(attempt + 1);\n                      }, 100);\n                    }\n                    return;\n                  }\n\n                  const leafletMap = widget.getMap();\n\n                  if (!leafletMap.__externalImageOverlays) {\n                    leafletMap.__externalImageOverlays = {};\n                  }\n\n                  if (!leafletMap.__externalImageOverlayGroups) {\n                    leafletMap.__externalImageOverlayGroups = {};\n                  }\n\n                  if (!leafletMap.__externalImageOverlaySeq) {\n                    leafletMap.__externalImageOverlaySeq = {};\n                  }\n\n                  const key = msg.group || msg.layer_id || 'png_overlay';\n\n                  function removeOverlaySafely(overlay) {\n                    if (overlay && leafletMap.hasLayer(overlay)) {\n                      leafletMap.removeLayer(overlay);\n                    }\n                  }\n\n                  function removeAllOverlaysForKey() {\n                    const overlays = leafletMap.__externalImageOverlayGroups[key] || [];\n\n                    overlays.forEach(function(overlay) {\n                      removeOverlaySafely(overlay);\n                    });\n\n                    const trackedOverlay = leafletMap.__externalImageOverlays[key];\n                    removeOverlaySafely(trackedOverlay);\n\n                    leafletMap.__externalImageOverlayGroups[key] = [];\n                    delete leafletMap.__externalImageOverlays[key];\n                  }\n\n                  function keepOnlyOverlaysForKey(overlaysToKeep) {
                    const oldOverlays = leafletMap.__externalImageOverlayGroups[key] || [];

                    oldOverlays.forEach(function(overlay) {
                      if (overlaysToKeep.indexOf(overlay) === -1) {
                        removeOverlaySafely(overlay);
                      }
                    });

                    leafletMap.__externalImageOverlayGroups[key] = overlaysToKeep;
                    leafletMap.__externalImageOverlays[key] = overlaysToKeep[0] || null;
                  }\n\n                  leafletMap.__externalImageOverlaySeq[key] =\n                    (leafletMap.__externalImageOverlaySeq[key] || 0) + 1;\n\n                  const seq = leafletMap.__externalImageOverlaySeq[key];\n\n                  if (msg.clear_only) {\n                    removeAllOverlaysForKey();\n                    return;\n                  }\n\n                  const boundsList = msg.bounds_list || [msg.bounds];
                  const newOverlays = [];
                  let loadedCount = 0;
                  let failed = false;

                  if (!leafletMap.__externalImageOverlayGroups[key]) {
                    leafletMap.__externalImageOverlayGroups[key] = [];
                  }

                  function removeNewOverlays() {
                    newOverlays.forEach(function(overlay) {
                      removeOverlaySafely(overlay);
                    });

                    leafletMap.__externalImageOverlayGroups[key] =
                      (leafletMap.__externalImageOverlayGroups[key] || []).filter(function(overlay) {
                        return newOverlays.indexOf(overlay) === -1;
                      });
                  }

                  boundsList.forEach(function(bounds) {
                    const overlay = L.imageOverlay(
                      msg.url,
                      bounds,
                      {
                        opacity: 0,
                        pane: msg.pane,
                        interactive: false
                      }
                    );

                    newOverlays.push(overlay);
                    leafletMap.__externalImageOverlayGroups[key].push(overlay);

                    overlay.on('load', function() {
                      if (failed) {
                        return;
                      }

                      if (leafletMap.__externalImageOverlaySeq[key] !== seq) {
                        removeNewOverlays();
                        return;
                      }

                      loadedCount = loadedCount + 1;

                      if (loadedCount === newOverlays.length) {
                        newOverlays.forEach(function(item) {
                          item.setOpacity(1);
                        });

                        keepOnlyOverlaysForKey(newOverlays);
                      }
                    });

                    overlay.on('error', function() {
                      failed = true;
                      removeNewOverlays();
                    });

                    overlay.addTo(leafletMap);
                  });\n                }\n\n                applyPngOverlay(1);\n              });\n            }\n\n            function openLeftMenu() {\n              leftMenu.classList.add('open');\n            }\n\n            function openRightMenu() {\n              rightMenu.classList.add('open');\n            }\n\n            function closeMenus() {\n              leftMenu.classList.remove('open');\n              rightMenu.classList.remove('open');\n            }\n\n            function mouseIsOnCentralLeftMapEdge(e) {\n              const rect = mapContainer.getBoundingClientRect();\n\n              const insideHorizontalTrigger =\n                e.clientX >= rect.left &&\n                e.clientX <= rect.left + EDGE_PX;\n\n              const yTop = rect.top + rect.height * HOT_ZONE_TOP_RATIO;\n              const yBottom = rect.top + rect.height * HOT_ZONE_BOTTOM_RATIO;\n\n              const insideVerticalTrigger =\n                e.clientY >= yTop &&\n                e.clientY <= yBottom;\n\n              return insideHorizontalTrigger && insideVerticalTrigger;\n            }\n\n            function mouseIsOnCentralRightMapEdge(e) {\n              const rect = mapContainer.getBoundingClientRect();\n\n              const insideHorizontalTrigger =\n                e.clientX >= rect.right - EDGE_PX &&\n                e.clientX <= rect.right;\n\n              const yTop = rect.top + rect.height * HOT_ZONE_TOP_RATIO;\n              const yBottom = rect.top + rect.height * HOT_ZONE_BOTTOM_RATIO;\n\n              const insideVerticalTrigger =\n                e.clientY >= yTop &&\n                e.clientY <= yBottom;\n\n              return insideHorizontalTrigger && insideVerticalTrigger;\n            }\n\n            function bindMapInfoEvents() {\n              const mapInfoButton = document.getElementById('",
          map_info_button_id,
          "');\n              const mapInfoPanel = document.getElementById('",
          map_info_panel_id,
          "');\n              const closeMapInfo = document.getElementById('",
          close_map_info_id,
          "');\n\n              if (mapInfoButton && !mapInfoButton.dataset.bound) {\n                mapInfoButton.dataset.bound = 'true';\n\n                mapInfoButton.addEventListener('click', function(e) {\n                  e.stopPropagation();\n\n                  const panel = document.getElementById('",
          map_info_panel_id,
          "');\n\n                  if (panel) {\n                    panel.classList.toggle('open');\n                  }\n                });\n              }\n\n              if (mapInfoPanel && !mapInfoPanel.dataset.bound) {\n                mapInfoPanel.dataset.bound = 'true';\n\n                mapInfoPanel.addEventListener('click', function(e) {\n                  e.stopPropagation();\n                });\n              }\n\n              if (closeMapInfo && !closeMapInfo.dataset.bound) {\n                closeMapInfo.dataset.bound = 'true';\n\n                closeMapInfo.addEventListener('click', function(e) {\n                  e.stopPropagation();\n\n                  const panel = document.getElementById('",
          map_info_panel_id,
          "');\n\n                  if (panel) {\n                    panel.classList.remove('open');\n                  }\n                });\n              }\n            }\n\n            mapContainer.addEventListener('mousemove', function(e) {\n              if (mouseIsOnCentralLeftMapEdge(e)) {\n                openLeftMenu();\n              }\n\n              if (mouseIsOnCentralRightMapEdge(e)) {\n                openRightMenu();\n              }\n            });\n\n            mapContainer.addEventListener('click', function(e) {\n              if (\n                e.target.closest('#",
          left_menu_id,
          "') ||\n                e.target.closest('#",
          right_menu_id,
          "') ||\n                e.target.closest('#",
          map_info_panel_id,
          "') ||\n                e.target.closest('#",
          map_info_button_id,
          "')\n              ) {\n                return;\n              }\n\n              closeMenus();\n\n              const panel = document.getElementById('",
          map_info_panel_id,
          "');\n\n              if (panel) {\n                panel.classList.remove('open');\n              }\n            }, true);\n\n            mapContainer.querySelectorAll('.close-menu').forEach(function(btn) {\n              btn.addEventListener('click', function(e) {\n                e.stopPropagation();\n                closeMenus();\n              });\n            });\n\n            leftMenu.addEventListener('click', function(e) {\n              e.stopPropagation();\n            });\n\n            rightMenu.addEventListener('click', function(e) {\n              e.stopPropagation();\n            });\n\n            bindMapInfoEvents();\n\n            const observer = new MutationObserver(function() {\n              bindMapInfoEvents();\n            });\n\n            observer.observe(mapContainer, {\n              childList: true,\n              subtree: true\n            });\n\n          });\n        })();"
        )

        tags$script(HTML(js_code))
      },

      {
        four_menu_js_code <- paste0(
          "\n        (function() {\n",
          "          document.addEventListener('DOMContentLoaded', function() {\n",
          "            const EDGE_PX = 26;\n",
          "            const HOT_ZONE_LEFT_RATIO = 0.35;\n",
          "            const HOT_ZONE_RIGHT_RATIO = 0.65;\n\n",
          "            const mapContainer = document.getElementById('", map_container_id, "');\n",
          "            const leftMenu = document.getElementById('", left_menu_id, "');\n",
          "            const rightMenu = document.getElementById('", right_menu_id, "');\n",
          "            const topMenu = document.getElementById('", top_menu_id, "');\n",
          "            const bottomMenu = document.getElementById('", bottom_menu_id, "');\n",
          "            const mapInfoPanel = document.getElementById('", map_info_panel_id, "');\n",
          "            const mapInfoButton = document.getElementById('", map_info_button_id, "');\n\n",
          "            if (!mapContainer || !topMenu || !bottomMenu) {\n",
          "              return;\n",
          "            }\n\n",
          "            function openTopMenu() {\n",
          "              topMenu.classList.add('open');\n",
          "            }\n\n",
          "            function openBottomMenu() {\n",
          "              bottomMenu.classList.add('open');\n",
          "            }\n\n",
          "            function closeTopBottomMenus() {\n",
          "              topMenu.classList.remove('open');\n",
          "              bottomMenu.classList.remove('open');\n",
          "            }\n\n",
          "            function mouseIsOnCentralTopMapEdge(e) {\n",
          "              const rect = mapContainer.getBoundingClientRect();\n",
          "              const xLeft = rect.left + rect.width * HOT_ZONE_LEFT_RATIO;\n",
          "              const xRight = rect.left + rect.width * HOT_ZONE_RIGHT_RATIO;\n",
          "              return (\n",
          "                e.clientY >= rect.top &&\n",
          "                e.clientY <= rect.top + EDGE_PX &&\n",
          "                e.clientX >= xLeft &&\n",
          "                e.clientX <= xRight\n",
          "              );\n",
          "            }\n\n",
          "            function mouseIsOnCentralBottomMapEdge(e) {\n",
          "              const rect = mapContainer.getBoundingClientRect();\n",
          "              const xLeft = rect.left + rect.width * HOT_ZONE_LEFT_RATIO;\n",
          "              const xRight = rect.left + rect.width * HOT_ZONE_RIGHT_RATIO;\n",
          "              return (\n",
          "                e.clientY >= rect.bottom - EDGE_PX &&\n",
          "                e.clientY <= rect.bottom &&\n",
          "                e.clientX >= xLeft &&\n",
          "                e.clientX <= xRight\n",
          "              );\n",
          "            }\n\n",
          "            mapContainer.addEventListener('mousemove', function(e) {\n",
          "              if (mouseIsOnCentralTopMapEdge(e)) {\n",
          "                openTopMenu();\n",
          "              }\n\n",
          "              if (mouseIsOnCentralBottomMapEdge(e)) {\n",
          "                openBottomMenu();\n",
          "              }\n",
          "            });\n\n",
          "            mapContainer.addEventListener('click', function(e) {\n",
          "              if (\n",
          "                e.target.closest('#", top_menu_id, "') ||\n",
          "                e.target.closest('#", bottom_menu_id, "') ||\n",
          "                e.target.closest('#", left_menu_id, "') ||\n",
          "                e.target.closest('#", right_menu_id, "') ||\n",
          "                e.target.closest('#", map_info_panel_id, "') ||\n",
          "                e.target.closest('#", map_info_button_id, "')\n",
          "              ) {\n",
          "                return;\n",
          "              }\n\n",
          "              closeTopBottomMenus();\n",
          "            }, true);\n\n",
          "            topMenu.addEventListener('click', function(e) {\n",
          "              e.stopPropagation();\n",
          "            });\n\n",
          "            bottomMenu.addEventListener('click', function(e) {\n",
          "              e.stopPropagation();\n",
          "            });\n\n",
          "            topMenu.querySelectorAll('.close-menu').forEach(function(btn) {\n",
          "              btn.addEventListener('click', function(e) {\n",
          "                e.stopPropagation();\n",
          "                topMenu.classList.remove('open');\n",
          "              });\n",
          "            });\n\n",
          "            bottomMenu.querySelectorAll('.close-menu').forEach(function(btn) {\n",
          "              btn.addEventListener('click', function(e) {\n",
          "                e.stopPropagation();\n",
          "                bottomMenu.classList.remove('open');\n",
          "              });\n",
          "            });\n",
          "          });\n",
          "        })();"
        )

        tags$script(HTML(four_menu_js_code))
      }
    ),

    div(
      id = map_container_id,

      div(
        id = left_menu_id,

        div(
          class = "menu-header",
          div(class = "menu-title", "Map"),
          tags$button(class = "close-menu", HTML("&times;"))
        ),

        div(
          class = "menu-section",

          radioButtons(
            inputId = ns("crs_tipo"),
            label = "Display system",
            choices = c(
              "Mercator / EPSG:3857" = "mercator",
              "WGS84 / EPSG:4326" = "wgs84"
            ),
            selected = CRS_INICIAL
          )
        ),

        conditionalPanel(
          condition = "input.crs_tipo == 'mercator'",
          ns = ns,

          div(
            class = "menu-section",

            selectInput(
              inputId = ns("mapa_mercator"),
              label = "Map de fondo Mercator",
              choices = mercator_choices,
              selected = mercator_choices[1]
            )
          )
        ),

        conditionalPanel(
          condition = "input.crs_tipo == 'wgs84'",
          ns = ns,

          div(
            class = "menu-section",

            selectInput(
              inputId = ns("mapa_wgs84"),
              label = "Map de fondo WGS84",
              choices = wgs84_choices,
              selected = MAPA_WGS84_INICIAL
            )
          )
        ),

        div(
          class = "menu-section",

          radioButtons(
            inputId = ns("mapa_continuo"),
            label = "Map continuo",
            choices = c(
              "Yes" = "si",
              "No" = "no"
            ),
            selected = MAPA_CONTINUO_INICIAL
          )
        ),

        div(
          class = "menu-section",

          colourInput(
            inputId = ns("color_fondo_mapa"),
            label = "Background color behind map",
            value = COLOR_FONDO_MAPA_INICIAL,
            allowTransparent = FALSE
          )
        ),

        div(
          class = "menu-section",

          checkboxInput(
            inputId = ns("mostrar_limites_internacionales"),
            label = "Show international boundaries",
            value = TRUE
          ),

          checkboxInput(
            inputId = ns("mostrar_bordes_costeros"),
            label = "Show coastlines",
            value = FALSE
          ),

          checkboxInput(
            inputId = ns("mostrar_limites_subnacionales"),
            label = "Show internal administrative boundaries",
            value = FALSE
          ),

          colourInput(
            inputId = ns("color_lineas"),
            label = "Line color",
            value = COLOR_LINEAS_INICIAL,
            allowTransparent = FALSE
          ),

          sliderInput(
            inputId = ns("grosor_lineas"),
            label = "Line width",
            min = 0.1,
            max = 3,
            value = GROSOR_LINEAS_INICIAL,
            step = 0.1
          )
        ),

        div(
          class = "menu-section",

          checkboxInput(
            inputId = ns("mostrar_botones_mapa"),
            label = "Show map buttons",
            value = TRUE
          ),

          div(
            class = "help-text-small",
            "The zoom control is always visible."
          )
        )
      ),

      div(
        id = right_menu_id,

        div(
          class = "menu-header",
          div(class = "menu-title", "Data"),
          tags$button(class = "close-menu", HTML("&times;"))
        ),

        div(
          class = "menu-section",
          right_menu_ui
        )
      ),

      div(
        id = top_menu_id,

        div(
          class = "menu-header",
          div(class = "menu-title", "Top"),
          tags$button(class = "close-menu", HTML("&times;"))
        ),

        div(
          class = "menu-section",
          top_menu_content
        )
      ),

      div(
        id = bottom_menu_id,

        div(
          class = "menu-header",
          div(class = "menu-title", "Bottom"),
          tags$button(class = "close-menu", HTML("&times;"))
        ),

        div(
          class = "menu-section",
          bottom_menu_content
        )
      ),

      leafletOutput(ns("map")),

      map_overlays_ui,

      conditionalPanel(
        condition = "input.mostrar_botones_mapa == true",
        ns = ns,

        tags$button(
          id = map_info_button_id,
          title = "Map information",
          HTML("i")
        ),

        div(
          id = map_info_panel_id,

          div(
            class = "map-info-header",
            div(class = "map-info-title", "Map information"),
            tags$button(id = close_map_info_id, HTML("&times;"))
          ),

          uiOutput(ns("info_mapa"))
        )
      )
    )
  )
}

# ============================================================
# BASE MAP SERVER MODULE
# ============================================================

baseMapServer <- function(id) {
  moduleServer(id, function(input, output, session) {

    ZOOM_MINIMO <- 0
    ZOOM_MAXIMO <- 22

    ZOOM_SNAP <- 0.25
    ZOOM_DELTA <- 0.25
    WHEEL_PX_PER_ZOOM_LEVEL <- 180

    LNG_INICIAL <- -17.197278
    LAT_INICIAL <- 5.654295
    ZOOM_INICIAL <- 2

    ESCALA_CAPAS_VECTORIALES <- 50

    panes <- list(
      background = "backgroundPane",
      base = "basePane",
      raster = "rasterPane",
      mask = "maskPane",
      boundary = "boundaryPane",
      vector = "vectorPane",
      marker = "markerPane",
      label = "labelPane"
    )

    mercator_maps <- list(
      "OpenStreetMap" = list(
        type = "xyz",
        url = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
        attribution = "&copy; OpenStreetMap contributors",
        maxNativeZoom = 19
      ),

      "CartoDB Positron" = list(
        type = "xyz",
        url = "https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png",
        attribution = "&copy; OpenStreetMap contributors &copy; CARTO",
        maxNativeZoom = 20
      ),

      "Esri World Imagery" = list(
        type = "xyz",
        url = "https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}",
        attribution = "Tiles &copy; Esri",
        maxNativeZoom = 19
      )
    )

    wgs84_maps <- list(
      "NASA GIBS Blue Marble NG" = list(
        type = "wms",
        url = "https://gibs.earthdata.nasa.gov/wms/epsg4326/best/wms.cgi",
        layers = "BlueMarble_NextGeneration",
        attribution = "NASA GIBS",
        format = "image/jpeg",
        transparent = FALSE,
        version = "1.1.1",
        maxNativeZoom = 8
      ),

      "Classic school map" = list(
        type = "school",
        ocean = "#b9dcf7",
        land = "#f2e3b3",
        country_border = "#777777"
      ),

      "Pastel school map" = list(
        type = "school",
        ocean = "#d8eef7",
        land = "#d9e8c3",
        country_border = "#8a9a78"
      ),

      "Gray school map" = list(
        type = "school",
        ocean = "#f2f2f2",
        land = "#d9d9d9",
        country_border = "#888888"
      ),

      "EOX Sentinel-2 Cloudless 2023 - WGS84" = list(
        type = "xyz",
        url = "https://tiles.maps.eox.at/wmts/1.0.0/s2cloudless-2023/default/WGS84/{z}/{y}/{x}.jpg",
        attribution = "Sentinel-2 cloudless by EOX",
        maxNativeZoom = 13
      ),

      "NASA GIBS VIIRS luces nocturnas 2012" = list(
        type = "wms",
        url = "https://gibs.earthdata.nasa.gov/wms/epsg4326/best/wms.cgi",
        layers = "VIIRS_CityLights_2012",
        attribution = "NASA GIBS",
        format = "image/jpeg",
        transparent = FALSE,
        version = "1.1.1",
        maxNativeZoom = 8
      ),

      "OSM WMS - terrestris calles/rutas" = list(
        type = "wms",
        url = "https://ows.terrestris.de/osm/service?",
        layers = "OSM-WMS",
        attribution = "OpenStreetMap, Natural Earth, GEBCO, terrestris",
        format = "image/png",
        transparent = FALSE,
        version = "1.1.1",
        maxNativeZoom = 19
      )
    )

    cache_vectorial <- new.env(parent = emptyenv())
    cache_paises_escuela <- new.env(parent = emptyenv())

    sf_vacio <- function(crs = 4326) {
      st_sf(
        geometry = st_sfc(crs = crs)
      )
    }

    limpiar_sf <- function(x) {
      if (is.null(x) || nrow(x) == 0) {
        return(sf_vacio())
      }

      x <- st_transform(x, 4326)
      x <- st_make_valid(x)
      x <- st_zm(x, drop = TRUE, what = "ZM")

      x
    }

    obtener_paises_escuela <- function() {
      if (exists("paises_escuela", envir = cache_paises_escuela, inherits = FALSE)) {
        return(get("paises_escuela", envir = cache_paises_escuela))
      }

      paises <- tryCatch(
        {
          ne_countries(
            scale = 110,
            returnclass = "sf"
          )
        },
        error = function(e) {
          sf_vacio()
        }
      )

      paises <- limpiar_sf(paises)

      assign("paises_escuela", paises, envir = cache_paises_escuela)

      paises
    }

    obtener_limites_internacionales <- function() {
      nombre_cache <- "limites_internacionales"

      if (exists(nombre_cache, envir = cache_vectorial, inherits = FALSE)) {
        return(get(nombre_cache, envir = cache_vectorial))
      }

      capa <- tryCatch(
        {
          ne_download(
            scale = ESCALA_CAPAS_VECTORIALES,
            type = "admin_0_boundary_lines_land",
            category = "cultural",
            returnclass = "sf"
          )
        },
        error = function(e) {
          sf_vacio()
        }
      )

      capa <- limpiar_sf(capa)

      assign(nombre_cache, capa, envir = cache_vectorial)

      capa
    }

    obtener_bordes_costeros <- function() {
      nombre_cache <- "bordes_costeros"

      if (exists(nombre_cache, envir = cache_vectorial, inherits = FALSE)) {
        return(get(nombre_cache, envir = cache_vectorial))
      }

      capa <- tryCatch(
        {
          ne_download(
            scale = ESCALA_CAPAS_VECTORIALES,
            type = "coastline",
            category = "physical",
            returnclass = "sf"
          )
        },
        error = function(e) {
          sf_vacio()
        }
      )

      capa <- limpiar_sf(capa)

      assign(nombre_cache, capa, envir = cache_vectorial)

      capa
    }

    obtener_limites_subnacionales <- function() {
      nombre_cache <- "limites_subnacionales"

      if (exists(nombre_cache, envir = cache_vectorial, inherits = FALSE)) {
        return(get(nombre_cache, envir = cache_vectorial))
      }

      capa <- tryCatch(
        {
          ne_download(
            scale = ESCALA_CAPAS_VECTORIALES,
            type = "admin_1_states_provinces_lines",
            category = "cultural",
            returnclass = "sf"
          )
        },
        error = function(e) {
          sf_vacio()
        }
      )

      capa <- limpiar_sf(capa)

      assign(nombre_cache, capa, envir = cache_vectorial)

      capa
    }

    agregar_panes <- function(mapa) {
      mapa |>
        addMapPane(panes$background, zIndex = 100) |>
        addMapPane(panes$base, zIndex = 200) |>
        addMapPane(panes$raster, zIndex = 300) |>
        addMapPane(panes$mask, zIndex = 350) |>
        addMapPane(panes$boundary, zIndex = 450) |>
        addMapPane(panes$vector, zIndex = 500) |>
        addMapPane(panes$marker, zIndex = 600) |>
        addMapPane(panes$label, zIndex = 650)
    }

    agregar_mapa_escuela <- function(mapa, mapa_base) {
      paises <- obtener_paises_escuela()

      mapa <- mapa |>
        addRectangles(
          lng1 = -180,
          lat1 = -90,
          lng2 = 180,
          lat2 = 90,
          fillColor = mapa_base$ocean,
          fillOpacity = 1,
          color = mapa_base$ocean,
          weight = 0,
          group = "mapa_base",
          options = pathOptions(pane = panes$base)
        )

      if (nrow(paises) > 0) {
        mapa <- mapa |>
          addPolygons(
            data = paises,
            fillColor = mapa_base$land,
            fillOpacity = 1,
            color = mapa_base$country_border,
            weight = 0.5,
            opacity = 0.9,
            group = "mapa_base",
            options = pathOptions(pane = panes$base)
          )
      }

      mapa
    }

    agregar_mapa_base <- function(mapa, mapa_base, no_wrap) {
      if (identical(mapa_base$type, "xyz")) {
        mapa <- mapa |>
          addTiles(
            urlTemplate = mapa_base$url,
            attribution = "",
            options = tileOptions(
              minZoom = ZOOM_MINIMO,
              maxZoom = ZOOM_MAXIMO,
              maxNativeZoom = mapa_base$maxNativeZoom,
              noWrap = no_wrap,
              crossOrigin = TRUE,
              pane = panes$base
            ),
            group = "mapa_base"
          )

      } else if (identical(mapa_base$type, "wms")) {
        wms_options <- list(
          format = mapa_base$format,
          transparent = mapa_base$transparent,
          version = mapa_base$version,
          minZoom = ZOOM_MINIMO,
          maxZoom = ZOOM_MAXIMO,
          noWrap = no_wrap,
          pane = panes$base
        )

        mapa <- mapa |>
          addWMSTiles(
            baseUrl = mapa_base$url,
            layers = mapa_base$layers,
            attribution = "",
            options = do.call(WMSTileOptions, wms_options),
            group = "mapa_base"
          )

      } else if (identical(mapa_base$type, "school")) {
        mapa <- agregar_mapa_escuela(
          mapa = mapa,
          mapa_base = mapa_base
        )
      }

      mapa
    }

    agregar_lineas_vectoriales <- function(
    mapa,
    mostrar_limites_internacionales,
    mostrar_bordes_costeros,
    mostrar_limites_subnacionales,
    color,
    grosor
    ) {
      if (isTRUE(mostrar_limites_internacionales)) {
        capa <- obtener_limites_internacionales()

        if (nrow(capa) > 0) {
          mapa <- mapa |>
            addPolylines(
              data = capa,
              color = color,
              weight = grosor,
              opacity = 0.9,
              group = "limites_internacionales",
              options = pathOptions(pane = panes$boundary)
            )
        }
      }

      if (isTRUE(mostrar_bordes_costeros)) {
        capa <- obtener_bordes_costeros()

        if (nrow(capa) > 0) {
          mapa <- mapa |>
            addPolylines(
              data = capa,
              color = color,
              weight = grosor,
              opacity = 0.9,
              group = "bordes_costeros",
              options = pathOptions(pane = panes$boundary)
            )
        }
      }

      if (isTRUE(mostrar_limites_subnacionales)) {
        capa <- obtener_limites_subnacionales()

        if (nrow(capa) > 0) {
          mapa <- mapa |>
            addPolylines(
              data = capa,
              color = color,
              weight = grosor,
              opacity = 0.9,
              group = "limites_subnacionales",
              options = pathOptions(pane = panes$boundary)
            )
        }
      }

      mapa
    }

    vista_actual <- reactiveValues(
      lng = LNG_INICIAL,
      lat = LAT_INICIAL,
      zoom = ZOOM_INICIAL
    )

    map_version <- reactiveVal(0)

    observeEvent(input$map_center, {
      vista_actual$lng <- input$map_center$lng
      vista_actual$lat <- input$map_center$lat
    }, ignoreInit = TRUE)

    observeEvent(input$map_zoom, {
      vista_actual$zoom <- input$map_zoom
    }, ignoreInit = TRUE)

    observeEvent(input$color_fondo_mapa, {
      session$sendCustomMessage(
        type = session$ns("setMapBgColor"),
        message = input$color_fondo_mapa
      )
    }, ignoreInit = FALSE)

    mapa_base_actual <- reactive({
      req(input$crs_tipo)

      if (input$crs_tipo == "mercator") {
        mapa_nombre <- input$mapa_mercator

        if (is.null(mapa_nombre) || !mapa_nombre %in% names(mercator_maps)) {
          mapa_nombre <- names(mercator_maps)[1]
        }

        return(mapa_nombre)
      }

      if (input$crs_tipo == "wgs84") {
        mapa_nombre <- input$mapa_wgs84

        if (is.null(mapa_nombre) || !mapa_nombre %in% names(wgs84_maps)) {
          mapa_nombre <- names(wgs84_maps)[1]
        }

        return(mapa_nombre)
      }
    })

    actualizar_capas_lineales <- function() {
      req(input$color_lineas)
      req(input$grosor_lineas)

      proxy <- leafletProxy("map", session = session) |>
        clearGroup("limites_internacionales") |>
        clearGroup("bordes_costeros") |>
        clearGroup("limites_subnacionales")

      proxy <- agregar_lineas_vectoriales(
        mapa = proxy,
        mostrar_limites_internacionales = isTRUE(input$mostrar_limites_internacionales),
        mostrar_bordes_costeros = isTRUE(input$mostrar_bordes_costeros),
        mostrar_limites_subnacionales = isTRUE(input$mostrar_limites_subnacionales),
        color = input$color_lineas,
        grosor = input$grosor_lineas
      )

      invisible(proxy)
    }

    output$map <- renderLeaflet({
      req(input$crs_tipo)
      req(input$mapa_continuo)

      mapa_es_continuo <- input$mapa_continuo == "si"

      no_wrap <- !mapa_es_continuo
      world_copy_jump <- mapa_es_continuo

      lng_actual <- isolate(vista_actual$lng)
      lat_actual <- isolate(vista_actual$lat)
      zoom_actual <- isolate(vista_actual$zoom)

      if (input$crs_tipo == "mercator") {
        mapa_nombre <- isolate(input$mapa_mercator)

        if (is.null(mapa_nombre) || !mapa_nombre %in% names(mercator_maps)) {
          mapa_nombre <- names(mercator_maps)[1]
        }

        mapa_base <- mercator_maps[[mapa_nombre]]

        max_bounds_actual <- if (!mapa_es_continuo) {
          list(
            list(-85, -180),
            list(85, 180)
          )
        } else {
          NULL
        }

        max_bounds_viscosity_actual <- if (!mapa_es_continuo) {
          1.0
        } else {
          0.0
        }

        mapa <- leaflet(
          options = leafletOptions(
            crs = leafletCRS(crsClass = "L.CRS.EPSG3857"),
            zoomControl = TRUE,
            worldCopyJump = world_copy_jump,
            zoomSnap = ZOOM_SNAP,
            zoomDelta = ZOOM_DELTA,
            wheelPxPerZoomLevel = WHEEL_PX_PER_ZOOM_LEVEL,
            minZoom = ZOOM_MINIMO,
            maxZoom = ZOOM_MAXIMO,
            maxBounds = max_bounds_actual,
            maxBoundsViscosity = max_bounds_viscosity_actual
          )
        )

        mapa <- agregar_panes(mapa)

        mapa <- agregar_mapa_base(
          mapa = mapa,
          mapa_base = mapa_base,
          no_wrap = no_wrap
        )

      } else {
        mapa_nombre <- isolate(input$mapa_wgs84)

        if (is.null(mapa_nombre) || !mapa_nombre %in% names(wgs84_maps)) {
          mapa_nombre <- names(wgs84_maps)[1]
        }

        mapa_base <- wgs84_maps[[mapa_nombre]]

        max_bounds_actual <- if (!mapa_es_continuo) {
          list(
            list(-90, -180),
            list(90, 180)
          )
        } else {
          NULL
        }

        max_bounds_viscosity_actual <- if (!mapa_es_continuo) {
          1.0
        } else {
          0.0
        }

        mapa <- leaflet(
          options = leafletOptions(
            crs = leafletCRS(crsClass = "L.CRS.EPSG4326"),
            zoomControl = TRUE,
            worldCopyJump = world_copy_jump,
            zoomSnap = ZOOM_SNAP,
            zoomDelta = ZOOM_DELTA,
            wheelPxPerZoomLevel = WHEEL_PX_PER_ZOOM_LEVEL,
            minZoom = ZOOM_MINIMO,
            maxZoom = ZOOM_MAXIMO,
            maxBounds = max_bounds_actual,
            maxBoundsViscosity = max_bounds_viscosity_actual
          )
        )

        mapa <- agregar_panes(mapa)

        mapa <- agregar_mapa_base(
          mapa = mapa,
          mapa_base = mapa_base,
          no_wrap = no_wrap
        )
      }

      mapa <- agregar_lineas_vectoriales(
        mapa = mapa,
        mostrar_limites_internacionales = isTRUE(isolate(input$mostrar_limites_internacionales)),
        mostrar_bordes_costeros = isTRUE(isolate(input$mostrar_bordes_costeros)),
        mostrar_limites_subnacionales = isTRUE(isolate(input$mostrar_limites_subnacionales)),
        color = isolate(input$color_lineas),
        grosor = isolate(input$grosor_lineas)
      )

      mapa_final <- mapa |>
        setView(
          lng = lng_actual,
          lat = lat_actual,
          zoom = zoom_actual
        )

      session$onFlushed(
        function() {
          map_version(isolate(map_version()) + 1)
        },
        once = TRUE
      )

      mapa_final
    })

    observeEvent(input$mapa_mercator, {
      if (!identical(input$crs_tipo, "mercator")) {
        return()
      }

      mapa_nombre <- input$mapa_mercator

      if (is.null(mapa_nombre) || !mapa_nombre %in% names(mercator_maps)) {
        return()
      }

      mapa_base <- mercator_maps[[mapa_nombre]]
      mapa_es_continuo <- input$mapa_continuo == "si"
      no_wrap <- !mapa_es_continuo

      proxy <- leafletProxy("map", session = session) |>
        clearGroup("mapa_base")

      agregar_mapa_base(
        mapa = proxy,
        mapa_base = mapa_base,
        no_wrap = no_wrap
      )

      actualizar_capas_lineales()
    }, ignoreInit = TRUE)

    observeEvent(input$mapa_wgs84, {
      if (!identical(input$crs_tipo, "wgs84")) {
        return()
      }

      mapa_nombre <- input$mapa_wgs84

      if (is.null(mapa_nombre) || !mapa_nombre %in% names(wgs84_maps)) {
        return()
      }

      mapa_base <- wgs84_maps[[mapa_nombre]]
      mapa_es_continuo <- input$mapa_continuo == "si"
      no_wrap <- !mapa_es_continuo

      proxy <- leafletProxy("map", session = session) |>
        clearGroup("mapa_base")

      agregar_mapa_base(
        mapa = proxy,
        mapa_base = mapa_base,
        no_wrap = no_wrap
      )

      actualizar_capas_lineales()
    }, ignoreInit = TRUE)

    observeEvent(
      list(
        input$mostrar_limites_internacionales,
        input$mostrar_bordes_costeros,
        input$mostrar_limites_subnacionales,
        input$color_lineas,
        input$grosor_lineas
      ),
      {
        actualizar_capas_lineales()
      },
      ignoreInit = TRUE
    )

    output$info_mapa <- renderUI({
      req(input$crs_tipo)
      req(input$mapa_continuo)

      nombre_proyeccion <- if (input$crs_tipo == "mercator") {
        "Mercator / EPSG:3857"
      } else {
        "WGS84 / EPSG:4326"
      }

      nombre_mapa_base <- mapa_base_actual()

      mapa_continuo_txt <- if (input$mapa_continuo == "si") {
        "Yes"
      } else {
        "No"
      }

      tagList(
        div(
          class = "info-row",
          span(class = "info-label", "Projection: "),
          span(nombre_proyeccion)
        ),

        div(
          class = "info-row",
          span(class = "info-label", "Map de fondo: "),
          span(nombre_mapa_base)
        ),

        div(
          class = "info-row",
          span(class = "info-label", "Zoom: "),
          span(round(vista_actual$zoom, 2))
        ),

        div(
          class = "info-row",
          span(class = "info-label", "Center longitude: "),
          span(round(vista_actual$lng, 6))
        ),

        div(
          class = "info-row",
          span(class = "info-label", "Center latitude: "),
          span(round(vista_actual$lat, 6))
        ),

        div(
          class = "info-row",
          span(class = "info-label", "Map continuo: "),
          span(mapa_continuo_txt)
        )
      )
    })

    outputOptions(output, "info_mapa", suspendWhenHidden = FALSE)

    list(
      proxy = function() {
        leafletProxy("map", session = session)
      },
      output_id = session$ns("map"),
      png_overlay_handler = session$ns("setPngOverlay"),
      crs = reactive(input$crs_tipo),
      center = reactive({
        list(
          lng = vista_actual$lng,
          lat = vista_actual$lat
        )
      }),
      zoom = reactive(vista_actual$zoom),
      version = reactive(map_version()),
      panes = panes
    )
  })
}

# ============================================================
# MULTI PNG OVERLAY UI MODULE
# ============================================================

pngOverlayUI <- function(id) {
  ns <- NS(id)

  tagList(
    uiOutput(ns("layer_checkboxes"))
  )
}

# ============================================================
# MULTI PNG OVERLAY SERVER MODULE
# ============================================================

pngOverlayServer <- function(
    id,
    map,
    layers,
    default_resource_prefix = PNG_RESOURCE_PREFIX
) {
  moduleServer(id, function(input, output, session) {

    previous_groups <- reactiveVal(character())

    resolve_value <- function(x) {
      if (is.function(x)) {
        return(x())
      }

      x
    }

    checkbox_id <- function(layer_id) {
      paste0("mostrar_", layer_id)
    }

    sanitize_layer_id <- function(x) {
      gsub("[^A-Za-z0-9_]", "_", x)
    }

    get_layer_id <- function(layer) {
      sanitize_layer_id(layer$id)
    }

    get_layer_label <- function(layer) {
      layer$label %||% layer$id
    }

    get_layer_group <- function(layer) {
      layer$group %||% paste0("png_", get_layer_id(layer))
    }

    get_layer_layer_id <- function(layer) {
      layer$layer_id %||% paste0("png_", get_layer_id(layer), "_current")
    }

    get_layer_pane <- function(layer) {
      pane_key <- layer$pane %||% "raster"

      if (pane_key %in% names(map$panes)) {
        return(map$panes[[pane_key]])
      }

      pane_key
    }

    get_layer_visible_default <- function(layer) {
      layer$visible %||% TRUE
    }

    get_layer_current_path <- function(layer) {
      crs_actual <- map$crs()

      if (identical(crs_actual, "wgs84")) {
        return(resolve_value(layer$wgs84_path))
      }

      if (identical(crs_actual, "mercator")) {
        return(resolve_value(layer$mercator_path))
      }

      NULL
    }

    get_layer_current_bounds <- function(layer) {
      crs_actual <- map$crs()

      if (identical(crs_actual, "wgs84")) {
        return(
          layer$wgs84_bounds %||%
            list(
              c(-90, -180),
              c(90, 180)
            )
        )
      }

      if (identical(crs_actual, "mercator")) {
        return(
          layer$mercator_bounds %||%
            list(
              c(-85.05112878, -180),
              c(85.05112878, 180)
            )
        )
      }

      NULL
    }

    shift_bounds_longitude <- function(bounds, delta_lon) {
      if (is.null(bounds) || length(bounds) != 2) {
        return(bounds)
      }

      list(
        c(bounds[[1]][1], bounds[[1]][2] + delta_lon),
        c(bounds[[2]][1], bounds[[2]][2] + delta_lon)
      )
    }

    get_layer_continuous <- function(layer) {
      isTRUE(resolve_value(layer$continuous))
    }

    get_layer_current_bounds_list <- function(layer) {
      bounds <- get_layer_current_bounds(layer)

      if (is.null(bounds)) {
        return(NULL)
      }

      if (!get_layer_continuous(layer)) {
        return(list(bounds))
      }

      list(
        shift_bounds_longitude(bounds, -360),
        bounds,
        shift_bounds_longitude(bounds, 360)
      )
    }

    path_to_resource_url_local <- function(path, resource_prefix) {
      path_to_resource_url(path)
    }

    is_layer_visible <- function(layer) {
      id <- get_layer_id(layer)
      current_value <- input[[checkbox_id(id)]]

      if (is.null(current_value)) {
        return(isTRUE(get_layer_visible_default(layer)))
      }

      isTRUE(current_value)
    }

    send_clear_layer <- function(group, layer_id = group) {
      session$sendCustomMessage(
        type = map$png_overlay_handler,
        message = list(
          map_id = map$output_id,
          group = group,
          layer_id = layer_id,
          clear_only = TRUE
        )
      )

      invisible(NULL)
    }

    send_layer <- function(layer) {
      group <- get_layer_group(layer)
      layer_id_value <- get_layer_layer_id(layer)

      if (!is_layer_visible(layer)) {
        send_clear_layer(
          group = group,
          layer_id = layer_id_value
        )

        return(invisible(NULL))
      }

      png_path <- get_layer_current_path(layer)
      bounds_list <- get_layer_current_bounds_list(layer)

      if (
        is.null(png_path) ||
        !file.exists(png_path) ||
        is.null(bounds_list) ||
        length(bounds_list) == 0
      ) {
        send_clear_layer(
          group = group,
          layer_id = layer_id_value
        )

        return(invisible(NULL))
      }

      resource_prefix <- layer$resource_prefix %||% default_resource_prefix

      png_url <- path_to_resource_url_local(
        path = png_path,
        resource_prefix = resource_prefix
      )

      session$sendCustomMessage(
        type = map$png_overlay_handler,
        message = list(
          map_id = map$output_id,
          url = png_url,
          bounds = bounds_list[[1]],
          bounds_list = bounds_list,
          pane = get_layer_pane(layer),
          group = group,
          layer_id = layer_id_value,
          clear_only = FALSE
        )
      )

      invisible(NULL)
    }

    output$layer_checkboxes <- renderUI({
      layer_list <- layers()

      if (is.null(layer_list) || length(layer_list) == 0) {
        return(
          div(
            style = "font-size:12px; color:#777; margin-top:8px;",
            "No layers available."
          )
        )
      }

      tagList(
        lapply(layer_list, function(layer) {
          id <- get_layer_id(layer)
          current_value <- input[[checkbox_id(id)]]

          if (is.null(current_value)) {
            current_value <- isTRUE(get_layer_visible_default(layer))
          }

          checkboxInput(
            inputId = session$ns(checkbox_id(id)),
            label = paste0("Show ", get_layer_label(layer)),
            value = current_value
          )
        })
      )
    })

    observe({
      layer_list <- layers()
      map$version()

      if (is.null(layer_list)) {
        layer_list <- list()
      }

      current_groups <- unlist(
        lapply(
          layer_list,
          function(layer) {
            id <- get_layer_id(layer)
            input[[checkbox_id(id)]]
            get_layer_group(layer)
          }
        ),
        use.names = FALSE
      )

      old_groups <- previous_groups()
      removed_groups <- setdiff(old_groups, current_groups)

      invisible(
        lapply(
          removed_groups,
          function(group) {
            send_clear_layer(group = group)
          }
        )
      )

      previous_groups(unique(current_groups))

      invisible(
        lapply(
          layer_list,
          function(layer) {
            send_layer(layer)
          }
        )
      )
    })
  })
}

# ============================================================
# COMPLETE APP UI
# ============================================================

ui <- bootstrapPage(
  tags$style(HTML("
    html, body {
      margin: 0;
      padding: 0;
      width: 100%;
      height: 100%;
      overflow: hidden;
    }

    .map-floating-layer {
      position: absolute;
      left: 0;
      top: 0;
      width: 100%;
      height: 100%;
      z-index: 7600;
      pointer-events: none;
    }

    .map-floating-panel {
      position: absolute;
      background: rgba(255, 255, 255, 0.97);
      border-radius: 10px;
      box-shadow: 0 2px 12px rgba(0, 0, 0, 0.30);
      padding: 0;
      font-size: 13px;
      pointer-events: auto;
      resize: both;
      overflow: auto;
      min-width: 260px;
      min-height: 180px;
      max-width: calc(100% - 32px);
      max-height: calc(100% - 32px);
      display: flex;
      flex-direction: column;
    }

    .map-floating-panel-title {
      font-weight: bold;
      border-bottom: 1px solid #ddd;
      padding: 8px 10px;
      background: rgba(248, 248, 248, 0.98);
      border-radius: 10px 10px 0 0;
      cursor: move;
      user-select: none;
      flex: 0 0 auto;
      display: flex;
      align-items: center;
      justify-content: space-between;
      gap: 10px;
    }

    .map-floating-panel-title-text {
      overflow: hidden;
      text-overflow: ellipsis;
      white-space: nowrap;
    }

    .map-floating-panel-close {
      border: none;
      background: #eeeeee;
      width: 26px;
      height: 26px;
      border-radius: 50%;
      cursor: pointer;
      font-size: 18px;
      line-height: 22px;
      flex: 0 0 auto;
    }

    .map-floating-panel-close:hover {
      background: #dddddd;
    }

    .sheet-section {
      margin-bottom: 18px;
      padding-bottom: 14px;
      border-bottom: 1px solid #dddddd;
    }

    .sheet-section-title {
      font-weight: bold;
      font-size: 15px;
      margin-bottom: 8px;
    }

    .map-floating-panel-content {
      padding: 10px;
      overflow: auto;
      flex: 1 1 auto;
      min-height: 0;
    }

    .plot-frame {
      width: 100%;
      height: 100%;
      min-height: 220px;
      border: none;
      background: white;
    }

    .plot-image {
      width: 100%;
      height: auto;
      display: block;
      background: white;
    }

    .stable-plot-host {
      position: relative;
      width: 100%;
      min-height: 220px;
      background: white;
      overflow: hidden;
    }

    .stable-plot-host .plot-frame,
    .stable-plot-host .plot-image {
      transition: opacity 0.12s ease-in-out;
    }

    .stable-plot-old-layer {
      position: absolute !important;
      left: 0;
      top: 0;
      width: 100% !important;
      height: 100% !important;
      z-index: 1;
      pointer-events: none;
      background: white;
    }

    .stable-plot-new-layer {
      position: relative;
      z-index: 2;
    }


    .stable-plot-js-host {
      position: relative;
      width: 100%;
      height: 100%;
      min-height: 260px;
      background: white;
      overflow: hidden;
    }

    .stable-plot-js-host .stable-plot-layer {
      position: absolute;
      inset: 0;
      width: 100%;
      height: 100%;
      background: white;
      transition: opacity 0.12s ease-in-out;
    }

    .stable-plot-js-host .stable-plot-layer iframe,
    .stable-plot-js-host .stable-plot-layer img {
      width: 100%;
      height: 100%;
      border: none;
      display: block;
      background: white;
      object-fit: contain;
    }

    .stable-plot-js-host .stable-plot-empty {
      position: absolute;
      inset: 0;
      display: flex;
      align-items: center;
      justify-content: center;
      color: #777;
      font-size: 12px;
      padding: 12px;
      text-align: center;
      background: white;
    }


    .sheet-section .stable-plot-js-host {
      height: 300px;
      min-height: 300px;
    }

    .map-bottom-zocalo {
      position: absolute;
      left: 50%;
      bottom: 18px;
      transform: translateX(-50%);
      z-index: 7700;
      min-width: 420px;
      max-width: calc(100% - 80px);
      background: rgba(20, 20, 20, 0.78);
      color: white;
      border-radius: 999px;
      padding: 10px 18px;
      font-size: 14px;
      text-align: center;
      box-shadow: 0 2px 12px rgba(0, 0, 0, 0.35);
      pointer-events: none;
    }

    .info-table {
      width: 100%;
      border-collapse: collapse;
      font-size: 12px;
      background: white;
    }

    .info-table th,
    .info-table td {
      border: 1px solid #dddddd;
      padding: 4px 6px;
      vertical-align: top;
    }

    .info-table th {
      background: #f2f2f2;
      font-weight: bold;
    }

    .fast-example-open-button {
      width: 100%;
      background: #111111;
      color: #ffffff;
      border: none;
      border-radius: 8px;
      padding: 10px 14px;
      font-weight: bold;
      letter-spacing: 0.04em;
    }

    .fast-example-open-button:hover {
      background: #222222;
      color: #ffffff;
    }

    .fast-example-backdrop {
      position: absolute;
      inset: 0;
      z-index: 9000;
      background: rgba(0, 0, 0, 0.82);
      pointer-events: auto;
      display: flex;
      align-items: center;
      justify-content: center;
      padding: 24px;
    }

    .fast-example-console-panel {
      width: min(980px, calc(100% - 40px));
      height: min(680px, calc(100% - 40px));
      background: #050505;
      color: #ffffff;
      border: 1px solid #333333;
      border-radius: 14px;
      box-shadow: 0 8px 32px rgba(0, 0, 0, 0.65);
      display: flex;
      flex-direction: column;
      overflow: hidden;
    }

    .time-selection-console-panel {
      width: min(1500px, calc(100% - 24px));
      height: min(840px, calc(100% - 24px));
    }

    .time-selection-body {
      min-height: 0;
    }

    .time-selection-two-column {
      flex: 1 1 auto;
      min-height: 0;
      display: grid;
      grid-template-columns: minmax(560px, 1.05fr) minmax(620px, 1.35fr);
      gap: 20px;
      align-items: stretch;
    }

    .time-selection-left-column {
      min-height: 0;
      overflow-y: auto;
      overflow-x: hidden;
      padding-right: 10px;
      min-width: 0;
    }

    .time-selection-left-column .form-group,
    .time-selection-left-column .shiny-input-container {
      max-width: 100% !important;
      min-width: 0 !important;
    }

    .time-selection-left-column select,
    .time-selection-left-column input {
      max-width: 100% !important;
      min-width: 0 !important;
    }

    .time-selection-right-column {
      min-height: 0;
      display: flex;
      flex-direction: column;
      gap: 12px;
    }

    .time-selection-actions-row {
      flex: 0 0 auto;
      align-items: stretch;
    }

    .time-selection-actions-row .fast-example-action,
    .time-selection-actions-row .fast-example-local-action,
    .time-selection-actions-row .fast-example-reset-action {
      flex: 1 1 220px;
      white-space: normal;
      min-height: 44px;
    }

    .time-selection-right-column .fast-example-console {
      flex: 1 1 auto;
      min-height: 360px;
    }

    @media (max-width: 1250px) {
      .time-selection-console-panel {
        width: min(1060px, calc(100% - 24px));
      }

      .time-selection-two-column {
        grid-template-columns: 1fr;
      }

      .time-selection-left-column {
        overflow-y: visible;
        padding-right: 0;
      }

      .time-selection-right-column .fast-example-console {
        min-height: 300px;
      }
    }

    .fast-example-header {
      flex: 0 0 auto;
      display: flex;
      align-items: center;
      justify-content: space-between;
      gap: 12px;
      padding: 12px 14px;
      border-bottom: 1px solid #222222;
      background: #0d0d0d;
    }

    .fast-example-title {
      font-weight: bold;
      letter-spacing: 0.04em;
    }

    .fast-example-close {
      background: #222222;
      color: #ffffff;
      border: none;
      width: 32px;
      height: 32px;
      border-radius: 50%;
      font-size: 18px;
      line-height: 28px;
    }

    .fast-example-body {
      flex: 1 1 auto;
      display: flex;
      flex-direction: column;
      gap: 12px;
      padding: 14px;
      min-height: 0;
    }

    .fast-example-actions-row {
      display: flex;
      flex-wrap: wrap;
      gap: 10px;
      align-items: center;
    }

    .fast-example-time-box {
      background: rgba(0, 0, 0, 0.45);
      border: 1px solid rgba(120, 200, 255, 0.28);
      border-radius: 10px;
      padding: 10px 12px;
      color: #e8f7ff;
      font-size: 13px;
      line-height: 1.45;
    }

    .fast-example-time-row {
      display: flex;
      flex-wrap: wrap;
      gap: 6px;
      align-items: baseline;
    }

    .fast-example-time-label {
      font-weight: bold;
      color: #ffffff;
    }

    .fast-example-time-value {
      font-family: Consolas, Monaco, 'Courier New', monospace;
      color: #b8f7c1;
    }

    .fast-example-action {
      flex: 0 0 auto;
      align-self: flex-start;
      background: #0d6efd;
      color: #ffffff;
      border: none;
      border-radius: 8px;
      padding: 10px 16px;
      font-weight: bold;
    }

    .fast-example-local-action {
      flex: 0 0 auto;
      align-self: flex-start;
      background: #6f42c1;
      color: #ffffff;
      border: none;
      border-radius: 8px;
      padding: 10px 16px;
      font-weight: bold;
    }

    .fast-example-reset-action {
      flex: 0 0 auto;
      align-self: flex-start;
      display: none;
      background: #f59f00;
      color: #111111;
      border: none;
      border-radius: 8px;
      padding: 10px 16px;
      font-weight: bold;
    }

    .fast-example-reset-action:hover {
      background: #ffb326;
      color: #111111;
    }

    .fast-example-reset-action.visible {
      display: inline-block;
    }

    .fast-example-action:disabled,
    .fast-example-local-action:disabled,
    .fast-example-reset-action:disabled {
      opacity: 0.75;
      cursor: not-allowed;
    }

    .fast-example-local-action:hover {
      background: #5a32a3;
      color: #ffffff;
    }

    .fast-example-action:hover {
      background: #0b5ed7;
      color: #ffffff;
    }

    .fast-example-action.running,
    .fast-example-action.done,
    .fast-example-local-action.running,
    .fast-example-local-action.done {
      background: #198754 !important;
      color: #ffffff !important;
    }



    .time-selection-controls.locked {
      opacity: 0.55;
      pointer-events: none;
      user-select: none;
    }

    .time-selection-lock-row {
      display: flex;
      align-items: center;
      gap: 12px;
      flex-wrap: wrap;
      margin: 8px 0 4px 0;
    }

    .time-selection-lock-toggle {
      border: none;
      border-radius: 999px;
      padding: 10px 16px;
      font-weight: bold;
      color: #ffffff;
      min-width: 190px;
      text-align: center;
    }

    .time-selection-lock-toggle.unlocked {
      background: #0d6efd;
    }

    .time-selection-lock-toggle.locked {
      background: #198754;
    }

    .time-selection-lock-help {
      flex: 1 1 360px;
      color: #d8f3ff;
      font-size: 13px;
      line-height: 1.35;
      background: rgba(255, 255, 255, 0.05);
      border: 1px solid rgba(80, 190, 255, 0.25);
      border-radius: 10px;
      padding: 10px 12px;
    }

    .time-selection-action-disabled {
      background: #6c757d !important;
      color: #ffffff !important;
      cursor: not-allowed !important;
      opacity: 0.75 !important;
    }

    .time-selection-action-ready {
      background: #0d6efd !important;
      color: #ffffff !important;
    }

    .time-selection-action-done {
      background: #198754 !important;
      color: #ffffff !important;
      cursor: not-allowed !important;
    }

    .time-selection-run-status {
      flex: 0 0 auto;
      display: flex;
      align-items: center;
      gap: 10px;
      min-height: 42px;
      border-radius: 10px;
      padding: 9px 12px;
      font-size: 13px;
      line-height: 1.3;
      border: 1px solid rgba(120, 200, 255, 0.22);
      background: rgba(255, 255, 255, 0.05);
      color: #d8f3ff;
    }

    .time-selection-run-status.running {
      border-color: rgba(13, 110, 253, 0.65);
      background: rgba(13, 110, 253, 0.12);
      color: #ffffff;
    }

    .time-selection-run-status.done {
      border-color: rgba(25, 135, 84, 0.8);
      background: rgba(25, 135, 84, 0.16);
      color: #dfffea;
      font-weight: bold;
    }

    .time-selection-spinner {
      width: 18px;
      height: 18px;
      border-radius: 50%;
      border: 3px solid rgba(255, 255, 255, 0.28);
      border-top-color: #ffffff;
      animation: timeSelectionSpin 0.85s linear infinite;
      flex: 0 0 auto;
    }

    .time-selection-done-check {
      width: 22px;
      height: 22px;
      border-radius: 50%;
      display: inline-flex;
      align-items: center;
      justify-content: center;
      background: #198754;
      color: #ffffff;
      font-weight: bold;
      font-size: 15px;
      flex: 0 0 auto;
    }

    @keyframes timeSelectionSpin {
      from { transform: rotate(0deg); }
      to { transform: rotate(360deg); }
    }

    .fast-example-description {
      background: rgba(255, 255, 255, 0.05);
      border: 1px solid rgba(80, 190, 255, 0.25);
      border-radius: 10px;
      padding: 10px 12px;
      margin-bottom: 12px;
      color: #d8f3ff;
      font-size: 13px;
      line-height: 1.35;
    }

    .fast-example-description p {
      margin: 6px 0 0 0;
    }

    .fast-example-body .form-group {
      color: #e8f7ff;
      margin-bottom: 12px;
    }

    .fast-example-body label {
      color: #e8f7ff;
    }

    .fast-example-console {
      flex: 1 1 auto;
      min-height: 0;
      overflow: auto;
      background: #000000;
      color: #f3f3f3;
      border: 1px solid #222222;
      border-radius: 8px;
      padding: 12px;
      font-family: Consolas, Monaco, 'Courier New', monospace;
      font-size: 13px;
      line-height: 1.45;
      white-space: pre-wrap;
    }


    .fast-example-console pre {
      background: transparent !important;
      color: #f3f3f3 !important;
      border: none !important;
      box-shadow: none !important;
      margin: 0 !important;
      padding: 0 !important;
      white-space: pre-wrap !important;
      font-family: Consolas, Monaco, 'Courier New', monospace !important;
      font-size: 13px !important;
      line-height: 1.45 !important;
    }


    .fast-example-console .recalculating,
    .fast-example-console .shiny-bound-output.recalculating,
    .fast-example-console pre.recalculating {
      opacity: 1 !important;
    }



    .fast-example-backdrop .recalculating,
    .fast-example-backdrop .shiny-bound-output.recalculating,
    .fast-example-backdrop .shiny-output-error,
    .fast-example-backdrop .shiny-output-error:before {
      opacity: 1 !important;
      color: inherit !important;
    }

    .fast-example-console-pre {
      background: transparent !important;
      color: #f3f3f3 !important;
      border: none !important;
      box-shadow: none !important;
      margin: 0 !important;
      padding: 0 !important;
      white-space: pre-wrap !important;
      font-family: Consolas, Monaco, 'Courier New', monospace !important;
      font-size: 13px !important;
      line-height: 1.45 !important;
    }
  ")),

  tags$script(HTML("
    (function() {
      function getConsoleBox() {
        return document.getElementById('fast_example_console_scroll');
      }

      function getConsolePre() {
        return document.getElementById('fast_example_console_text');
      }

      function normalizeLines(lines) {
        if (lines === null || lines === undefined) {
          return [];
        }

        if (Array.isArray(lines)) {
          return lines.map(function(x) { return String(x); });
        }

        return [String(lines)];
      }

      function scrollFastConsoleToBottom() {
        const el = getConsoleBox();
        if (!el) {
          return;
        }
        el.scrollTop = el.scrollHeight;
      }

      function setFastConsole(lines) {
        const pre = getConsolePre();
        if (!pre) {
          return;
        }

        const cleanLines = normalizeLines(lines);
        pre.textContent = cleanLines.join('\\n');
        requestAnimationFrame(scrollFastConsoleToBottom);
      }

      function appendFastConsole(lines) {
        const pre = getConsolePre();
        if (!pre) {
          return;
        }

        const cleanLines = normalizeLines(lines);

        if (cleanLines.length === 0) {
          return;
        }

        const textToAppend = cleanLines.join('\\n');

        if (pre.textContent && pre.textContent.length > 0) {
          pre.textContent = pre.textContent + '\\n' + textToAppend;
        } else {
          pre.textContent = textToAppend;
        }

        requestAnimationFrame(scrollFastConsoleToBottom);
      }

      function setFastButtonStatus(status) {
        const btn = document.getElementById('fast_download_process_last');
        const localBtn = document.getElementById('fast_use_existing_processed');
        const resetBtn = document.getElementById('fast_example_reset');
        const positionInputs = document.getElementsByName('fast_goes_position');

        [btn, localBtn, resetBtn].forEach(function(item) {
          if (!item) {
            return;
          }

          item.classList.remove('running');
          item.classList.remove('done');
          item.classList.remove('visible');
          item.disabled = false;
        });

        positionInputs.forEach(function(item) {
          item.disabled = false;
        });

        if (status === 'running') {
          if (btn) {
            btn.classList.add('running');
            btn.innerText = 'Running...';
            btn.disabled = true;
          }

          if (localBtn) {
            localBtn.classList.add('running');
            localBtn.innerText = 'Process is running...';
            localBtn.disabled = true;
          }

          if (resetBtn) {
            resetBtn.disabled = true;
            resetBtn.innerText = 'Reset after finish';
          }

          positionInputs.forEach(function(item) {
            item.disabled = true;
          });

          return;
        }

        if (status === 'done') {
          if (btn) {
            btn.classList.add('done');
            btn.innerText = 'Download/Process locked';
            btn.disabled = true;
          }

          if (localBtn) {
            localBtn.classList.add('done');
            localBtn.innerText = 'Local files locked';
            localBtn.disabled = true;
          }

          if (resetBtn) {
            resetBtn.classList.add('visible');
            resetBtn.innerText = 'Reset FASTER EXAMPLE';
            resetBtn.disabled = false;
          }

          positionInputs.forEach(function(item) {
            item.disabled = true;
          });

          return;
        }

        if (btn) {
          btn.innerText = 'Download and Process LAST file Online';
        }

        if (localBtn) {
          localBtn.innerText = 'Use Local Processed Files';
        }

        if (resetBtn) {
          resetBtn.innerText = 'Reset FASTER EXAMPLE';
        }
      }

      let handlersRegistered = false;

      function registerFastExampleHandlers(attempt) {
        attempt = attempt || 1;

        if (handlersRegistered) {
          return;
        }

        if (!window.Shiny || !window.Shiny.addCustomMessageHandler) {
          if (attempt < 100) {
            setTimeout(function() {
              registerFastExampleHandlers(attempt + 1);
            }, 100);
          }
          return;
        }

        handlersRegistered = true;

        Shiny.addCustomMessageHandler('fastExampleConsole', function(message) {
          const action = message && message.action ? message.action : 'append';
          const lines = message && message.lines ? message.lines : [];

          if (action === 'set') {
            setFastConsole(lines);
          } else if (action === 'clear') {
            setFastConsole([]);
          } else {
            appendFastConsole(lines);
          }
        });

        Shiny.addCustomMessageHandler('fastExampleButtonStatus', function(message) {
          const status = message && message.status ? message.status : 'idle';
          setFastButtonStatus(status);
        });

        Shiny.addCustomMessageHandler('fastExampleScrollConsole', function(message) {
          requestAnimationFrame(scrollFastConsoleToBottom);
        });

        function getTimeConsoleBox() {
          return document.getElementById('time_selection_console_scroll');
        }

        function getTimeConsolePre() {
          return document.getElementById('time_selection_console_text');
        }

        function scrollTimeConsoleToBottom() {
          const el = getTimeConsoleBox();
          if (!el) {
            return;
          }
          el.scrollTop = el.scrollHeight;
        }

        function setTimeConsole(lines) {
          const pre = getTimeConsolePre();
          if (!pre) {
            return;
          }
          const cleanLines = normalizeLines(lines);
          pre.textContent = cleanLines.join('\n');
          requestAnimationFrame(scrollTimeConsoleToBottom);
        }

        function appendTimeConsole(lines) {
          const pre = getTimeConsolePre();
          if (!pre) {
            return;
          }
          const cleanLines = normalizeLines(lines);
          if (cleanLines.length === 0) {
            return;
          }
          const textToAppend = cleanLines.join('\n');
          if (pre.textContent && pre.textContent.length > 0) {
            pre.textContent = pre.textContent + '\n' + textToAppend;
          } else {
            pre.textContent = textToAppend;
          }
          requestAnimationFrame(scrollTimeConsoleToBottom);
        }

        Shiny.addCustomMessageHandler('timeSelectionConsole', function(message) {
          const action = message && message.action ? message.action : 'append';
          const lines = message && message.lines ? message.lines : [];
          if (action === 'set') {
            setTimeConsole(lines);
          } else if (action === 'clear') {
            setTimeConsole([]);
          } else {
            appendTimeConsole(lines);
          }
        });

        Shiny.addCustomMessageHandler('timeSelectionScrollConsole', function(message) {
          requestAnimationFrame(scrollTimeConsoleToBottom);
        });
      }

      if (document.readyState === 'loading') {
        document.addEventListener('DOMContentLoaded', function() {
          registerFastExampleHandlers(1);
        });
      } else {
        registerFastExampleHandlers(1);
      }

      setTimeout(function() {
        registerFastExampleHandlers(1);
      }, 0);
    })();
  ")),

  tags$script(HTML("
    (function() {
      function scrollTimeSelectionConsole() {
        const el = document.getElementById('time_selection_console_scroll');
        if (!el) {
          return;
        }
        el.scrollTop = el.scrollHeight;
      }

      function bindTimeSelectionConsoleObserver() {
        const el = document.getElementById('time_selection_console_scroll');
        if (!el || el.dataset.timeObserverBound === 'true') {
          return;
        }
        el.dataset.timeObserverBound = 'true';
        const observer = new MutationObserver(function() {
          requestAnimationFrame(scrollTimeSelectionConsole);
        });
        observer.observe(el, { childList: true, subtree: true, characterData: true });
        scrollTimeSelectionConsole();
      }

      document.addEventListener('DOMContentLoaded', bindTimeSelectionConsoleObserver);
      setInterval(bindTimeSelectionConsoleObserver, 750);
    })();
  ")),


  tags$script(HTML("
    (function() {
      document.addEventListener('DOMContentLoaded', function() {
        const panelState = {};
        let zCounter = 7800;

        function px(value, fallback) {
          if (value === null || value === undefined || value === '') {
            return fallback;
          }
          return value;
        }

        function clamp(value, min, max) {
          return Math.max(min, Math.min(max, value));
        }

        function bringToFront(panel) {
          zCounter += 1;
          panel.style.zIndex = String(zCounter);
        }

        function savePanelState(panel) {
          if (!panel.id) {
            return;
          }

          const rect = panel.getBoundingClientRect();

          panelState[panel.id] = panelState[panel.id] || {};
          panelState[panel.id].left = panel.style.left;
          panelState[panel.id].top = panel.style.top;
          panelState[panel.id].width = Math.round(rect.width) + 'px';
          panelState[panel.id].height = Math.round(rect.height) + 'px';
        }

        function applyPanelState(panel) {
          if (!panel.id) {
            return;
          }

          const state = panelState[panel.id] || {};

          panel.style.left = px(state.left, panel.dataset.defaultLeft || panel.style.left || '16px');
          panel.style.top = px(state.top, panel.dataset.defaultTop || panel.style.top || '72px');
          panel.style.width = px(state.width, panel.dataset.defaultWidth || panel.style.width || '440px');
          panel.style.height = px(state.height, panel.dataset.defaultHeight || panel.style.height || '320px');
        }

        function initFloatingPanel(panel) {
          if (!panel || panel.dataset.dragResizeBound === 'true') {
            return;
          }

          panel.dataset.dragResizeBound = 'true';
          applyPanelState(panel);

          const handle = panel.querySelector('.map-floating-panel-title') || panel;
          const closeButton = panel.querySelector('.map-floating-panel-close');

          if (closeButton && !closeButton.dataset.closeBound) {
            closeButton.dataset.closeBound = 'true';
            closeButton.addEventListener('click', function(e) {
              e.preventDefault();
              e.stopPropagation();

              const closeInputId = closeButton.dataset.closeInput;

              if (closeInputId) {
                const input = document.getElementById(closeInputId);

                if (input && input.checked) {
                  input.click();
                } else if (window.Shiny) {
                  Shiny.setInputValue(closeInputId, false, {priority: 'event'});
                }
              } else {
                panel.style.display = 'none';
              }
            });
          }

          panel.addEventListener('mousedown', function() {
            bringToFront(panel);
          });

          handle.addEventListener('mousedown', function(e) {
            if (
              e.target.closest('button') ||
              e.target.closest('input') ||
              e.target.closest('select') ||
              e.target.closest('textarea') ||
              e.target.closest('a')
            ) {
              return;
            }

            e.preventDefault();
            e.stopPropagation();

            bringToFront(panel);

            const layer = panel.closest('.map-floating-layer') || panel.parentElement;
            const startX = e.clientX;
            const startY = e.clientY;
            const startLeft = panel.offsetLeft;
            const startTop = panel.offsetTop;

            function onMove(ev) {
              const dx = ev.clientX - startX;
              const dy = ev.clientY - startY;

              const maxLeft = Math.max(0, layer.clientWidth - panel.offsetWidth - 8);
              const maxTop = Math.max(0, layer.clientHeight - panel.offsetHeight - 8);

              panel.style.left = clamp(startLeft + dx, 8, maxLeft) + 'px';
              panel.style.top = clamp(startTop + dy, 8, maxTop) + 'px';

              savePanelState(panel);
            }

            function onUp() {
              document.removeEventListener('mousemove', onMove);
              document.removeEventListener('mouseup', onUp);
              savePanelState(panel);
            }

            document.addEventListener('mousemove', onMove);
            document.addEventListener('mouseup', onUp);
          });

          if (window.ResizeObserver) {
            const resizeObserver = new ResizeObserver(function() {
              savePanelState(panel);
            });

            resizeObserver.observe(panel);
          }
        }

        function initAllFloatingPanels() {
          document.querySelectorAll('.draggable-resizable-panel').forEach(initFloatingPanel);
        }

        initAllFloatingPanels();

        const observer = new MutationObserver(function() {
          initAllFloatingPanels();
        });

        observer.observe(document.body, {
          childList: true,
          subtree: true
        });
      });
    })();
  ")),

  tags$script(HTML("
    (function() {
      document.addEventListener('DOMContentLoaded', function() {
        const pendingPlotMessages = {};

        function makeEmpty(host, text) {
          host.innerHTML = '';
          const empty = document.createElement('div');
          empty.className = 'stable-plot-empty';
          empty.textContent = text || 'No chart found for this frame.';
          host.appendChild(empty);
          host.dataset.currentUrl = '';
        }

        function updateStablePlotHost(msg, attempt) {
          attempt = attempt || 1;
          const host = document.getElementById(msg.host_id);

          if (!host) {
            if (attempt < 40) {
              setTimeout(function() {
                updateStablePlotHost(msg, attempt + 1);
              }, 80);
            }
            return;
          }

          const url = msg.url || '';
          const kind = msg.kind || 'html';
          const emptyText = msg.empty || 'No chart found for this frame.';

          pendingPlotMessages[msg.host_id] = (pendingPlotMessages[msg.host_id] || 0) + 1;
          const seq = pendingPlotMessages[msg.host_id];

          if (!url) {
            makeEmpty(host, emptyText);
            return;
          }

          if (host.dataset.currentUrl === url && host.querySelector('.stable-plot-layer')) {
            return;
          }

          const oldLayers = Array.from(host.querySelectorAll('.stable-plot-layer'));
          const emptyLayer = host.querySelector('.stable-plot-empty');

          const newLayer = document.createElement('div');
          newLayer.className = 'stable-plot-layer';
          newLayer.style.opacity = '0';
          newLayer.style.zIndex = '2';

          let media;
          if (kind === 'png') {
            media = document.createElement('img');
            media.src = url;
          } else {
            media = document.createElement('iframe');
            media.src = url;
          }

          newLayer.appendChild(media);
          host.appendChild(newLayer);

          function reveal() {
            if (pendingPlotMessages[msg.host_id] !== seq) {
              if (newLayer.parentNode) {
                newLayer.parentNode.removeChild(newLayer);
              }
              return;
            }

            newLayer.style.opacity = '1';
            host.dataset.currentUrl = url;

            setTimeout(function() {
              oldLayers.forEach(function(layer) {
                if (layer !== newLayer && layer.parentNode) {
                  layer.parentNode.removeChild(layer);
                }
              });

              if (emptyLayer && emptyLayer.parentNode) {
                emptyLayer.parentNode.removeChild(emptyLayer);
              }
            }, 160);
          }

          if (kind === 'png') {
            if (media.complete) {
              reveal();
            } else {
              media.addEventListener('load', reveal, {once: true});
              media.addEventListener('error', reveal, {once: true});
            }
          } else {
            media.addEventListener('load', reveal, {once: true});
            setTimeout(reveal, 1800);
          }
        }

        if (window.Shiny) {
          Shiny.addCustomMessageHandler('updateStablePlotPanel', function(msg) {
            updateStablePlotHost(msg, 1);
          });
        }
      });
    })();
  ")),

  tags$script(HTML("
    (function() {
      document.addEventListener('DOMContentLoaded', function() {
        const panelScrollState = {};
        const removedPlotNodes = {};

        function getPanelIdFromContent(content) {
          const panel = content.closest('.map-floating-panel');
          return panel && panel.id ? panel.id : null;
        }

        function saveContentScroll(content) {
          const panelId = getPanelIdFromContent(content);
          if (!panelId) {
            return;
          }
          panelScrollState[panelId] = content.scrollTop;
        }

        function bindScrollableContent(content) {
          if (!content || content.dataset.scrollKeepBound === 'true') {
            return;
          }

          content.dataset.scrollKeepBound = 'true';
          const panelId = getPanelIdFromContent(content);

          if (panelId && panelScrollState[panelId] !== undefined) {
            requestAnimationFrame(function() {
              content.scrollTop = panelScrollState[panelId];
            });
          }

          content.addEventListener('scroll', function() {
            saveContentScroll(content);
          }, {passive: true});
        }

        function collectPlotHosts(node) {
          const hosts = [];

          if (!node || node.nodeType !== 1) {
            return hosts;
          }

          if (node.matches && node.matches('.stable-plot-host')) {
            hosts.push(node);
          }

          if (node.querySelectorAll) {
            node.querySelectorAll('.stable-plot-host').forEach(function(host) {
              hosts.push(host);
            });
          }

          return hosts;
        }

        function rememberRemovedPlotHost(host) {
          const plotId = host.dataset.plotId;
          const plotUrl = host.dataset.plotUrl;
          const plotElement = host.querySelector('.plot-frame, .plot-image');

          if (!plotId || !plotUrl || !plotElement) {
            return;
          }

          removedPlotNodes[plotId] = {
            url: plotUrl,
            element: plotElement
          };
        }

        function bindStablePlotHost(host) {
          if (!host || host.dataset.stablePlotBound === 'true') {
            return;
          }

          host.dataset.stablePlotBound = 'true';

          const plotId = host.dataset.plotId;
          const plotUrl = host.dataset.plotUrl;
          const newElement = host.querySelector('.plot-frame, .plot-image');
          const oldRecord = plotId ? removedPlotNodes[plotId] : null;

          if (!plotId || !plotUrl || !newElement) {
            return;
          }

          newElement.classList.add('stable-plot-new-layer');

          function revealNewElement() {
            newElement.style.opacity = '1';
            host.querySelectorAll('.stable-plot-old-layer').forEach(function(oldElement) {
              oldElement.remove();
            });
            removedPlotNodes[plotId] = {
              url: plotUrl,
              element: newElement
            };
          }

          if (oldRecord && oldRecord.element && oldRecord.url !== plotUrl) {
            const oldElement = oldRecord.element;
            oldElement.classList.add('stable-plot-old-layer');
            oldElement.style.opacity = '1';
            newElement.style.opacity = '0';
            host.insertBefore(oldElement, newElement);
          }

          if (newElement.tagName === 'IFRAME') {
            newElement.addEventListener('load', revealNewElement, {once: true});
            setTimeout(revealNewElement, 1500);
          } else if (newElement.tagName === 'IMG') {
            if (newElement.complete) {
              revealNewElement();
            } else {
              newElement.addEventListener('load', revealNewElement, {once: true});
              newElement.addEventListener('error', revealNewElement, {once: true});
            }
          } else {
            revealNewElement();
          }
        }

        function bindAllDynamicPanels() {
          document.querySelectorAll('.map-floating-panel-content').forEach(bindScrollableContent);
          document.querySelectorAll('.stable-plot-host').forEach(bindStablePlotHost);
        }

        bindAllDynamicPanels();

        const observer = new MutationObserver(function(records) {
          records.forEach(function(record) {
            record.removedNodes.forEach(function(node) {
              if (node.nodeType !== 1) {
                return;
              }

              if (node.matches && node.matches('.map-floating-panel-content')) {
                saveContentScroll(node);
              }

              if (node.querySelectorAll) {
                node.querySelectorAll('.map-floating-panel-content').forEach(saveContentScroll);
              }

              collectPlotHosts(node).forEach(rememberRemovedPlotHost);
            });
          });

          requestAnimationFrame(bindAllDynamicPanels);
        });

        observer.observe(document.body, {
          childList: true,
          subtree: true
        });
      });
    })();
  ")),

  baseMapUI(
    id = "mapa",
    height = "100vh",

    top_menu_ui = tagList(
      div(
        style = "display:flex; gap:10px; flex-wrap:wrap; align-items:center;",
        actionButton(
          inputId = "fast_example_open",
          label = "FASTER EXAMPLE",
          class = "fast-example-open-button"
        ),
        actionButton(
          inputId = "time_selection_open",
          label = "TIME SELECTION",
          class = "fast-example-open-button"
        )
      ),

      div(
        class = "help-text-small",
        "FASTER EXAMPLE uses the current UTC time. TIME SELECTION lets you activate a continuous UTC range, the same UTC time across days, or a daily UTC time window."
      )
    ),

    bottom_menu_ui = tagList(
      div(
        class = "help-text-small",
        "This menu is currently reserved for future bottom controls."
      )
    ),

    right_menu_ui = tagList(
      uiOutput("active_selection_summary"),

      uiOutput("available_files_summary"),

      selectInput(
        inputId = "png_key",
        label = "Processed image file",
        choices = png_choices,
        selected = png_selected_default,
        width = "100%"
      ),

      div(
        class = "menu-section",
        strong("Map layers"),
        pngOverlayUI("png_layer"),

        checkboxInput(
          inputId = "png_continuo",
          label = "Continuous PNG",
          value = FALSE
        ),

        div(
          class = "help-text-small",
          "When enabled, the PNG is replicated horizontally with ±360° copies to follow the continuous map."
        )
      ),

      div(
        class = "menu-section",
        strong("Animation"),
        div(
          style = "
            display: grid;
            grid-template-columns: repeat(3, 1fr);
            gap: 6px;
            margin-top: 12px;
          ",

          actionButton(
            inputId = "png_first",
            label = "First",
            width = "100%"
          ),

          actionButton(
            inputId = "png_previous",
            label = "Previous",
            width = "100%"
          ),

          actionButton(
            inputId = "png_play",
            label = "Play",
            width = "100%"
          ),

          actionButton(
            inputId = "png_pause",
            label = "Pause",
            width = "100%"
          ),

          actionButton(
            inputId = "png_next",
            label = "Next",
            width = "100%"
          ),

          actionButton(
            inputId = "png_last",
            label = "Last",
            width = "100%"
          )
        ),

        checkboxInput(
          inputId = "png_loop",
          label = "Loop playback",
          value = TRUE
        ),

        numericInput(
          inputId = "png_play_delay",
          label = "Delay between frames during Play (seconds)",
          value = 1,
          min = 0.1,
          max = 60,
          step = 0.1,
          width = "100%"
        )
      ),

      div(
        class = "menu-section",
        strong("Visible elements"),

        checkboxInput(
          inputId = "show_zocalo_info",
          label = "Show information footer",
          value = TRUE
        ),

        checkboxInput(
          inputId = "show_stats_sheet",
          label = "Show complete statistics and information sheet",
          value = FALSE
        ),

        checkboxInput(
          inputId = "show_histogram",
          label = "Show histogram",
          value = FALSE
        ),

        checkboxInput(
          inputId = "show_boxplot",
          label = "Show boxplot",
          value = FALSE
        ),

        checkboxInput(
          inputId = "show_general_info",
          label = "Show General Info table",
          value = FALSE
        ),

        checkboxInput(
          inputId = "show_pixel_info",
          label = "Show Pixel Info table",
          value = FALSE
        ),

        checkboxInput(
          inputId = "show_position_stats",
          label = "Show Position Stats table",
          value = FALSE
        ),

        checkboxInput(
          inputId = "show_dispersion_stats",
          label = "Show Dispersion Stats table",
          value = FALSE
        )
      )
    ),

    map_overlays_ui = tagList(
      uiOutput("fast_example_panel"),
      uiOutput("time_selection_panel"),

      conditionalPanel(
        condition = "input.show_zocalo_info == true",
        div(
          class = "map-bottom-zocalo",
          uiOutput("zocalo_info")
        )
      ),

      div(
        class = "map-floating-layer",

        conditionalPanel(
          condition = "input.show_stats_sheet == true",
          uiOutput("stats_sheet_panel")
        ),

        conditionalPanel(
          condition = "input.show_histogram == true",
          uiOutput("histogram_panel")
        ),

        conditionalPanel(
          condition = "input.show_boxplot == true",
          uiOutput("boxplot_panel")
        ),

        conditionalPanel(
          condition = "input.show_general_info == true",
          uiOutput("general_info_panel")
        ),

        conditionalPanel(
          condition = "input.show_pixel_info == true",
          uiOutput("pixel_info_panel")
        ),

        conditionalPanel(
          condition = "input.show_position_stats == true",
          uiOutput("position_stats_panel")
        ),

        conditionalPanel(
          condition = "input.show_dispersion_stats == true",
          uiOutput("dispersion_stats_panel")
        )
      )
    )
  )
)

# ============================================================
# COMPLETE APP SERVER
# ============================================================

server <- function(input, output, session) {

  map <- baseMapServer("mapa")

  # This is the only inventory used by the right menu, map overlays,
  # Plotly panels and tables. It starts empty on purpose.
  active_inventory_live <- reactiveVal(all_file_inventory[FALSE, , drop = FALSE])
  active_selected_position <- reactiveVal("EAST")
  active_selection_source <- reactiveVal("No active data selection yet")
  active_selection_ready <- reactiveVal(FALSE)

  make_numbered_frame_choices <- function(keys) {
    keys <- as.character(keys)
    keys <- keys[!is.na(keys) & nzchar(keys)]

    if (length(keys) == 0) {
      return(stats::setNames("", "No processed image files available"))
    }

    digits <- max(1L, nchar(as.character(length(keys))))
    labels <- vapply(
      seq_along(keys),
      function(i) {
        paste0(
          sprintf(paste0("%0", digits, "d"), i),
          " / ",
          sprintf(paste0("%0", digits, "d"), length(keys)),
          " | ",
          format_goes_key_label(keys[[i]])
        )
      },
      character(1)
    )

    stats::setNames(keys, labels)
  }

  get_keys_for_inventory <- function(inventory) {
    if (is.null(inventory) || nrow(inventory) == 0 || !"key" %in% names(inventory)) {
      return(character())
    }

    keys <- sort(unique(inventory$key))
    keys <- keys[!is.na(keys) & nzchar(keys)]
    keys
  }

  reset_active_selection <- function(message = "No active data selection yet. Use the top menu first.") {
    active_inventory_live(all_file_inventory[FALSE, , drop = FALSE])
    active_selection_ready(FALSE)
    active_selection_source(message)

    updateSelectInput(
      session = session,
      inputId = "png_key",
      choices = stats::setNames("", message),
      selected = ""
    )

    invisible(NULL)
  }

  refresh_live_inventory <- function(select_latest = FALSE, selected_position = NULL, selected_group = NULL, selected_key = NULL, selected_keys = NULL) {
    selected_position_effective <- selected_position

    if (is.null(selected_position_effective) || is.na(selected_position_effective) || !nzchar(selected_position_effective)) {
      selected_position_effective <- isolate(active_selected_position())
    }

    selected_position_effective <- toupper(as.character(selected_position_effective[[1]]))

    if (!selected_position_effective %in% c("EAST", "WEST")) {
      selected_position_effective <- "EAST"
    }

    active_selected_position(selected_position_effective)

    inv_all <- scan_file_inventory(DATA_DIRS, data_proc_root = DATA_PROC_ROOT)

    # Strict filter. From here onward the app only sees this selected subset.
    inv_selected <- filter_inventory_by_position(
      inventory = inv_all,
      position = selected_position_effective
    )

    selected_key_effective <- selected_key
    selected_keys_effective <- selected_keys

    if (!is.null(selected_key_effective) && !is.na(selected_key_effective) && nzchar(selected_key_effective)) {
      selected_key_effective <- as.character(selected_key_effective[[1]])
    } else {
      selected_key_effective <- NULL
    }

    if (!is.null(selected_keys_effective)) {
      selected_keys_effective <- as.character(selected_keys_effective)
      selected_keys_effective <- selected_keys_effective[!is.na(selected_keys_effective) & nzchar(selected_keys_effective)]
    } else {
      selected_keys_effective <- character()
    }

    if (!is.null(selected_key_effective) && nzchar(selected_key_effective)) {
      selected_keys_effective <- unique(c(selected_keys_effective, selected_key_effective))
    }

    if (length(selected_keys_effective) > 0) {
      inv_selected <- inv_selected[
        !is.na(inv_selected$key) &
          nzchar(inv_selected$key) &
          inv_selected$key %in% selected_keys_effective,
        ,
        drop = FALSE
      ]
    }

    active_inventory_live(inv_selected)
    active_selection_ready(TRUE)

    keys <- get_keys_for_inventory(inv_selected)

    empty_key_message <- paste0("No LSTF processed image files found for GOES ", selected_position_effective, " in data_proc")

    key_choices <- if (length(keys) > 0) {
      make_numbered_frame_choices(keys)
    } else {
      stats::setNames("", empty_key_message)
    }

    current_key <- isolate(input$png_key)

    selected_key_final <- if (length(keys) > 0) {
      if (!is.null(selected_key_effective) && selected_key_effective %in% keys) {
        selected_key_effective
      } else if (!isTRUE(select_latest) && !is.null(current_key) && !is.na(current_key) && nzchar(current_key) && current_key %in% keys) {
        current_key
      } else {
        keys[length(keys)]
      }
    } else {
      ""
    }

    updateSelectInput(
      session = session,
      inputId = "png_key",
      choices = key_choices,
      selected = selected_key_final
    )

    invisible(inv_selected)
  }

  active_choices_inventory <- reactive({
    active_inventory_live()
  })

  observeEvent(TRUE, {
    reset_active_selection()
  }, once = TRUE)

  output$active_selection_summary <- renderUI({
    inv <- active_choices_inventory()
    keys <- get_keys_for_inventory(inv)

    if (!isTRUE(active_selection_ready())) {
      return(
        div(
          class = "help-text-small",
          tags$strong("Active data selection: "),
          "none yet. Open the top menu and choose either online download/process or local processed files."
        )
      )
    }

    div(
      class = "help-text-small",
      tags$strong("Active data selection: "),
      active_selected_position(),
      " | ",
      active_selection_source(),
      " | files: ",
      length(keys)
    )
  })

  output$available_files_summary <- renderUI({
    inv <- active_choices_inventory()
    keys <- get_keys_for_inventory(inv)

    if (!isTRUE(active_selection_ready()) || length(keys) == 0) {
      return(
        div(
          class = "help-text-small",
          tags$strong("Available files: "),
          "none."
        )
      )
    }

    n_files <- length(keys)
    digits <- max(1L, nchar(as.character(n_files)))

    first_label <- paste0(
      sprintf(paste0("%0", digits, "d"), 1L),
      " / ",
      sprintf(paste0("%0", digits, "d"), n_files),
      " | ",
      format_goes_key_label(keys[[1]])
    )

    last_label <- paste0(
      sprintf(paste0("%0", digits, "d"), n_files),
      " / ",
      sprintf(paste0("%0", digits, "d"), n_files),
      " | ",
      format_goes_key_label(keys[[n_files]])
    )

    div(
      class = "help-text-small",
      tags$strong("Available files: "), n_files,
      tags$br(),
      tags$strong("First file: "), first_label,
      tags$br(),
      tags$strong("Last file: "), last_label
    )
  })


  # ------------------------------------------------------------
  # TIME SELECTION WORKFLOW
  # ------------------------------------------------------------

  parse_goes_key_time_utc <- function(key) {
    key <- as.character(key)
    key <- key[!is.na(key) & nzchar(key)]

    out <- rep(
      as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"),
      length(key)
    )

    if (length(key) == 0) {
      return(out)
    }

    stamp <- sub("^s", "", key)
    ok <- grepl("^[0-9]{13,15}$", stamp)

    if (!any(ok)) {
      return(out)
    }

    stamp_ok <- stamp[ok]
    year <- as.integer(substr(stamp_ok, 1, 4))
    jday <- as.integer(substr(stamp_ok, 5, 7))
    hour <- as.integer(substr(stamp_ok, 8, 9))
    minute <- as.integer(substr(stamp_ok, 10, 11))
    second <- as.integer(substr(stamp_ok, 12, 13))

    date_value <- as.Date(
      jday - 1,
      origin = sprintf("%04d-01-01", year)
    )

    out[ok] <- as.POSIXct(
      paste(date_value, sprintf("%02d:%02d:%02d", hour, minute, second)),
      tz = "UTC"
    )

    out
  }

  make_utc_time <- function(date_value, hour_value, minute_value, second_value) {
    date_value <- as.Date(date_value)
    hour_value <- suppressWarnings(as.integer(hour_value))
    minute_value <- suppressWarnings(as.integer(minute_value))
    second_value <- suppressWarnings(as.integer(second_value))

    if (is.na(date_value)) {
      stop("Invalid UTC date.")
    }

    if (is.na(hour_value) || hour_value < 0 || hour_value > 23) {
      stop("Invalid UTC hour.")
    }

    if (is.na(minute_value) || minute_value < 0 || minute_value > 59) {
      stop("Invalid UTC minute.")
    }

    if (is.na(second_value) || second_value < 0 || second_value > 59) {
      stop("Invalid UTC second.")
    }

    as.POSIXct(
      sprintf(
        "%s %02d:%02d:%02d",
        as.character(date_value),
        hour_value,
        minute_value,
        second_value
      ),
      tz = "UTC"
    )
  }

  make_daily_dates <- function(date_range_value) {
    date_range_value <- as.Date(date_range_value)

    if (length(date_range_value) < 2 || any(is.na(date_range_value))) {
      stop("Invalid UTC date range.")
    }

    if (date_range_value[[2]] < date_range_value[[1]]) {
      stop("The end UTC date cannot be before the start UTC date.")
    }

    seq.Date(date_range_value[[1]], date_range_value[[2]], by = "day")
  }

  build_time_windows_from_inputs <- function(prefix = "time") {
    mode_now <- isolate(input$time_selection_mode) %||% "continuous_range"
    mode_now <- as.character(mode_now[[1]])

    empty <- data.frame(
      type = character(),
      from_utc = as.POSIXct(character(), tz = "UTC"),
      to_utc = as.POSIXct(character(), tz = "UTC"),
      target_utc = as.POSIXct(character(), tz = "UTC"),
      label = character(),
      stringsAsFactors = FALSE
    )

    if (identical(mode_now, "continuous_range")) {
      from_utc <- make_utc_time(
        isolate(input$time_cont_from_date),
        isolate(input$time_cont_from_hour),
        isolate(input$time_cont_from_minute),
        isolate(input$time_cont_from_second)
      )

      to_utc <- make_utc_time(
        isolate(input$time_cont_to_date),
        isolate(input$time_cont_to_hour),
        isolate(input$time_cont_to_minute),
        isolate(input$time_cont_to_second)
      )

      if (to_utc < from_utc) {
        stop("The end UTC time cannot be before the start UTC time.")
      }

      return(data.frame(
        type = "continuous_range",
        from_utc = from_utc,
        to_utc = to_utc,
        target_utc = as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"),
        label = paste0(
          "Continuous UTC range: ",
          format(from_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"),
          " to ",
          format(to_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
        ),
        stringsAsFactors = FALSE
      ))
    }

    if (identical(mode_now, "same_time_daily")) {
      dates <- make_daily_dates(isolate(input$time_same_date_range))

      rows <- lapply(dates, function(day_now) {
        target_utc <- make_utc_time(
          day_now,
          isolate(input$time_same_hour),
          isolate(input$time_same_minute),
          isolate(input$time_same_second)
        )

        day_start <- make_utc_time(day_now, 0, 0, 0)
        day_end <- make_utc_time(day_now, 23, 59, 59)

        data.frame(
          type = "same_time_daily",
          from_utc = day_start,
          to_utc = day_end,
          target_utc = target_utc,
          label = paste0(
            "Daily target: ",
            format(target_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
          ),
          stringsAsFactors = FALSE
        )
      })

      return(do.call(rbind, rows))
    }

    if (identical(mode_now, "daily_time_window")) {
      dates <- make_daily_dates(isolate(input$time_window_date_range))

      rows <- lapply(dates, function(day_now) {
        from_utc <- make_utc_time(
          day_now,
          isolate(input$time_window_from_hour),
          isolate(input$time_window_from_minute),
          isolate(input$time_window_from_second)
        )

        to_utc <- make_utc_time(
          day_now,
          isolate(input$time_window_to_hour),
          isolate(input$time_window_to_minute),
          isolate(input$time_window_to_second)
        )

        if (to_utc < from_utc) {
          to_utc <- to_utc + 24 * 60 * 60
        }

        data.frame(
          type = "daily_time_window",
          from_utc = from_utc,
          to_utc = to_utc,
          target_utc = as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"),
          label = paste0(
            "Daily UTC window: ",
            format(from_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"),
            " to ",
            format(to_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
          ),
          stringsAsFactors = FALSE
        )
      })

      return(do.call(rbind, rows))
    }

    empty
  }

  keys_from_inventory_windows <- function(inventory, windows, rule = "nearest") {
    if (is.null(inventory) || nrow(inventory) == 0 || is.null(windows) || nrow(windows) == 0) {
      return(character())
    }

    keys <- sort(unique(inventory$key))
    keys <- keys[!is.na(keys) & nzchar(keys)]

    if (length(keys) == 0) {
      return(character())
    }

    key_times <- parse_goes_key_time_utc(keys)
    ok_time <- !is.na(key_times)
    keys <- keys[ok_time]
    key_times <- key_times[ok_time]

    if (length(keys) == 0) {
      return(character())
    }

    selected_keys <- character()

    for (i in seq_len(nrow(windows))) {
      type_now <- windows$type[[i]]

      if (identical(type_now, "same_time_daily")) {
        target <- windows$target_utc[[i]]
        from_utc <- windows$from_utc[[i]]
        to_utc <- windows$to_utc[[i]]

        idx <- which(key_times >= from_utc & key_times <= to_utc)

        if (length(idx) == 0) {
          next
        }

        delta <- as.numeric(difftime(key_times[idx], target, units = "secs"))
        rule_now <- rule

        chosen <- integer()

        if (identical(rule_now, "exact")) {
          chosen <- idx[which(delta == 0)]
        } else if (identical(rule_now, "less_equal")) {
          idx2 <- which(delta <= 0)
          if (length(idx2) > 0) chosen <- idx[idx2[which.max(key_times[idx][idx2])]]
        } else if (identical(rule_now, "greater_equal")) {
          idx2 <- which(delta >= 0)
          if (length(idx2) > 0) chosen <- idx[idx2[which.min(key_times[idx][idx2])]]
        } else {
          chosen <- idx[which.min(abs(delta))]
        }

        if (length(chosen) > 0) {
          selected_keys <- c(selected_keys, keys[chosen[[1]]])
        }
      } else {
        from_utc <- windows$from_utc[[i]]
        to_utc <- windows$to_utc[[i]]
        idx <- which(key_times >= from_utc & key_times <= to_utc)

        if (length(idx) > 0) {
          selected_keys <- c(selected_keys, keys[idx])
        }
      }
    }

    unique(selected_keys)
  }

  time_selection_visible <- reactiveVal(FALSE)
  time_selection_status <- reactiveVal("idle")
  time_selection_logs <- reactiveVal(character())
  time_selection_fixed_text <- reactiveVal("No time selection fixed yet.")
  time_selection_locked <- reactiveVal(FALSE)
  time_selection_lock_help_text <- reactiveVal("Selection is unlocked. Configure the UTC selection, then close the lock to enable the action buttons.")

  # Background worker used by TIME SELECTION online processing.
  # Long downloads and Python processing must not run in the Shiny R process,
  # otherwise the menu freezes and the console cannot update.
  time_worker_process <- reactiveVal(NULL)
  time_worker_log_file <- reactiveVal(NULL)
  time_worker_status_file <- reactiveVal(NULL)
  time_worker_keys_file <- reactiveVal(NULL)
  time_worker_last_log_n <- reactiveVal(0L)
  time_worker_position <- reactiveVal(NULL)

  time_send_console <- function(action = "append", lines = character()) {
    lines <- as.character(lines)
    try(
      session$sendCustomMessage(
        type = "timeSelectionConsole",
        message = list(
          action = action,
          lines = lines
        )
      ),
      silent = TRUE
    )
    invisible(NULL)
  }

  time_log <- function(...) {
    line <- paste0(...)
    stamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    line_full <- paste0("[", stamp, "] ", line)

    old <- isolate(time_selection_logs())
    new <- c(old, line_full)

    if (length(new) > 5000) {
      new <- tail(new, 5000)
    }

    time_selection_logs(new)
    time_send_console("append", line_full)
    message(line)
    invisible(NULL)
  }

  make_time_selection_explanation <- function(position_now, windows, mode_now, rule_now = "nearest") {
    if (is.null(windows) || nrow(windows) == 0) {
      return("No valid UTC selection was created.")
    }

    position_now <- toupper(as.character(position_now %||% "EAST"))
    if (!position_now %in% c("EAST", "WEST")) {
      position_now <- "EAST"
    }

    mode_label <- switch(
      as.character(mode_now %||% "continuous_range"),
      continuous_range = "continuous UTC range",
      same_time_daily = "same UTC time across a date range",
      daily_time_window = "daily UTC time window across a date range",
      "UTC selection"
    )

    n_windows <- nrow(windows)
    plural <- if (n_windows == 1) "" else "s"
    first_txt <- windows$label[[1]]
    last_txt <- windows$label[[n_windows]]

    rule_txt <- ""
    if (identical(as.character(mode_now), "same_time_daily")) {
      rule_txt <- paste0(" Matching rule: ", as.character(rule_now %||% "nearest"), ".")
    }

    if (n_windows == 1) {
      return(paste0(
        "Locked selection: GOES ", position_now,
        " · ABI-L2-LSTF · ", mode_label,
        ". The workflow will use 1 UTC window. ",
        first_txt,
        ".", rule_txt
      ))
    }

    paste0(
      "Locked selection: GOES ", position_now,
      " · ABI-L2-LSTF · ", mode_label,
      ". The workflow will use ", n_windows, " UTC window", plural,
      ". First: ", first_txt,
      ". Last: ", last_txt,
      ".", rule_txt
    )
  }

  make_time_worker_rscript <- function() {
    script_lines <- c(
      "args <- commandArgs(trailingOnly = TRUE)",
      "params <- readRDS(args[[1]])",
      "`%||%` <- function(x, y) { if (is.null(x) || length(x) == 0) y else x }",
      "log_file <- params$log_file",
      "status_file <- params$status_file",
      "keys_file <- params$keys_file",
      "log_con <- file(log_file, open = 'a', encoding = 'UTF-8')",
      "on.exit(try(close(log_con), silent = TRUE), add = TRUE)",
      "log_line <- function(...) {",
      "  line <- paste0(...) ",
      "  stamp <- format(Sys.time(), '%Y-%m-%d %H:%M:%S')",
      "  cat(paste0('[', stamp, '] ', line, '\\n'), file = log_con)",
      "  flush(log_con)",
      "}",
      "extract_key <- function(filename) {",
      "  x <- basename(filename)",
      "  m <- regexpr('s[0-9]{13,15}', x)",
      "  if (m[1] == -1) return(NA_character_)",
      "  regmatches(x, m)",
      "}",
      "find_fun <- function(function_name, package = NULL) {",
      "  if (exists(function_name, mode = 'function', inherits = TRUE)) {",
      "    return(get(function_name, mode = 'function', inherits = TRUE))",
      "  }",
      "  if (!is.null(package) && requireNamespace(package, quietly = TRUE)) {",
      "    ns <- asNamespace(package)",
      "    if (exists(function_name, envir = ns, mode = 'function', inherits = FALSE)) {",
      "      return(get(function_name, envir = ns, mode = 'function', inherits = FALSE))",
      "    }",
      "  }",
      "  NULL",
      "}",
      "try_source_helpers <- function() {",
      "  candidate_dirs <- unique(c(",
      "    params$app_dir,",
      "    getwd(),",
      "    file.path(getwd(), 'R'),",
      "    file.path(getwd(), 'inst', 'shiny', 'app'),",
      "    file.path(params$app_dir, 'R'),",
      "    normalizePath(file.path(params$app_dir, '..', '..', 'R'), winslash = '/', mustWork = FALSE),",
      "    normalizePath(file.path(params$app_dir, '..', '..', '..', 'R'), winslash = '/', mustWork = FALSE)",
      "  ))",
      "  candidate_dirs <- candidate_dirs[dir.exists(candidate_dirs)]",
      "  files <- unique(unlist(lapply(candidate_dirs, function(d) {",
      "    list.files(d, pattern = '^goes.*\\\\.R$|^goes_core.*\\\\.R$|^fn_lstf.*\\\\.R$', full.names = TRUE, ignore.case = TRUE)",
      "  }), use.names = FALSE))",
      "  sourced <- character()",
      "  for (f in files) {",
      "    ok <- tryCatch({ source(f, local = FALSE); TRUE }, error = function(e) { log_line('Could not source ', basename(f), ': ', conditionMessage(e)); FALSE })",
      "    if (isTRUE(ok)) sourced <- c(sourced, f)",
      "  }",
      "  sourced",
      "}",
      "run_local_python_pipeline_streaming <- function(nc_file) {",
      "  if (!requireNamespace('processx', quietly = TRUE)) stop('Package processx is required in the worker.')",
      "  if (!requireNamespace('jsonlite', quietly = TRUE)) stop('Package jsonlite is required in the worker.')",
      "  nc_file <- normalizePath(nc_file, winslash = '/', mustWork = TRUE)",
      "  data_proc_dir <- normalizePath(params$data_proc_dir, winslash = '/', mustWork = FALSE)",
      "  python_exe <- normalizePath(params$python_exe, winslash = '/', mustWork = TRUE)",
      "  python_code <- normalizePath(params$python_code, winslash = '/', mustWork = TRUE)",
      "  python_script_dir <- file.path(python_code, 'zzz_R_run')",
      "  python_script <- file.path(python_script_dir, 'run_lstf_pipeline.py')",
      "  if (!dir.exists(python_script_dir)) stop('Python script folder does not exist: ', python_script_dir)",
      "  if (!file.exists(python_script)) stop('Python script does not exist: ', python_script)",
      "  if (!dir.exists(file.path(python_code, 'legion_goes'))) stop('Missing legion_goes folder inside python_code: ', python_code)",
      "  dir.create(data_proc_dir, recursive = TRUE, showWarnings = FALSE)",
      "  json_out <- tempfile(pattern = 'lstf_pipeline_manifest_', fileext = '.json')",
      "  log_line('Starting local Python LSTF pipeline.')",
      "  log_line('NC file: ', nc_file)",
      "  log_line('Python exe: ', python_exe)",
      "  log_line('Python script: ', python_script)",
      "  log_line('data_proc: ', data_proc_dir)",
      "  log_line('JSON out: ', json_out)",
      "  p <- processx::process$new(",
      "    command = python_exe,",
      "    args = c('-u', python_script, '--nc-path', nc_file, '--data-proc-dir', data_proc_dir, '--json-out', json_out, '--overwrite', 'false'),",
      "    wd = python_script_dir,",
      "    env = c(",
      "      PYTHONUNBUFFERED = '1',",
      "      PYTHONPATH = python_code,",
      "      PATH = paste(dirname(python_exe), file.path(dirname(python_exe), 'Scripts'), Sys.getenv('PATH'), sep = .Platform$path.sep)",
      "    ),",
      "    stdout = '|',",
      "    stderr = '|',",
      "    cleanup = TRUE",
      "  )",
      "  repeat {",
      "    out <- tryCatch(p$read_output_lines(), error = function(e) character())",
      "    err <- tryCatch(p$read_error_lines(), error = function(e) character())",
      "    if (length(out) > 0) invisible(lapply(out, function(line) log_line(line)))",
      "    if (length(err) > 0) invisible(lapply(err, function(line) log_line('STDERR: ', line)))",
      "    alive <- tryCatch(p$is_alive(), error = function(e) FALSE)",
      "    if (!isTRUE(alive)) break",
      "    Sys.sleep(0.25)",
      "  }",
      "  out2 <- tryCatch(p$read_output_lines(), error = function(e) character())",
      "  err2 <- tryCatch(p$read_error_lines(), error = function(e) character())",
      "  if (length(out2) > 0) invisible(lapply(out2, function(line) log_line(line)))",
      "  if (length(err2) > 0) invisible(lapply(err2, function(line) log_line('STDERR: ', line)))",
      "  process_status <- tryCatch(p$get_exit_status(), error = function(e) NA_integer_)",
      "  log_line('Process finished with status: ', process_status)",
      "  manifest <- NULL",
      "  if (file.exists(json_out)) {",
      "    manifest <- tryCatch(jsonlite::fromJSON(json_out, simplifyVector = FALSE), error = function(e) { log_line('ERROR reading manifest: ', conditionMessage(e)); NULL })",
      "  } else {",
      "    log_line('ERROR: Python did not create the JSON output.')",
      "  }",
      "  success <- FALSE",
      "  status <- NA_character_",
      "  error <- NA_character_",
      "  if (!is.null(manifest)) {",
      "    success <- isTRUE(manifest$success)",
      "    status <- manifest$status %||% NA_character_",
      "    error <- manifest$error %||% NA_character_",
      "    if (isTRUE(success)) {",
      "      log_line('SUCCESS: ', status)",
      "    } else {",
      "      log_line('FAILED: ', status)",
      "      log_line(error %||% 'No Python error message.')",
      "    }",
      "  }",
      "  list(success = success, status = status, error = error, process_status = process_status, manifest = manifest, json_out = json_out)",
      "}",
      "tryCatch({",
      "  writeLines('running', status_file)",
      "  log_line('Legion GOES · TIME SELECTION worker started.')",
      "  log_line('Selected GOES position: ', params$position)",
      "  log_line('Time windows: ', nrow(params$windows))",
      "  log_line('Raw destination folder: ', params$data_raw_dir)",
      "  log_line('Processed destination folder: ', params$data_proc_dir)",
      "  log_line('Python executable: ', params$python_exe)",
      "  Sys.setenv(LEGION_GOES_PYTHON_EXE = params$python_exe, LEGION_GOES_PYTHON_CODE = params$python_code)",
      "  suppressWarnings(try(suppressPackageStartupMessages(library(legionGOES.downloader)), silent = TRUE))",
      "  suppressWarnings(try(suppressPackageStartupMessages(library(processx)), silent = TRUE))",
      "  suppressWarnings(try(suppressPackageStartupMessages(library(jsonlite)), silent = TRUE))",
      "  sourced <- try_source_helpers()",
      "  if (length(sourced) > 0) {",
      "    log_line('Helper R files loaded: ', length(sourced))",
      "  } else {",
      "    log_line('No helper R files were sourced; trying package namespace functions.')",
      "  }",
      "  get_urls_between_fun <- find_fun('fn_goes_get_urls_between', package = 'legionGOES.downloader')",
      "  get_candidate_fun <- find_fun('fn_goes_get_file_candidate', package = 'legionGOES.downloader')",
      "  download_candidate_fun <- find_fun('fn_goes_download_candidate', package = 'legionGOES.downloader')",
      "  if (is.null(download_candidate_fun)) stop('Function fn_goes_download_candidate() was not found.')",
      "  windows <- params$windows",
      "  candidates_list <- list()",
      "  for (i in seq_len(nrow(windows))) {",
      "    if (identical(windows$type[[i]], 'same_time_daily')) {",
      "      if (is.null(get_candidate_fun)) stop('Function fn_goes_get_file_candidate() was not found.')",
      "      target_now <- windows$target_utc[[i]]",
      "      log_line('Searching target: ', format(target_now, '%Y-%m-%d %H:%M:%S UTC', tz = 'UTC'))",
      "      cand <- get_candidate_fun(position = params$position, product = 'LSTF', time_utc = target_now, rule = params$rule, max_pages = 20)",
      "    } else {",
      "      if (is.null(get_urls_between_fun)) stop('Function fn_goes_get_urls_between() was not found.')",
      "      from_now <- windows$from_utc[[i]]",
      "      to_now <- windows$to_utc[[i]]",
      "      log_line('Searching range: ', format(from_now, '%Y-%m-%d %H:%M:%S UTC', tz = 'UTC'), ' to ', format(to_now, '%Y-%m-%d %H:%M:%S UTC', tz = 'UTC'))",
      "      cand <- get_urls_between_fun(position = params$position, product = 'LSTF', from_utc = from_now, to_utc = to_now, max_pages = 20)",
      "    }",
      "    if (!is.null(cand) && nrow(cand) > 0) candidates_list[[length(candidates_list) + 1L]] <- cand",
      "  }",
      "  if (length(candidates_list) == 0) {",
      "    log_line('No online candidates were found for this selection.')",
      "    saveRDS(character(), keys_file)",
      "    writeLines('done', status_file)",
      "    quit(save = 'no', status = 0)",
      "  }",
      "  candidates <- do.call(rbind, candidates_list)",
      "  candidates <- candidates[!duplicated(candidates$key), , drop = FALSE]",
      "  candidates <- candidates[order(candidates$start_time_utc, candidates$file), , drop = FALSE]",
      "  rownames(candidates) <- NULL",
      "  log_line('Online candidates found: ', nrow(candidates))",
      "  processed_keys <- character()",
      "  for (i in seq_len(nrow(candidates))) {",
      "    log_line('---')",
      "    log_line('Candidate ', i, '/', nrow(candidates), ': ', candidates$file[[i]])",
      "    dl <- download_candidate_fun(candidate = candidates[i, , drop = FALSE], data_raw_dir = params$data_raw_dir, overwrite = FALSE)",
      "    destination <- if ('destination' %in% names(dl)) dl$destination[[1]] else if ('local_path' %in% names(dl)) dl$local_path[[1]] else NA_character_",
      "    if (is.na(destination) || !nzchar(destination) || !file.exists(destination)) {",
      "      log_line('WARNING: local NetCDF was not available after download. Skipping.')",
      "      next",
      "    }",
      "    log_line('Local NetCDF: ', destination)",
      "    log_line('Running local Python pipeline...')",
      "    result <- run_local_python_pipeline_streaming(destination)",
      "    key_now <- extract_key(basename(destination))",
      "    if (!is.na(key_now) && nzchar(key_now)) processed_keys <- c(processed_keys, key_now)",
      "    if (isTRUE(result$success)) {",
      "      log_line('Processing finished successfully for: ', basename(destination))",
      "    } else {",
      "      log_line('Processing finished with errors for: ', basename(destination))",
      "      log_line(result$error %||% 'No error message was returned.')",
      "    }",
      "    saveRDS(unique(processed_keys), keys_file)",
      "  }",
      "  processed_keys <- unique(processed_keys[!is.na(processed_keys) & nzchar(processed_keys)])",
      "  saveRDS(processed_keys, keys_file)",
      "  log_line('Worker finished. Processed keys: ', length(processed_keys))",
      "  writeLines('done', status_file)",
      "}, error = function(e) {",
      "  log_line('ERROR: ', conditionMessage(e))",
      "  saveRDS(character(), keys_file)",
      "  writeLines('error', status_file)",
      "  quit(save = 'no', status = 1)",
      "})"
    )

    script_file <- tempfile(pattern = "time_selection_worker_", fileext = ".R")
    writeLines(script_lines, script_file, useBytes = TRUE)
    normalizePath(script_file, winslash = "/", mustWork = TRUE)
  }

  read_time_worker_log <- function() {
    log_file <- isolate(time_worker_log_file())

    if (is.null(log_file) || !file.exists(log_file)) {
      return(invisible(NULL))
    }

    lines <- tryCatch(
      readLines(log_file, warn = FALSE),
      error = function(e) character()
    )

    last_n <- isolate(time_worker_last_log_n())

    if (length(lines) > last_n) {
      new_lines <- lines[(last_n + 1L):length(lines)]
      old <- isolate(time_selection_logs())
      merged <- c(old, new_lines)

      if (length(merged) > 5000) {
        merged <- tail(merged, 5000)
      }

      time_selection_logs(merged)
      time_send_console("append", new_lines)
      time_worker_last_log_n(length(lines))
    }

    invisible(NULL)
  }

  output$time_selection_panel <- renderUI({
    if (!isTRUE(time_selection_visible())) {
      return(NULL)
    }

    status_now <- time_selection_status()
    action_state_locked <- identical(status_now, "done") || identical(status_now, "running")
    selector_locked <- isTRUE(time_selection_locked()) || action_state_locked
    actions_enabled <- isTRUE(time_selection_locked()) && identical(status_now, "idle")
    action_button_class <- if (identical(status_now, "done") || identical(status_now, "running")) {
      "time-selection-action-done"
    } else if (isTRUE(actions_enabled)) {
      "time-selection-action-ready"
    } else {
      "time-selection-action-disabled"
    }

    hh_choices <- stats::setNames(sprintf("%02d", 0:23), sprintf("%02d", 0:23))
    ms_choices <- stats::setNames(sprintf("%02d", 0:59), sprintf("%02d", 0:59))
    today_utc <- as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))

    div(
      class = "fast-example-backdrop",
      div(
        class = "fast-example-console-panel time-selection-console-panel",
        div(
          class = "fast-example-header",
          div(class = "fast-example-title", "TIME SELECTION"),
          tags$button(
            inputId = "time_selection_close",
            id = "time_selection_close",
            class = "fast-example-close",
            onclick = "if (window.Shiny) { Shiny.setInputValue('time_selection_close', Date.now(), {priority: 'event'}); }",
            HTML("&times;")
          )
        ),
        div(
          class = "fast-example-body time-selection-body",
          div(
            class = "fast-example-description",
            p("Select a UTC time pattern and choose whether to search online and process files, or only use already processed local files. The right menu will show only the activated files.")
          ),
          div(
            class = "time-selection-two-column",
            div(
              class = "time-selection-left-column",
              div(
                class = paste("time-selection-controls", if (isTRUE(selector_locked)) "locked" else ""),
                radioButtons(
                  inputId = "time_goes_position",
                  label = "GOES position",
                  choices = c("EAST", "WEST"),
                  selected = isolate(active_selected_position()),
                  inline = TRUE
                ),
                selectInput(
                  inputId = "time_selection_mode",
                  label = "UTC selection mode",
                  choices = c(
                    "Continuous UTC range" = "continuous_range",
                    "Same UTC time across date range" = "same_time_daily",
                    "Daily UTC time window across date range" = "daily_time_window"
                  ),
                  selected = "continuous_range",
                  width = "100%"
                ),
                conditionalPanel(
                  condition = "input.time_selection_mode == 'continuous_range'",
                  div(
                    style = "display:grid; grid-template-columns: minmax(190px, 1fr) 64px 64px 64px; gap:8px; align-items:end;",
                    dateInput("time_cont_from_date", "From UTC date", value = today_utc),
                    selectInput("time_cont_from_hour", "HH", choices = hh_choices, selected = "00"),
                    selectInput("time_cont_from_minute", "MM", choices = ms_choices, selected = "00"),
                    selectInput("time_cont_from_second", "SS", choices = ms_choices, selected = "00")
                  ),
                  div(
                    style = "display:grid; grid-template-columns: minmax(190px, 1fr) 64px 64px 64px; gap:8px; align-items:end;",
                    dateInput("time_cont_to_date", "To UTC date", value = today_utc),
                    selectInput("time_cont_to_hour", "HH", choices = hh_choices, selected = "23"),
                    selectInput("time_cont_to_minute", "MM", choices = ms_choices, selected = "59"),
                    selectInput("time_cont_to_second", "SS", choices = ms_choices, selected = "59")
                  )
                ),
                conditionalPanel(
                  condition = "input.time_selection_mode == 'same_time_daily'",
                  dateRangeInput("time_same_date_range", "UTC date range", start = today_utc, end = today_utc),
                  div(
                    style = "display:grid; grid-template-columns: 64px 64px 64px minmax(170px, 1fr); gap:8px; align-items:end;",
                    selectInput("time_same_hour", "HH", choices = hh_choices, selected = "12"),
                    selectInput("time_same_minute", "MM", choices = ms_choices, selected = "00"),
                    selectInput("time_same_second", "SS", choices = ms_choices, selected = "00"),
                    selectInput(
                      "time_same_rule",
                      "Time matching rule",
                      choices = c(
                        "Nearest available file" = "nearest",
                        "Exact time only" = "exact",
                        "Before or equal" = "less_equal",
                        "After or equal" = "greater_equal"
                      ),
                      selected = "nearest"
                    )
                  )
                ),
                conditionalPanel(
                  condition = "input.time_selection_mode == 'daily_time_window'",
                  dateRangeInput("time_window_date_range", "UTC date range", start = today_utc, end = today_utc),
                  div(
                    style = "display:grid; grid-template-columns: 64px 64px 64px; gap:8px; align-items:end;",
                    selectInput("time_window_from_hour", "From HH", choices = hh_choices, selected = "00"),
                    selectInput("time_window_from_minute", "From MM", choices = ms_choices, selected = "00"),
                    selectInput("time_window_from_second", "From SS", choices = ms_choices, selected = "00")
                  ),
                  div(
                    style = "display:grid; grid-template-columns: 64px 64px 64px; gap:8px; align-items:end;",
                    selectInput("time_window_to_hour", "To HH", choices = hh_choices, selected = "23"),
                    selectInput("time_window_to_minute", "To MM", choices = ms_choices, selected = "59"),
                    selectInput("time_window_to_second", "To SS", choices = ms_choices, selected = "59")
                  )
                )
              ),
              div(
                class = "time-selection-lock-row",
                actionButton(
                  inputId = "time_selection_lock_toggle",
                  label = if (isTRUE(time_selection_locked())) "🔒 Selection locked" else "🔓 Selection unlocked",
                  class = paste("time-selection-lock-toggle", if (isTRUE(time_selection_locked())) "locked" else "unlocked")
                ),
                div(
                  class = "time-selection-lock-help",
                  textOutput("time_selection_lock_help", inline = TRUE)
                )
              ),
              div(
                class = "fast-example-time-box",
                div(
                  class = "fast-example-time-row",
                  span(class = "fast-example-time-label", "Fixed selection:"),
                  span(class = "fast-example-time-value", textOutput("time_selection_fixed", inline = TRUE))
                )
              )
            ),
            div(
              class = "time-selection-right-column",
              div(
                class = "fast-example-actions-row time-selection-actions-row",
                tags$button(
                  id = "time_online_process",
                  class = paste("fast-example-action", action_button_class),
                  disabled = if (!isTRUE(actions_enabled)) "disabled" else NULL,
                  onclick = "if (window.Shiny) { Shiny.setInputValue('time_online_process', Date.now(), {priority: 'event'}); }",
                  "Search Online, Download and Process Range"
                ),
                tags$button(
                  id = "time_local_processed",
                  class = paste("fast-example-local-action", action_button_class),
                  disabled = if (!isTRUE(actions_enabled)) "disabled" else NULL,
                  onclick = "if (window.Shiny) { Shiny.setInputValue('time_local_processed', Date.now(), {priority: 'event'}); }",
                  "Use Local Processed Files in Selection"
                ),
                tags$button(
                  id = "time_selection_reset",
                  class = paste("fast-example-reset-action", if (identical(status_now, "done") || identical(status_now, "running")) "visible" else ""),
                  onclick = "if (window.Shiny) { Shiny.setInputValue('time_selection_reset', Date.now(), {priority: 'event'}); }",
                  "Reset TIME SELECTION"
                )
              ),
              div(
                class = paste(
                  "time-selection-run-status",
                  if (identical(status_now, "running")) {
                    "running"
                  } else if (identical(status_now, "done")) {
                    "done"
                  } else {
                    "idle"
                  }
                ),
                if (identical(status_now, "running")) {
                  tagList(
                    div(class = "time-selection-spinner"),
                    span("Running: downloading and/or processing the selected files...")
                  )
                } else if (identical(status_now, "done")) {
                  tagList(
                    span(class = "time-selection-done-check", HTML("&#10003;")),
                    span("Done")
                  )
                } else if (isTRUE(time_selection_locked())) {
                  span("Selection locked. The action buttons are ready.")
                } else {
                  span("Close the lock to enable the action buttons.")
                }
              ),
              div(
                id = "time_selection_console_scroll",
                class = "fast-example-console",
                tags$pre(
                  id = "time_selection_console_text",
                  class = "fast-example-console-pre",
                  paste(
                    isolate(time_selection_logs()),
                    collapse = "\n"
                  )
                )
              )
            )
          )
        )
      )
    )
  })

  output$time_selection_fixed <- renderText({
    time_selection_fixed_text()
  })

  output$time_selection_lock_help <- renderText({
    time_selection_lock_help_text()
  })

  observeEvent(input$time_selection_lock_toggle, {
    status_now <- isolate(time_selection_status())

    if (identical(status_now, "running") || identical(status_now, "done")) {
      return(invisible(NULL))
    }

    if (isTRUE(isolate(time_selection_locked()))) {
      time_selection_locked(FALSE)
      time_selection_fixed_text("No time selection fixed yet.")
      time_selection_lock_help_text("Selection is unlocked. Configure the UTC selection, then close the lock to enable the action buttons.")
      time_log("TIME SELECTION unlocked. You can edit the selection again.")
      return(invisible(NULL))
    }

    tryCatch(
      {
        position_now <- toupper(as.character(isolate(input$time_goes_position) %||% "EAST"))
        if (!position_now %in% c("EAST", "WEST")) {
          position_now <- "EAST"
        }

        windows <- build_time_windows_from_inputs()
        mode_now <- as.character(isolate(input$time_selection_mode) %||% "continuous_range")
        rule_now <- as.character(isolate(input$time_same_rule) %||% "nearest")

        fixed_text <- paste(windows$label, collapse = "
")
        help_text <- make_time_selection_explanation(
          position_now = position_now,
          windows = windows,
          mode_now = mode_now,
          rule_now = rule_now
        )

        time_selection_fixed_text(fixed_text)
        time_selection_lock_help_text(help_text)
        time_selection_locked(TRUE)
        time_log("TIME SELECTION locked. Action buttons are now enabled.")
        time_log(help_text)
      },
      error = function(e) {
        time_selection_locked(FALSE)
        time_selection_fixed_text("No time selection fixed yet.")
        time_selection_lock_help_text(paste0("Selection could not be locked: ", conditionMessage(e)))
        time_log("ERROR locking TIME SELECTION: ", conditionMessage(e))
      }
    )
  }, ignoreInit = TRUE)

  # TIME SELECTION console is updated directly in the browser DOM.
  # This avoids Shiny recalculation opacity/freeze effects while long workers run.
  output$time_selection_console <- renderText({
    paste(isolate(time_selection_logs()), collapse = "\n")
  })

  observeEvent(input$time_selection_open, {
    time_selection_visible(TRUE)
    session$onFlushed(
      function() {
        logs <- isolate(time_selection_logs())
        if (length(logs) == 0) {
          logs <- "Legion GOES · TIME SELECTION ready."
        }
        time_send_console("set", logs)
      },
      once = TRUE
    )
  }, ignoreInit = TRUE)

  observeEvent(input$time_selection_close, {
    time_selection_visible(FALSE)
  }, ignoreInit = TRUE)

  observeEvent(input$time_selection_reset, {
    p <- isolate(time_worker_process())

    if (!is.null(p)) {
      alive <- tryCatch(p$is_alive(), error = function(e) FALSE)

      if (isTRUE(alive)) {
        try(p$kill(), silent = TRUE)
      }
    }

    time_worker_process(NULL)
    time_worker_log_file(NULL)
    time_worker_status_file(NULL)
    time_worker_keys_file(NULL)
    time_worker_last_log_n(0L)
    time_worker_position(NULL)

    time_selection_status("idle")
    time_selection_locked(FALSE)
    time_selection_fixed_text("No time selection fixed yet.")
    time_selection_lock_help_text("Selection is unlocked. Configure the UTC selection, then close the lock to enable the action buttons.")
    reset_lines <- c(
      paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] Legion GOES · TIME SELECTION reset."),
      paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] Choose a UTC selection and an action.")
    )
    time_selection_logs(reset_lines)
    time_send_console("set", reset_lines)
  }, ignoreInit = TRUE)

  session$onSessionEnded(function() {
    p <- isolate(time_worker_process())

    if (!is.null(p)) {
      alive <- tryCatch(p$is_alive(), error = function(e) FALSE)

      if (isTRUE(alive)) {
        try(p$kill(), silent = TRUE)
      }
    }
  })

  activate_local_inventory_by_time_selection <- function(source_label) {
    position_now <- toupper(as.character(isolate(input$time_goes_position) %||% "EAST"))
    if (!position_now %in% c("EAST", "WEST")) {
      position_now <- "EAST"
    }

    windows <- build_time_windows_from_inputs()
    rule_now <- as.character(isolate(input$time_same_rule) %||% "nearest")

    fixed_text <- paste(
      paste(windows$label, collapse = "\n"),
      collapse = "\n"
    )

    time_selection_fixed_text(fixed_text)
    time_log("Legion GOES · TIME SELECTION command received.")
    time_log("Selected GOES position: ", position_now)
    time_log("Selection mode: ", as.character(isolate(input$time_selection_mode)))
    time_log("Time windows: ", nrow(windows))
    time_log("Action: ", source_label)

    inv_all <- scan_file_inventory(DATA_DIRS, data_proc_root = DATA_PROC_ROOT)
    inv_position <- filter_inventory_by_position(inv_all, position = position_now)
    selected_keys <- keys_from_inventory_windows(inv_position, windows, rule = rule_now)

    if (length(selected_keys) == 0) {
      time_log("No matching local processed files were found for this selection.")
      time_log("Done ✓")
      active_selected_position(position_now)
      reset_active_selection(
        message = paste0("No matching files for TIME SELECTION / GOES ", position_now)
      )
      time_selection_status("done")
      return(invisible(character()))
    }

    active_selected_position(position_now)
    active_selection_source(source_label)

    inv_selected <- refresh_live_inventory(
      select_latest = FALSE,
      selected_position = position_now,
      selected_keys = selected_keys
    )

    keys <- get_keys_for_inventory(inv_selected)
    time_log("Active files loaded: ", length(keys))
    time_log("First active file: ", format_goes_key_label(keys[[1]]))
    time_log("Last active file: ", format_goes_key_label(keys[[length(keys)]]))
    time_log("Done ✓")

    time_selection_status("done")
    invisible(keys)
  }

  observeEvent(input$time_local_processed, {
    if (!isTRUE(isolate(time_selection_locked()))) {
      time_log("TIME SELECTION is not locked yet. Close the lock before running an action.")
      return(invisible(NULL))
    }

    if (identical(isolate(time_selection_status()), "done")) {
      time_log("TIME SELECTION is locked. Press Reset before using another action.")
      return(invisible(NULL))
    }

    time_selection_status("running")
    time_selection_logs(character())
    time_send_console("clear", character())

    tryCatch(
      {
        activate_local_inventory_by_time_selection(
          source_label = "TIME SELECTION · local processed files only"
        )
      },
      error = function(e) {
        time_log("ERROR: ", conditionMessage(e))
        time_selection_status("done")
      }
    )
  }, ignoreInit = TRUE)

  observeEvent(input$time_online_process, {
    if (!isTRUE(isolate(time_selection_locked()))) {
      time_log("TIME SELECTION is not locked yet. Close the lock before running an action.")
      return(invisible(NULL))
    }

    if (identical(isolate(time_selection_status()), "done")) {
      time_log("TIME SELECTION is locked. Press Reset before using another action.")
      return(invisible(NULL))
    }

    if (identical(isolate(time_selection_status()), "running")) {
      time_log("TIME SELECTION is already running.")
      return(invisible(NULL))
    }

    time_selection_status("running")
    time_selection_logs(character())
    time_send_console("clear", character())
    time_worker_last_log_n(0L)

    tryCatch(
      {
        position_now <- toupper(as.character(isolate(input$time_goes_position) %||% "EAST"))
        if (!position_now %in% c("EAST", "WEST")) {
          position_now <- "EAST"
        }

        windows <- build_time_windows_from_inputs()
        rule_now <- as.character(isolate(input$time_same_rule) %||% "nearest")

        fixed_text <- paste(windows$label, collapse = "\n")
        time_selection_fixed_text(fixed_text)

        time_log("Legion GOES · TIME SELECTION online processing requested.")
        time_log("Selected GOES position: ", position_now)
        time_log("Time windows: ", nrow(windows))
        time_log("This long task will run in a separate R process, so the Shiny menu stays responsive.")
        time_log("Raw destination folder: ", str_folder_path_data_raw)
        time_log("Processed destination folder: ", str_folder_path_data_proc)

        app_file <- tryCatch(
          {
            normalizePath(sys.frame(1)$ofile %||% "", winslash = "/", mustWork = FALSE)
          },
          error = function(e) {
            ""
          }
        )

        app_dir <- if (nzchar(app_file)) {
          dirname(app_file)
        } else {
          getwd()
        }

        log_file <- tempfile(pattern = "time_selection_worker_log_", fileext = ".txt")
        status_file <- tempfile(pattern = "time_selection_worker_status_", fileext = ".txt")
        keys_file <- tempfile(pattern = "time_selection_worker_keys_", fileext = ".rds")
        params_file <- tempfile(pattern = "time_selection_worker_params_", fileext = ".rds")
        script_file <- make_time_worker_rscript()

        writeLines("running", status_file)
        saveRDS(
          list(
            position = position_now,
            windows = windows,
            rule = rule_now,
            data_raw_dir = str_folder_path_data_raw,
            data_proc_dir = str_folder_path_data_proc,
            python_exe = python_exe,
            python_code = python_code,
            app_dir = app_dir,
            log_file = log_file,
            status_file = status_file,
            keys_file = keys_file
          ),
          params_file
        )

        rscript <- file.path(R.home("bin"), "Rscript")
        if (.Platform$OS.type == "windows") {
          rscript_exe <- paste0(rscript, ".exe")
          if (file.exists(rscript_exe)) {
            rscript <- rscript_exe
          }
        }

        if (!file.exists(rscript)) {
          rscript <- "Rscript"
        }

        p <- processx::process$new(
          command = rscript,
          args = c(script_file, params_file),
          stdout = "|",
          stderr = "|",
          cleanup = TRUE
        )

        time_worker_process(p)
        time_worker_log_file(log_file)
        time_worker_status_file(status_file)
        time_worker_keys_file(keys_file)
        time_worker_position(position_now)

        time_log("Background R worker launched.")
        time_log("Worker log file: ", log_file)
        time_log("The interface will read the worker log every 1 second.")
      },
      error = function(e) {
        time_log("ERROR starting TIME SELECTION worker: ", conditionMessage(e))
        time_selection_status("done")
      }
    )
  }, ignoreInit = TRUE)

  observe({
    invalidateLater(1000, session)

    if (!identical(isolate(time_selection_status()), "running")) {
      return()
    }

    p <- time_worker_process()

    if (is.null(p)) {
      return()
    }

    read_time_worker_log()

    out <- tryCatch(
      p$read_output_lines(),
      error = function(e) character()
    )

    err <- tryCatch(
      p$read_error_lines(),
      error = function(e) character()
    )

    if (length(out) > 0) {
      invisible(lapply(out, function(line) time_log(line)))
    }

    if (length(err) > 0) {
      invisible(lapply(err, function(line) time_log("WORKER STDERR: ", line)))
    }

    read_time_worker_log()

    alive <- tryCatch(
      p$is_alive(),
      error = function(e) FALSE
    )

    if (isTRUE(alive)) {
      return()
    }

    out2 <- tryCatch(
      p$read_output_lines(),
      error = function(e) character()
    )

    err2 <- tryCatch(
      p$read_error_lines(),
      error = function(e) character()
    )

    if (length(out2) > 0) {
      invisible(lapply(out2, function(line) time_log(line)))
    }

    if (length(err2) > 0) {
      invisible(lapply(err2, function(line) time_log("WORKER STDERR: ", line)))
    }

    read_time_worker_log()

    exit_status <- tryCatch(
      p$get_exit_status(),
      error = function(e) NA_integer_
    )

    status_file <- isolate(time_worker_status_file())
    status_text <- if (!is.null(status_file) && file.exists(status_file)) {
      paste(readLines(status_file, warn = FALSE), collapse = " ")
    } else {
      "unknown"
    }

    keys_file <- isolate(time_worker_keys_file())
    processed_keys <- if (!is.null(keys_file) && file.exists(keys_file)) {
      tryCatch(readRDS(keys_file), error = function(e) character())
    } else {
      character()
    }

    processed_keys <- unique(as.character(processed_keys))
    processed_keys <- processed_keys[!is.na(processed_keys) & nzchar(processed_keys)]

    time_log("Background R worker finished. Exit status: ", exit_status, " | status: ", status_text)

    if (length(processed_keys) == 0) {
      time_log("No processed keys were returned by the worker.")
      time_selection_status("done")
      time_worker_process(NULL)
      return()
    }

    position_now <- isolate(time_worker_position())
    if (is.null(position_now) || !position_now %in% c("EAST", "WEST")) {
      position_now <- "EAST"
    }

    active_selected_position(position_now)
    active_selection_source("TIME SELECTION · online download/process")

    inv_selected <- refresh_live_inventory(
      select_latest = FALSE,
      selected_position = position_now,
      selected_keys = processed_keys
    )

    keys <- get_keys_for_inventory(inv_selected)

    if (length(keys) > 0) {
      time_log("Active processed files loaded: ", length(keys))
      time_log("First active file: ", format_goes_key_label(keys[[1]]))
      time_log("Last active file: ", format_goes_key_label(keys[[length(keys)]]))
    } else {
      time_log("Processed keys were returned, but no matching files were found in data_proc.")
    }

    time_log("TIME SELECTION workflow finished.")
    time_log("Done ✓")
    time_selection_status("done")
    time_worker_process(NULL)
  })


  fast_example_visible <- reactiveVal(FALSE)
  fast_example_logs <- reactiveVal(character())
  fast_example_status <- reactiveVal("idle")
  fast_example_fixed_utc <- reactiveVal("Not fixed yet.")
  fast_selected_reference_time_utc <- reactiveVal(NULL)
  fast_selected_reference_hour_utc <- reactiveVal(NULL)
  fast_python_process <- reactiveVal(NULL)
  fast_python_json <- reactiveVal(NULL)
  fast_python_nc_file <- reactiveVal(NULL)

  fast_log <- function(...) {
    line <- paste0(...)
    stamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    line_full <- paste0("[", stamp, "] ", line)

    old_logs <- isolate(fast_example_logs())
    new_logs <- c(old_logs, line_full)

    if (length(new_logs) > 5000) {
      new_logs <- tail(new_logs, 5000)
    }

    fast_example_logs(new_logs)

    session$sendCustomMessage(
      type = "fastExampleConsole",
      message = list(
        action = "append",
        lines = list(line_full)
      )
    )

    invisible(NULL)
  }

  fast_try_source_goes_helpers <- function() {
    app_file <- tryCatch(
      {
        normalizePath(sys.frame(1)$ofile %||% "", winslash = "/", mustWork = FALSE)
      },
      error = function(e) {
        ""
      }
    )

    app_dir <- if (nzchar(app_file)) {
      dirname(app_file)
    } else {
      getwd()
    }

    candidate_dirs <- unique(c(
      getwd(),
      file.path(getwd(), "R"),
      file.path(getwd(), "inst", "shiny", "app"),
      app_dir,
      file.path(app_dir, "R"),
      normalizePath(file.path(app_dir, "..", "..", "R"), winslash = "/", mustWork = FALSE),
      normalizePath(file.path(app_dir, "..", "..", "..", "R"), winslash = "/", mustWork = FALSE)
    ))

    candidate_dirs <- candidate_dirs[dir.exists(candidate_dirs)]

    candidate_files <- unique(unlist(lapply(
      candidate_dirs,
      function(d) {
        list.files(
          path = d,
          pattern = "^goes.*\\\\.R$|^goes_core.*\\\\.R$|^fn_lstf.*\\\\.R$",
          full.names = TRUE,
          ignore.case = TRUE
        )
      }
    ), use.names = FALSE))

    if (length(candidate_files) == 0) {
      return(character())
    }

    sourced <- character()

    for (f in candidate_files) {
      ok <- tryCatch(
        {
          source(f, local = FALSE)
          TRUE
        },
        error = function(e) {
          fast_log("No se pudo cargar ", basename(f), ": ", conditionMessage(e))
          FALSE
        }
      )

      if (isTRUE(ok)) {
        sourced <- c(sourced, f)
      }
    }

    sourced
  }


  fast_find_function <- function(function_name, package = NULL) {
    if (exists(function_name, mode = "function", inherits = TRUE)) {
      return(get(function_name, mode = "function", inherits = TRUE))
    }

    if (!is.null(package) && requireNamespace(package, quietly = TRUE)) {
      ns <- asNamespace(package)

      if (exists(function_name, envir = ns, mode = "function", inherits = FALSE)) {
        return(get(function_name, envir = ns, mode = "function", inherits = FALSE))
      }
    }

    NULL
  }

  output$fast_example_panel <- renderUI({
    if (!isTRUE(fast_example_visible())) {
      return(NULL)
    }

    div(
      class = "fast-example-backdrop",
      div(
        class = "fast-example-console-panel",

        div(
          class = "fast-example-header",
          div(class = "fast-example-title", "FASTER EXAMPLE"),
          actionButton(
            inputId = "fast_example_close",
            label = HTML("&times;"),
            class = "fast-example-close"
          )
        ),

        div(
          class = "fast-example-body",

          div(
            class = "fast-example-description",
            tags$strong("Legion GOES · Faster example"),
            tags$p(
              "This action searches the latest available ABI-L2-LSTF NetCDF file online for the selected GOES position, downloads it into data_raw, and then runs the local Python LSTF pipeline into data_proc."
            ),
            tags$p(
              "The console below reports the selected position, UTC reference time, search hour, download status, Python script, and processing result."
            )
          ),

          radioButtons(
            inputId = "fast_goes_position",
            label = "GOES position for FASTER EXAMPLE",
            choices = c("EAST", "WEST"),
            selected = "EAST",
            inline = TRUE
          ),

          div(
            class = "fast-example-time-box",
            div(
              class = "fast-example-time-row",
              span(class = "fast-example-time-label", "Current UTC time:"),
              span(class = "fast-example-time-value", textOutput("fast_current_utc", inline = TRUE))
            ),
            div(
              class = "fast-example-time-row",
              span(class = "fast-example-time-label", "Fixed UTC reference time:"),
              span(class = "fast-example-time-value", textOutput("fast_fixed_utc", inline = TRUE))
            )
          ),

          div(
            class = "fast-example-actions-row",

            tags$button(
              id = "fast_download_process_last",
              type = "button",
              class = "fast-example-action",
              onclick = "if (window.Shiny) { Shiny.setInputValue('fast_download_process_last', Date.now(), {priority: 'event'}); }",
              "Download and Process LAST file Online"
            ),

            tags$button(
              id = "fast_use_existing_processed",
              type = "button",
              class = "fast-example-local-action",
              onclick = "if (window.Shiny) { Shiny.setInputValue('fast_use_existing_processed', Date.now(), {priority: 'event'}); }",
              "Use Local Processed Files"
            ),

            tags$button(
              id = "fast_example_reset",
              type = "button",
              class = "fast-example-reset-action",
              onclick = "if (window.Shiny) { Shiny.setInputValue('fast_example_reset', Date.now(), {priority: 'event'}); }",
              "Reset FASTER EXAMPLE"
            )
          ),

          div(
            class = "fast-example-description",
            tags$p(
              tags$strong("Button 1: "),
              "download and process the latest online ABI-L2-LSTF NetCDF file for the selected GOES position."
            ),
            tags$p(
              tags$strong("Button 2: "),
              "do not download anything. Rescan data_proc and load the already processed PNG, Plotly and table files for the selected GOES position."
            )
          ),

          div(
            id = "fast_example_console_scroll",
            class = "fast-example-console",
            tags$pre(
              id = "fast_example_console_text",
              class = "fast-example-console-pre",
              paste(
                "Legion GOES · FASTER EXAMPLE ready.",
                "Default position: EAST.",
                "Choose GOES EAST or WEST, then press the blue button to download/process online, or the purple button to use local processed files.",
                sep = "\n"
              )
            )
          )
        )
      )
    )
  })

  observe({
    session$sendCustomMessage(
      type = "fastExampleButtonStatus",
      message = list(status = fast_example_status())
    )
  })

  output$fast_current_utc <- renderText({
    invalidateLater(1000, session)
    format(as.POSIXct(Sys.time(), tz = "UTC"), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
  })

  output$fast_fixed_utc <- renderText({
    fast_example_fixed_utc()
  })

  fast_send_full_console <- function() {
    logs <- isolate(fast_example_logs())

    if (length(logs) == 0) {
      logs <- c(
        "Legion GOES · FASTER EXAMPLE ready.",
        "Default position: EAST.",
        "Choose GOES EAST or WEST, then press the blue button to download/process online, or the purple button to use local processed files."
      )
    }

    session$sendCustomMessage(
      type = "fastExampleConsole",
      message = list(
        action = "set",
        lines = as.list(logs)
      )
    )

    session$sendCustomMessage(
      type = "fastExampleButtonStatus",
      message = list(status = isolate(fast_example_status()))
    )
  }

  observeEvent(input$fast_example_open, {
    fast_example_visible(TRUE)

    session$onFlushed(
      function() {
        fast_send_full_console()
      },
      once = TRUE
    )
  }, ignoreInit = TRUE)

  observeEvent(input$fast_example_close, {
    if (isTRUE(fast_example_status() == "running")) {
      fast_log("Panel hidden. The process continues running in the background.")
    }

    fast_example_visible(FALSE)
  }, ignoreInit = TRUE)

  observeEvent(input$fast_example_reset, {
    current_process <- isolate(fast_python_process())

    if (!is.null(current_process) && current_process$is_alive()) {
      fast_log("Reset is disabled while the Python process is still running.")
      return(invisible(NULL))
    }

    fast_python_process(NULL)
    fast_python_json(NULL)
    fast_python_nc_file(NULL)
    fast_selected_reference_time_utc(NULL)
    fast_selected_reference_hour_utc(NULL)
    fast_example_status("idle")
    fast_example_fixed_utc("Not fixed yet.")

    welcome_logs <- c(
      "Legion GOES · FASTER EXAMPLE reset.",
      "Choose GOES EAST or WEST, then press one of the action buttons.",
      "No new action will run until you explicitly choose it."
    )

    fast_example_logs(welcome_logs)

    session$sendCustomMessage(
      type = "fastExampleConsole",
      message = list(action = "set", lines = as.list(welcome_logs))
    )

    session$sendCustomMessage(
      type = "fastExampleButtonStatus",
      message = list(status = "idle")
    )
  }, ignoreInit = TRUE)

  fast_start_download_process_last <- function() {
    current_process <- isolate(fast_python_process())

    if (!is.null(current_process) && current_process$is_alive()) {
      fast_log("A Python process is already running. Wait until it finishes or restart the app.")
      return(invisible(NULL))
    }

    fast_example_status("running")

    position_now <- toupper(as.character(isolate(input$fast_goes_position) %||% "EAST"))
    if (!position_now %in% c("EAST", "WEST")) {
      position_now <- "EAST"
    }

    active_selected_position(position_now)
    active_selection_source("Online latest file download/process")

    reference_time_utc <- isolate(fast_selected_reference_time_utc())

    if (is.null(reference_time_utc) || is.na(reference_time_utc)) {
      reference_time_utc <- as.POSIXct(Sys.time(), tz = "UTC")
      fast_selected_reference_time_utc(reference_time_utc)
    }

    reference_hour_utc <- isolate(fast_selected_reference_hour_utc())

    if (is.null(reference_hour_utc) || is.na(reference_hour_utc)) {
      reference_hour_utc <- as.POSIXct(
        format(reference_time_utc, "%Y-%m-%d %H:00:00", tz = "UTC"),
        tz = "UTC"
      )
      fast_selected_reference_hour_utc(reference_hour_utc)
    }

    fast_log("Legion GOES · Starting FASTER EXAMPLE.")
    fast_log("Product: LSTF")
    fast_log("Selected GOES position: ", position_now)
    fast_log("UTC reference time: ", format(reference_time_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"))
    fast_log("UTC search hour: ", format(reference_hour_utc, "%Y-%m-%d %H:00:00 UTC", tz = "UTC"))
    fast_log("Lookback window: 72 hours")
    fast_log("Selection rule: latest online LSTF file with start time <= UTC reference time")
    fast_log("Raw destination folder: ", str_folder_path_data_raw)
    fast_log("Processed destination folder: ", str_folder_path_data_proc)
    fast_log("Python exe: ", python_exe)
    fast_log("Python code: ", python_code)

    fast_log("Searching for available GOES functions...")
    sourced <- fast_try_source_goes_helpers()

    if (length(sourced) > 0) {
      fast_log("Auxiliary files loaded:")
      invisible(lapply(sourced, function(f) fast_log("  - ", normalizePath(f, winslash = "/", mustWork = FALSE))))
    } else {
      fast_log("No auxiliary files found to load. Functions already available in memory or namespace will be used.")
    }

    download_latest_fun <- fast_find_function(
      function_name = "fn_goes_download_latest_file",
      package = "legionGOES.downloader"
    )

    if (is.null(download_latest_fun)) {
      fast_log("ERROR: function fn_goes_download_latest_file() was not found.")
      fast_log("Make sure it is exported, loaded with source(), or available in legionGOES.downloader.")
      fast_example_status("idle")
      return(invisible(NULL))
    }

    fast_log("Searching and downloading the latest available online file...")

    out <- tryCatch(
      {
        download_latest_fun(
          position = position_now,
          product = "LSTF",
          data_raw_dir = str_folder_path_data_raw,
          time_utc = reference_time_utc,
          lookback_hours = 72,
          max_pages = 20,
          overwrite = FALSE
        )
      },
      error = function(e) {
        fast_log("ERROR during search/download: ", conditionMessage(e))
        NULL
      }
    )

    if (is.null(out) || nrow(out) == 0) {
      fast_log("No file was obtained.")
      fast_example_status("idle")
      return(invisible(NULL))
    }

    fast_log("Selected online file for GOES ", position_now, ":")
    fast_log("  Satellite: ", out$satellite[[1]])
    fast_log("  Bucket: ", out$bucket[[1]])
    fast_log("  Product: ", out$product_code[[1]])
    fast_log("  Start UTC: ", format(out$start_time_utc[[1]], "%Y-%m-%d %H:%M:%S", tz = "UTC"))
    fast_log("  File: ", out$file[[1]])

    destination <- if ("destination" %in% names(out)) {
      out$destination[[1]]
    } else if ("local_path" %in% names(out)) {
      out$local_path[[1]]
    } else {
      NA_character_
    }

    downloaded <- if ("downloaded" %in% names(out)) {
      isTRUE(out$downloaded[[1]])
    } else {
      !is.na(destination) && file.exists(destination)
    }

    already_exists <- if ("already_exists" %in% names(out)) {
      isTRUE(out$already_exists[[1]])
    } else {
      FALSE
    }

    if (isTRUE(already_exists)) {
      fast_log("Download result: the file already existed locally.")
    } else if (isTRUE(downloaded)) {
      fast_log("Download result: download completed.")
    } else {
      fast_log("Download result: the download could not be confirmed.")
    }

    if (is.na(destination) || !nzchar(destination) || !file.exists(destination)) {
      fast_log("ERROR: there is no valid local NetCDF file to process.")
      fast_example_status("idle")
      return(invisible(NULL))
    }

    destination <- normalizePath(destination, winslash = "/", mustWork = TRUE)
    fast_log("Local NetCDF path: ", destination)

    if (!requireNamespace("processx", quietly = TRUE)) {
      fast_log("ERROR: package processx is missing.")
      fast_example_status("idle")
      return(invisible(NULL))
    }

    if (!requireNamespace("jsonlite", quietly = TRUE)) {
      fast_log("ERROR: package jsonlite is missing.")
      fast_example_status("idle")
      return(invisible(NULL))
    }

    python_exe_norm <- tryCatch(
      normalizePath(python_exe, winslash = "/", mustWork = TRUE),
      error = function(e) NA_character_
    )

    python_code_norm <- tryCatch(
      normalizePath(python_code, winslash = "/", mustWork = TRUE),
      error = function(e) NA_character_
    )

    if (is.na(python_exe_norm) || !file.exists(python_exe_norm)) {
      fast_log("ERROR: Python executable does not exist: ", python_exe)
      fast_example_status("idle")
      return(invisible(NULL))
    }

    if (is.na(python_code_norm) || !dir.exists(python_code_norm)) {
      fast_log("ERROR: python_code does not exist: ", python_code)
      fast_example_status("idle")
      return(invisible(NULL))
    }

    python_script_dir <- file.path(python_code_norm, "zzz_R_run")
    python_script <- file.path(python_script_dir, "run_lstf_pipeline.py")

    if (!dir.exists(python_script_dir)) {
      fast_log("ERROR: Python script folder does not exist: ", python_script_dir)
      fast_example_status("idle")
      return(invisible(NULL))
    }

    if (!file.exists(python_script)) {
      fast_log("ERROR: local Python script does not exist: ", python_script)
      fast_example_status("idle")
      return(invisible(NULL))
    }

    if (!dir.exists(file.path(python_code_norm, "legion_goes"))) {
      fast_log("ERROR: missing legion_goes folder inside python_code: ", python_code_norm)
      fast_example_status("idle")
      return(invisible(NULL))
    }

    dir.create(str_folder_path_data_proc, recursive = TRUE, showWarnings = FALSE)

    json_out <- tempfile(
      pattern = "lstf_pipeline_manifest_",
      fileext = ".json"
    )

    fast_log("")
    fast_log("Starting LSTF processing with the local Python file.")
    fast_log("Script: ", python_script)
    fast_log("JSON out: ", json_out)

    p <- tryCatch(
      {
        processx::process$new(
          command = python_exe_norm,
          args = c(
            "-u",
            python_script,
            "--nc-path", destination,
            "--data-proc-dir", str_folder_path_data_proc,
            "--json-out", json_out,
            "--overwrite", "false"
          ),
          wd = python_script_dir,
          env = c(
            PYTHONUNBUFFERED = "1",
            PYTHONPATH = python_code_norm,
            PATH = paste(
              dirname(python_exe_norm),
              file.path(dirname(python_exe_norm), "Scripts"),
              Sys.getenv("PATH"),
              sep = .Platform$path.sep
            )
          ),
          stdout = "|",
          stderr = "|",
          cleanup = TRUE
        )
      },
      error = function(e) {
        fast_log("ERROR starting Python process: ", conditionMessage(e))
        NULL
      }
    )

    if (is.null(p)) {
      fast_example_status("idle")
      return(invisible(NULL))
    }

    fast_python_process(p)
    fast_python_json(json_out)
    fast_python_nc_file(destination)

    fast_log("Python process started. The console will update while it runs.")
    fast_example_status("running")
  }

  fast_use_existing_processed_files <- function() {
    current_process <- isolate(fast_python_process())

    if (!is.null(current_process) && current_process$is_alive()) {
      fast_log("A Python process is already running. Wait until it finishes before changing the local processed selection.")
      return(invisible(NULL))
    }

    position_now <- toupper(as.character(isolate(input$fast_goes_position) %||% "EAST"))
    if (!position_now %in% c("EAST", "WEST")) {
      position_now <- "EAST"
    }

    active_selected_position(position_now)
    active_selection_source("Local processed files only")

    reference_time_utc <- as.POSIXct(Sys.time(), tz = "UTC")

    fast_example_status("running")
    fast_log("Legion GOES · Using local processed files only.")
    fast_log("Selected GOES position: ", position_now)
    fast_log("UTC reference time: ", format(reference_time_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"))
    fast_log("Mode: local processed files. No online download will be attempted.")
    fast_log("Scanned folder: ", DATA_PROC_ROOT)

    inv_position <- refresh_live_inventory(
      select_latest = TRUE,
      selected_position = position_now
    )

    keys <- get_keys_for_inventory(inv_position)

    if (length(keys) == 0) {
      fast_log("No local processed LSTF files were found for GOES ", position_now, ".")
      fast_log("Check that data_proc contains processed PNG/HTML/CSV/JSON files whose names or paths include EAST/WEST, G16/G19 or G17/G18.")
      fast_example_status("idle")
      return(invisible(NULL))
    }

    fast_log("Local processed files loaded for GOES ", position_now, ".")
    fast_log("Available processed files for this position: ", length(keys))
    fast_log("First available file: ", format_goes_key_label(keys[[1]]))
    fast_log("Last available file: ", format_goes_key_label(keys[[length(keys)]]))
    fast_log("Selected file: ", format_goes_key_label(keys[[length(keys)]]))
    fast_log("The map, PNG layer, Plotly panels and tables now use the selected processed file list.")

    fast_example_status("done")
    invisible(inv_position)
  }

  observeEvent(input$fast_goes_position, {
    if (identical(isolate(fast_example_status()), "done")) {
      fast_log("FASTER EXAMPLE is locked. Press Reset before changing the selected GOES position.")
      return(invisible(NULL))
    }

    current_process <- isolate(fast_python_process())

    if (!is.null(current_process) && current_process$is_alive()) {
      fast_log("GOES position changed, but a Python process is running. The active data selection will remain unchanged until the process finishes.")
      return(invisible(NULL))
    }

    position_now <- toupper(as.character(input$fast_goes_position %||% "EAST"))

    if (!position_now %in% c("EAST", "WEST")) {
      position_now <- "EAST"
    }

    active_selected_position(position_now)
    reset_active_selection(
      message = paste0("GOES ", position_now, " selected. Choose a FASTER EXAMPLE action to load files.")
    )

    fast_log("GOES position set to ", position_now, ". No files were loaded yet; choose one of the two FASTER EXAMPLE buttons.")
  }, ignoreInit = TRUE)

  observeEvent(input$fast_use_existing_processed, {
    if (identical(isolate(fast_example_status()), "done")) {
      fast_log("FASTER EXAMPLE is locked. Press Reset before using another action.")
      return(invisible(NULL))
    }

    current_process <- isolate(fast_python_process())

    if (!is.null(current_process) && current_process$is_alive()) {
      fast_log("A Python process is already running. Wait until it finishes before using local processed files.")
      return(invisible(NULL))
    }

    fast_example_status("running")
    fast_example_logs(character())

    session$sendCustomMessage(
      type = "fastExampleConsole",
      message = list(action = "clear", lines = list())
    )

    selected_position_now <- toupper(as.character(isolate(input$fast_goes_position) %||% "EAST"))
    if (!selected_position_now %in% c("EAST", "WEST")) {
      selected_position_now <- "EAST"
    }

    active_selected_position(selected_position_now)
    active_selection_source("Local processed files only")

    local_reference_time_utc <- as.POSIXct(Sys.time(), tz = "UTC")
    fast_example_fixed_utc(paste0(
      format(local_reference_time_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"),
      " | local processed files mode"
    ))

    fast_log("Legion GOES · Command received. Loading local processed files...")
    fast_log("Selected GOES position: ", selected_position_now)
    fast_log("Fixed UTC reference time: ", format(local_reference_time_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"))

    session$onFlushed(
      function() {
        fast_use_existing_processed_files()
      },
      once = TRUE
    )
  }, ignoreInit = TRUE)

  observeEvent(input$fast_download_process_last, {
    if (identical(isolate(fast_example_status()), "done")) {
      fast_log("FASTER EXAMPLE is locked. Press Reset before starting another download/process action.")
      return(invisible(NULL))
    }

    current_process <- isolate(fast_python_process())

    if (!is.null(current_process) && current_process$is_alive()) {
      fast_log("A Python process is already running. Wait until it finishes or restart the app.")
      return(invisible(NULL))
    }

    fast_example_status("running")
    fast_example_logs(character())

    session$sendCustomMessage(
      type = "fastExampleConsole",
      message = list(action = "clear", lines = list())
    )

    selected_position_now <- toupper(as.character(isolate(input$fast_goes_position) %||% "EAST"))
    if (!selected_position_now %in% c("EAST", "WEST")) {
      selected_position_now <- "EAST"
    }

    active_selected_position(selected_position_now)
    active_selection_source("Online latest file download/process")

    selected_reference_time_utc <- as.POSIXct(Sys.time(), tz = "UTC")
    selected_reference_hour_utc <- as.POSIXct(
      format(selected_reference_time_utc, "%Y-%m-%d %H:00:00", tz = "UTC"),
      tz = "UTC"
    )

    fast_selected_reference_time_utc(selected_reference_time_utc)
    fast_selected_reference_hour_utc(selected_reference_hour_utc)

    fast_example_fixed_utc(paste0(
      format(selected_reference_time_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"),
      " | search hour: ",
      format(selected_reference_hour_utc, "%Y-%m-%d %H:00:00 UTC", tz = "UTC")
    ))

    fast_log("Legion GOES · Command received. Preparing download/processing...")
    fast_log("Selected GOES position: ", selected_position_now)
    fast_log("Selected UTC reference time: ", format(selected_reference_time_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"))
    fast_log("Selected UTC search hour: ", format(selected_reference_hour_utc, "%Y-%m-%d %H:00:00 UTC", tz = "UTC"))

    session$onFlushed(
      function() {
        fast_start_download_process_last()
      },
      once = TRUE
    )
  }, ignoreInit = TRUE)

  observe({
    invalidateLater(500, session)

    p <- fast_python_process()

    if (is.null(p)) {
      return(invisible(NULL))
    }

    out <- tryCatch(
      p$read_output_lines(),
      error = function(e) {
        fast_log("ERROR reading Python stdout: ", conditionMessage(e))
        character()
      }
    )

    err <- tryCatch(
      p$read_error_lines(),
      error = function(e) {
        fast_log("ERROR reading Python stderr: ", conditionMessage(e))
        character()
      }
    )

    if (length(out) > 0) {
      invisible(lapply(out, fast_log))
    }

    if (length(err) > 0) {
      invisible(lapply(err, function(line) fast_log("STDERR: ", line)))
    }

    still_alive <- tryCatch(
      p$is_alive(),
      error = function(e) {
        fast_log("ERROR checking Python process status: ", conditionMessage(e))
        FALSE
      }
    )

    if (isTRUE(still_alive)) {
      return(invisible(NULL))
    }

    out2 <- tryCatch(
      p$read_output_lines(),
      error = function(e) character()
    )

    err2 <- tryCatch(
      p$read_error_lines(),
      error = function(e) character()
    )

    if (length(out2) > 0) {
      invisible(lapply(out2, fast_log))
    }

    if (length(err2) > 0) {
      invisible(lapply(err2, function(line) fast_log("STDERR: ", line)))
    }

    process_status <- tryCatch(
      p$get_exit_status(),
      error = function(e) {
        fast_log("ERROR getting Python exit status: ", conditionMessage(e))
        NA_integer_
      }
    )
    json_out <- fast_python_json()

    fast_log("Python process finished with status: ", process_status)

    manifest <- NULL

    if (!is.null(json_out) && file.exists(json_out)) {
      manifest <- tryCatch(
        {
          jsonlite::fromJSON(json_out, simplifyVector = FALSE)
        },
        error = function(e) {
          fast_log("ERROR reading JSON manifest: ", conditionMessage(e))
          NULL
        }
      )
    } else {
      fast_log("ERROR: Python did not create the output JSON.")
    }

    if (!is.null(manifest)) {
      if (isTRUE(manifest$success)) {
        fast_log("SUCCESS: ", manifest$status %||% "ok")
      } else {
        fast_log("FAILED: ", manifest$status %||% "unknown")
        fast_log(manifest$error %||% "No Python error message.")
      }

      if (!is.null(manifest$manifest_path)) {
        fast_log("Manifest path: ", manifest$manifest_path)
      }

      if (!is.null(manifest$pipeline_log_path)) {
        fast_log("Pipeline log: ", manifest$pipeline_log_path)
      }

      if (!is.null(manifest$error_log_path)) {
        fast_log("Error log: ", manifest$error_log_path)
      }
    }

    processed_nc_file <- fast_python_nc_file()
    processed_key <- if (!is.null(processed_nc_file) && !is.na(processed_nc_file) && nzchar(processed_nc_file)) {
      extract_goes_key(basename(processed_nc_file))
    } else {
      NA_character_
    }

    fast_log("Rescanning data_proc to activate only the processed frame...")

    if (!is.na(processed_key) && nzchar(processed_key)) {
      fast_log("Active processed frame key: ", processed_key)

      inv_after_process <- refresh_live_inventory(
        select_latest = TRUE,
        selected_position = isolate(input$fast_goes_position) %||% NULL,
        selected_key = processed_key
      )

      if (is.null(inv_after_process) || nrow(inv_after_process) == 0) {
        fast_log("WARNING: No processed PNG/Plotly/table assets were found for the active frame key.")
        fast_log("The right menu will remain empty until matching processed files exist in data_proc.")
      } else {
        fast_log("Active assets loaded for this processed frame only: ", nrow(inv_after_process))
      }
    } else {
      fast_log("WARNING: Could not detect the GOES frame key from the processed NetCDF filename.")
      fast_log("The app will not load all local files automatically. Use 'Use Local Processed Files' if you want to browse local processed data.")
      reset_active_selection(
        message = "Processing finished, but the active frame key could not be detected. Use Local Processed Files to browse data_proc."
      )
    }

    fast_python_process(NULL)
    fast_python_json(NULL)
    fast_python_nc_file(NULL)

    fast_log("FASTER EXAMPLE finished.")
    fast_example_status("done")
  })

  png_autoplay <- reactiveVal(FALSE)
  png_autoplay_wait_first_tick <- reactiveVal(TRUE)

  active_file_inventory <- reactive({
    active_choices_inventory()
  })

  png_keys_available <- reactive({
    keys <- get_keys_for_inventory(active_choices_inventory())
    keys <- keys[!is.na(keys) & nzchar(keys)]
    keys
  })

  png_current_index <- reactive({
    keys <- png_keys_available()

    if (length(keys) == 0) {
      return(NA_integer_)
    }

    current_key <- input$png_key
    idx <- match(current_key, keys)

    if (is.na(idx)) {
      return(1L)
    }

    idx
  })

  current_product <- reactive({
    key <- input$png_key

    if (is.null(key) || is.na(key) || !nzchar(key)) {
      return("Product")
    }

    inv <- active_file_inventory()
    x <- inv[inv$key == key, , drop = FALSE]
    products <- unique(x$product[!is.na(x$product) & nzchar(x$product)])

    if (length(products) == 0) {
      return("Product")
    }

    products[1]
  })

  set_png_index <- function(index) {
    keys <- png_keys_available()

    if (length(keys) == 0) {
      return(invisible(NULL))
    }

    index <- max(1L, min(length(keys), as.integer(index)))

    updateSelectInput(
      session = session,
      inputId = "png_key",
      selected = keys[index]
    )

    invisible(NULL)
  }

  move_png_index <- function(step, loop = isTRUE(input$png_loop), stop_at_edge = FALSE) {
    keys <- png_keys_available()

    if (length(keys) == 0) {
      return(invisible(FALSE))
    }

    idx <- png_current_index()

    if (is.na(idx)) {
      idx <- 1L
    }

    next_idx <- idx + step
    reached_edge <- FALSE

    if (next_idx < 1L) {
      if (isTRUE(loop)) {
        next_idx <- length(keys)
      } else {
        next_idx <- 1L
        reached_edge <- TRUE
      }
    }

    if (next_idx > length(keys)) {
      if (isTRUE(loop)) {
        next_idx <- 1L
      } else {
        next_idx <- length(keys)
        reached_edge <- TRUE
      }
    }

    set_png_index(next_idx)

    if (isTRUE(stop_at_edge) && isTRUE(reached_edge)) {
      png_autoplay(FALSE)
    }

    invisible(!reached_edge)
  }

  observeEvent(input$png_first, {
    png_autoplay(FALSE)
    set_png_index(1L)
  }, ignoreInit = TRUE)

  observeEvent(input$png_previous, {
    png_autoplay(FALSE)
    move_png_index(-1L, loop = isTRUE(input$png_loop))
  }, ignoreInit = TRUE)

  observeEvent(input$png_next, {
    png_autoplay(FALSE)
    move_png_index(1L, loop = isTRUE(input$png_loop))
  }, ignoreInit = TRUE)

  observeEvent(input$png_last, {
    png_autoplay(FALSE)
    keys <- png_keys_available()
    set_png_index(length(keys))
  }, ignoreInit = TRUE)

  observeEvent(input$png_play, {
    png_autoplay_wait_first_tick(TRUE)
    png_autoplay(TRUE)
  }, ignoreInit = TRUE)

  observeEvent(input$png_pause, {
    png_autoplay(FALSE)
  }, ignoreInit = TRUE)

  observe({
    if (!isTRUE(png_autoplay())) {
      return()
    }

    delay_seconds <- input$png_play_delay

    if (is.null(delay_seconds) || is.na(delay_seconds)) {
      delay_seconds <- 1
    }

    delay_seconds <- max(0.1, delay_seconds)
    delay_ms <- as.integer(delay_seconds * 1000)

    invalidateLater(delay_ms, session)

    isolate({
      if (isTRUE(png_autoplay_wait_first_tick())) {
        png_autoplay_wait_first_tick(FALSE)
        return()
      }

      move_png_index(
        step = 1L,
        loop = isTRUE(input$png_loop),
        stop_at_edge = TRUE
      )
    })
  })

  png_wgs84_path <- reactive({
    get_png_path(
      inventory = active_file_inventory(),
      key = input$png_key,
      crs = "wgs84"
    )
  })

  png_mercator_path <- reactive({
    get_png_path(
      inventory = active_file_inventory(),
      key = input$png_key,
      crs = "mercator"
    )
  })

  png_layers <- reactive({
    list(
      list(
        id = "lstf",
        label = current_product(),
        group = "png_lstf",
        layer_id = "png_lstf_current",
        pane = "raster",
        visible = TRUE,
        continuous = isTRUE(input$png_continuo),
        resource_prefix = PNG_RESOURCE_PREFIX,

        wgs84_path = png_wgs84_path(),
        mercator_path = png_mercator_path(),

        wgs84_bounds = list(
          c(-90, -180),
          c(90, 180)
        ),

        mercator_bounds = list(
          c(-85.05112878, -180),
          c(85.05112878, 180)
        )
      )
    )
  })

  pngOverlayServer(
    id = "png_layer",
    map = map,
    layers = png_layers,
    default_resource_prefix = PNG_RESOURCE_PREFIX
  )

  output$zocalo_info <- renderUI({
    keys <- png_keys_available()
    n_frames <- length(keys)
    idx <- png_current_index()

    if (length(keys) == 0 || is.na(idx)) {
      return("No frames available")
    }

    digits <- nchar(as.character(n_frames))

    frame_txt <- paste0(
      sprintf(paste0("%0", digits, "d"), idx),
      "/",
      sprintf(paste0("%0", digits, "d"), n_frames)
    )

    tagList(
      strong("Product: "), current_product(),
      " | ",
      strong("Image: "), format_goes_key_label(input$png_key),
      " | ",
      strong("Frame: "), frame_txt
    )
  })

  floating_panel_ui <- function(panel_id, title, content, left, top, width, height, close_input = NULL) {
    close_button <- if (!is.null(close_input) && nzchar(close_input)) {
      tags$button(
        class = "map-floating-panel-close",
        `data-close-input` = close_input,
        title = "Cerrar",
        HTML("&times;")
      )
    } else {
      NULL
    }

    div(
      id = panel_id,
      class = "map-floating-panel draggable-resizable-panel",
      style = paste0(
        "left:", left, ";",
        "top:", top, ";",
        "width:", width, ";",
        "height:", height, ";"
      ),
      `data-default-left` = left,
      `data-default-top` = top,
      `data-default-width` = width,
      `data-default-height` = height,
      div(
        class = "map-floating-panel-title",
        span(class = "map-floating-panel-title-text", title),
        close_button
      ),
      div(class = "map-floating-panel-content", content)
    )
  }

  plot_host_ui <- function(host_id) {
    div(
      id = host_id,
      class = "stable-plot-js-host",
      div(
        class = "stable-plot-empty",
        "Waiting for chart..."
      )
    )
  }

  plot_panel_ui <- function(panel_id, title, host_id, left, top, width, height, close_input) {
    floating_panel_ui(
      panel_id = panel_id,
      title = title,
      content = plot_host_ui(host_id),
      left = left,
      top = top,
      width = width,
      height = height,
      close_input = close_input
    )
  }

  get_plot_asset <- function(html_type, png_type) {
    html_path <- get_asset_path(
      inventory = active_file_inventory(),
      key = input$png_key,
      asset_type = html_type,
      product = current_product()
    )

    png_path <- get_asset_path(
      inventory = active_file_inventory(),
      key = input$png_key,
      asset_type = png_type,
      product = current_product()
    )

    if (!is.null(html_path) && file.exists(html_path)) {
      return(list(
        url = path_to_resource_url(html_path),
        kind = "html"
      ))
    }

    if (!is.null(png_path) && file.exists(png_path)) {
      return(list(
        url = path_to_resource_url(png_path),
        kind = "png"
      ))
    }

    list(
      url = "",
      kind = "html"
    )
  }

  send_plot_update <- function(host_id, asset, title) {
    if (is.null(asset)) {
      asset <- list(
        url = "",
        kind = "html"
      )
    }

    session$sendCustomMessage(
      type = "updateStablePlotPanel",
      message = list(
        host_id = host_id,
        url = asset$url,
        kind = asset$kind,
        empty = paste0("Could not find ", title, " for this frame.")
      )
    )

    invisible(NULL)
  }

  observe({
    input$png_key

    show_histogram_now <- isTRUE(input$show_histogram)
    show_boxplot_now <- isTRUE(input$show_boxplot)
    show_stats_sheet_now <- isTRUE(input$show_stats_sheet)

    histogram_asset <- get_plot_asset(
      html_type = "histogram_html",
      png_type = "histogram_png"
    )

    boxplot_asset <- get_plot_asset(
      html_type = "boxplot_html",
      png_type = "boxplot_png"
    )

    session$onFlushed(
      function() {
        if (show_histogram_now) {
          send_plot_update(
            host_id = "floating_histogram_plot_host",
            asset = histogram_asset,
            title = "Histogram"
          )
        }

        if (show_boxplot_now) {
          send_plot_update(
            host_id = "floating_boxplot_plot_host",
            asset = boxplot_asset,
            title = "Boxplot"
          )
        }

        if (show_stats_sheet_now) {
          send_plot_update(
            host_id = "stats_sheet_histogram_plot_host",
            asset = histogram_asset,
            title = "Histogram"
          )

          send_plot_update(
            host_id = "stats_sheet_boxplot_plot_host",
            asset = boxplot_asset,
            title = "Boxplot"
          )
        }
      },
      once = TRUE
    )
  })

  output$histogram_panel <- renderUI({
    plot_panel_ui(
      panel_id = "floating_histogram_panel",
      title = "Histogram",
      host_id = "floating_histogram_plot_host",
      left = "16px",
      top = "72px",
      width = "520px",
      height = "380px",
      close_input = "show_histogram"
    )
  })

  output$boxplot_panel <- renderUI({
    plot_panel_ui(
      panel_id = "floating_boxplot_panel",
      title = "Boxplot",
      host_id = "floating_boxplot_plot_host",
      left = "560px",
      top = "72px",
      width = "520px",
      height = "380px",
      close_input = "show_boxplot"
    )
  })

  table_content_ui <- function(asset_type) {
    csv_path <- get_asset_path(
      inventory = active_file_inventory(),
      key = input$png_key,
      asset_type = asset_type,
      product = current_product()
    )

    csv_table_ui(csv_path)
  }

  table_panel_ui <- function(panel_id, title, asset_type, left, top, width, height, close_input) {
    floating_panel_ui(
      panel_id = panel_id,
      title = title,
      content = table_content_ui(asset_type),
      left = left,
      top = top,
      width = width,
      height = height,
      close_input = close_input
    )
  }

  output$general_info_panel <- renderUI({
    table_panel_ui(
      panel_id = "floating_general_info_panel",
      title = "General Info",
      asset_type = "general_info_csv",
      left = "16px",
      top = "470px",
      width = "520px",
      height = "260px",
      close_input = "show_general_info"
    )
  })

  output$pixel_info_panel <- renderUI({
    table_panel_ui(
      panel_id = "floating_pixel_info_panel",
      title = "Pixel Info",
      asset_type = "pixel_info_csv",
      left = "560px",
      top = "470px",
      width = "420px",
      height = "240px",
      close_input = "show_pixel_info"
    )
  })

  output$position_stats_panel <- renderUI({
    table_panel_ui(
      panel_id = "floating_position_stats_panel",
      title = "Position Stats",
      asset_type = "position_stats_csv",
      left = "16px",
      top = "760px",
      width = "520px",
      height = "260px",
      close_input = "show_position_stats"
    )
  })

  output$dispersion_stats_panel <- renderUI({
    table_panel_ui(
      panel_id = "floating_dispersion_stats_panel",
      title = "Dispersion Stats",
      asset_type = "dispersion_stats_csv",
      left = "560px",
      top = "760px",
      width = "520px",
      height = "260px",
      close_input = "show_dispersion_stats"
    )
  })

  output$stats_sheet_summary <- renderUI({
    keys <- png_keys_available()
    n_frames <- length(keys)
    idx <- png_current_index()
    digits <- max(1, nchar(as.character(n_frames)))

    frame_txt <- if (length(keys) == 0 || is.na(idx)) {
      "No frames available"
    } else {
      paste0(
        sprintf(paste0("%0", digits, "d"), idx),
        "/",
        sprintf(paste0("%0", digits, "d"), n_frames)
      )
    }

    tagList(
      div(strong("Product: "), current_product()),
      div(strong("Image: "), format_goes_key_label(input$png_key)),
      div(strong("Frame: "), frame_txt)
    )
  })

  output$stats_sheet_general_info <- renderUI({
    table_content_ui("general_info_csv")
  })

  output$stats_sheet_pixel_info <- renderUI({
    table_content_ui("pixel_info_csv")
  })

  output$stats_sheet_position_stats <- renderUI({
    table_content_ui("position_stats_csv")
  })

  output$stats_sheet_dispersion_stats <- renderUI({
    table_content_ui("dispersion_stats_csv")
  })

  output$stats_sheet_panel <- renderUI({
    sheet_content <- tagList(
      div(
        class = "sheet-section",
        div(class = "sheet-section-title", "Resumen"),
        uiOutput("stats_sheet_summary")
      ),

      div(
        class = "sheet-section",
        div(class = "sheet-section-title", "Histograma"),
        plot_host_ui("stats_sheet_histogram_plot_host")
      ),

      div(
        class = "sheet-section",
        div(class = "sheet-section-title", "Boxplot"),
        plot_host_ui("stats_sheet_boxplot_plot_host")
      ),

      div(
        class = "sheet-section",
        div(class = "sheet-section-title", "General Info"),
        uiOutput("stats_sheet_general_info")
      ),

      div(
        class = "sheet-section",
        div(class = "sheet-section-title", "Pixel Info"),
        uiOutput("stats_sheet_pixel_info")
      ),

      div(
        class = "sheet-section",
        div(class = "sheet-section-title", "Position Stats"),
        uiOutput("stats_sheet_position_stats")
      ),

      div(
        class = "sheet-section",
        div(class = "sheet-section-title", "Dispersion Stats"),
        uiOutput("stats_sheet_dispersion_stats")
      )
    )

    floating_panel_ui(
      panel_id = "floating_stats_sheet_panel",
      title = "Complete statistics and information sheet",
      content = sheet_content,
      left = "120px",
      top = "90px",
      width = "760px",
      height = "620px",
      close_input = "show_stats_sheet"
    )
  })

}

shinyApp(ui, server)
