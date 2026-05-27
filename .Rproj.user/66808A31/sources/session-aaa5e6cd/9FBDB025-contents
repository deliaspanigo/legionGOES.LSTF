library(shiny)
library(bslib)
library(leaflet)
library(htmlwidgets)
library(terra)
library(httr)
library(xml2)
library(stringr)
library(lubridate)
library(purrr)
library(png)
library(viridisLite)
library(plotly)
library(sf)
library(rnaturalearth)
library(base64enc)
library(processx)
library(jsonlite)
library(DT)

# ============================================================
# mod_goes_lstf_02_v05_bslib_overlay_topbar_clean.R
#
# v05 basada en tu v04:
# - NO elimina las librerías de la v02.
# - New UI layout: bslib sidebar closed by default, clean map area, top button row,
#   búsqueda/descarga/lock de archivo, fondos, capas, estadísticas,
#   histograma, escala y descargas.
# - Cambia el motor de procesamiento:
#     antes: R/terra procesaba el NetCDF y generaba PNGs temporales.
#     ahora: Python pipeline procesa y guarda outputs en data_proc.
# - data_proc se calcula como carpeta hermana de data_raw.
# - Shiny sirve directamente los PNG desde data_proc.
# - Cada instancia del módulo usa un prefijo web, screenshot y JavaScript propios.
# - Mercator usa el PNG Mercator generado por Python
#   (mercator_color_png / mercator_grey_png), no el WGS84 como fallback.
# - Simplifica el flujo de procesamiento:
#     * Un selectInput define el modo de selección de archivos:
#       último disponible, archivo puntual o rango de archivos.
#     * Muestra hora UTC actual y hora del sistema.
#     * La búsqueda/preparación de archivos y el procesamiento quedan separados.
#     * Botón separado para procesar el archivo seleccionado, sin paso de lock.
#
# Requiere pipeline Python:
# legion_goes.pycode_actions.pack01.a03_processing.sp001_single.f03_pipelines.ABI_L2_LSTF.pipeline_ABI_L2_LSTF
# con función:
# run_pipeline_ABI_L2_LSTF()
#
# Para usar variables de entorno si hace falta:
# Sys.setenv(LEGION_GOES_PYTHON_EXE  = "C:/.../python.exe")
# Sys.setenv(LEGION_GOES_PYTHON_CODE = "C:/.../python_code")
# ============================================================


# ============================================================
# 0) CONFIGURACIÓN GENERAL
# ============================================================

BUCKET  <- "noaa-goes19"
PRODUCT <- "ABI-L2-LSTF"

# Carpeta temporal para descargar los NetCDF.
# En el uso real del módulo, mod_goes_lstf_02_server(id, str_folder_path_data_raw)
# define la carpeta de descarga/listado. Este NC_DIR queda como fallback.
NC_DIR <- file.path(tempdir(), "goes_lstf_downloads")
dir.create(NC_DIR, showWarnings = FALSE, recursive = TRUE)

# Screenshot temporal fallback. En servidor se crea uno por instancia.
MAP_SCREENSHOT_PNG <- file.path(tempdir(), "map_screenshot.png")

# Alias web fallback para data_proc. En servidor se crea uno por instancia.
DATA_PROC_RESOURCE_PATH <- "lstf_data_proc"

LST_COLOR_MIN_C <- -60
LST_COLOR_MAX_C <- 60

HIST_MIN_C <- -70
HIST_MAX_C <- 70

# Internal search window used only to discover the latest available S3 object.
# It is intentionally not exposed in the UI: the user-facing mode is simply
# "latest available".
LSTF_LATEST_LOOKBACK_HOURS <- 24L

LSTF_TIMEZONE_CHOICES <- c(
  "UTC" = "UTC",
  "Local system time zone" = "__system__",
  "Argentina - Buenos Aires" = "America/Argentina/Buenos_Aires",
  "Brazil - Sao Paulo" = "America/Sao_Paulo",
  "Chile - Santiago" = "America/Santiago",
  "United States - New York" = "America/New_York",
  "United States - Chicago" = "America/Chicago",
  "United States - Denver" = "America/Denver",
  "United States - Los Angeles" = "America/Los_Angeles",
  "Mexico - Mexico City" = "America/Mexico_City",
  "Colombia - Bogota" = "America/Bogota",
  "Peru - Lima" = "America/Lima",
  "Spain / Central Europe - Madrid/Rome" = "Europe/Madrid",
  "Italy - Rome" = "Europe/Rome",
  "United Kingdom - London" = "Europe/London",
  "Germany - Berlin" = "Europe/Berlin",
  "France - Paris" = "Europe/Paris",
  "Japan - Tokyo" = "Asia/Tokyo",
  "China - Shanghai" = "Asia/Shanghai",
  "India - Kolkata" = "Asia/Kolkata",
  "Australia - Sydney" = "Australia/Sydney"
)

PROJECTION_CHOICES <- c(
  "WGS84" = "wgs84",
  "Mercator" = "mercator",
  "GOES original" = "goes"
)

DEFAULT_PROJECTION <- "wgs84"

LEFT_TOOLBAR_TOP <- "10px"
LEFT_TOOLBAR_LEFT <- "60px"

RIGHT_TOOLBAR_TOP <- "10px"
RIGHT_TOOLBAR_RIGHT <- "12px"

GIBS_WMS_EPSG4326 <- "https://gibs.earthdata.nasa.gov/wms/epsg4326/best/wms.cgi"

# Fondo WMS con calles/rutas para WGS84
TERRASTRIS_OSM_WMS <- "https://ows.terrestris.de/osm/service"

message("Temporary NetCDF download folder: ", NC_DIR)
message("LSTF data_proc web path: /", DATA_PROC_RESOURCE_PATH)


# ============================================================
# 1) FUNCIONES AUXILIARES
# ============================================================

default_status_fun <- function(txt) {
  message(txt)
}

timestamp_ms <- function() {
  format(Sys.time(), "%H:%M:%OS3")
}

lstf_norm_path <- function(x, mustWork = FALSE) {
  normalizePath(x, winslash = "/", mustWork = mustWork)
}

lst_palette <- function(n = 256) {
  viridisLite::turbo(n)
}

lst_color_for_values <- function(x, n = 256) {
  x_clamped <- pmin(pmax(x, LST_COLOR_MIN_C), LST_COLOR_MAX_C)

  z <- (x_clamped - LST_COLOR_MIN_C) /
    (LST_COLOR_MAX_C - LST_COLOR_MIN_C)

  idx <- floor(z * (n - 1)) + 1
  idx[is.na(idx)] <- 1

  lst_palette(n)[idx]
}

plotly_colorscale_from_palette <- function(pal) {
  n <- length(pal)

  lapply(seq_along(pal), function(i) {
    list(
      (i - 1) / (n - 1),
      pal[i]
    )
  })
}

get_leaflet_provider <- function(provider_name) {
  if (is.null(provider_name) || provider_name == "none") {
    return(NULL)
  }

  tryCatch({
    provider_expr <- paste0("leaflet::providers$", provider_name)
    eval(parse(text = provider_expr))
  }, error = function(e) {
    NULL
  })
}

provider_available <- function(provider_name) {
  if (provider_name == "none") {
    return(TRUE)
  }

  out <- get_leaflet_provider(provider_name)
  !is.null(out)
}


# ============================================================
# 1B) HELPERS PYTHON PIPELINE / DATA_PROC
# ============================================================

lstf_guess_python_runtime <- function() {
  env_py <- Sys.getenv("LEGION_GOES_PYTHON_EXE", unset = "")
  env_code <- Sys.getenv("LEGION_GOES_PYTHON_CODE", unset = "")

  if (nzchar(env_py) && nzchar(env_code)) {
    return(list(
      python_exe = lstf_norm_path(env_py, mustWork = TRUE),
      python_code = lstf_norm_path(env_code, mustWork = TRUE)
    ))
  }

  # Estructura esperada:
  # f01_installer_legion/
  #   App/
  #     R-Portable/
  #     Python-Portable/Python312/python.exe
  #   python_code/
  r_home <- lstf_norm_path(R.home(), mustWork = TRUE)
  app_folder <- dirname(r_home)
  base_dir <- dirname(app_folder)

  python_exe <- file.path(
    app_folder,
    "Python-Portable",
    "Python312",
    "python.exe"
  )

  python_code <- file.path(
    base_dir,
    "python_code"
  )

  list(
    python_exe = lstf_norm_path(python_exe, mustWork = TRUE),
    python_code = lstf_norm_path(python_code, mustWork = TRUE)
  )
}

lstf_find_parent_named <- function(path, folder_name) {
  p <- lstf_norm_path(path, mustWork = TRUE)

  if (file.exists(p) && !dir.exists(p)) {
    p <- dirname(p)
  }

  folder_name_low <- tolower(folder_name)

  repeat {
    if (tolower(basename(p)) == folder_name_low) {
      return(p)
    }

    parent <- dirname(p)

    if (identical(parent, p)) {
      return(NA_character_)
    }

    p <- parent
  }
}

lstf_data_proc_from_data_raw <- function(data_raw_dir) {
  data_raw_dir <- lstf_norm_path(data_raw_dir, mustWork = TRUE)
  data_proc_dir <- file.path(dirname(data_raw_dir), "data_proc")
  dir.create(data_proc_dir, recursive = TRUE, showWarnings = FALSE)
  lstf_norm_path(data_proc_dir, mustWork = TRUE)
}

lstf_data_proc_from_nc <- function(nc_file) {
  data_raw_dir <- lstf_find_parent_named(nc_file, "data_raw")

  if (!is.na(data_raw_dir) && nzchar(data_raw_dir)) {
    return(lstf_data_proc_from_data_raw(data_raw_dir))
  }

  # Fallback si el .nc no está debajo de una carpeta llamada data_raw.
  fallback <- file.path(dirname(nc_file), "data_proc")
  dir.create(fallback, recursive = TRUE, showWarnings = FALSE)
  lstf_norm_path(fallback, mustWork = TRUE)
}

lstf_make_instance_key <- function(x, fallback = "lstf") {
  x <- as.character(x[[1]])
  x <- gsub("[^A-Za-z0-9_]", "_", x)

  if (!nzchar(x)) {
    x <- fallback
  }

  x
}

lstf_make_data_proc_resource_path <- function(instance_key) {
  paste0("lstf_data_proc_", lstf_make_instance_key(instance_key))
}


lstf_set_data_proc_resource_path <- function(data_proc_dir, resource_path = DATA_PROC_RESOURCE_PATH) {
  data_proc_dir <- lstf_norm_path(data_proc_dir, mustWork = TRUE)
  resource_path <- lstf_make_instance_key(resource_path, fallback = DATA_PROC_RESOURCE_PATH)

  # Importante para varias instancias:
  # cada instancia debe usar su propio prefix. No reutilizar "lstf_data_proc".
  try(shiny::removeResourcePath(resource_path), silent = TRUE)

  shiny::addResourcePath(
    prefix = resource_path,
    directoryPath = data_proc_dir
  )

  invisible(resource_path)
}

lstf_path_is_inside_dir <- function(path, dir) {
  if (is.null(path) || length(path) == 0 || !nzchar(path[[1]])) {
    return(FALSE)
  }

  if (!file.exists(path[[1]])) {
    return(FALSE)
  }

  path_norm <- normalizePath(path[[1]], winslash = "/", mustWork = TRUE)
  dir_norm <- normalizePath(dir, winslash = "/", mustWork = TRUE)

  path_norm_lower <- tolower(path_norm)
  dir_norm_lower <- tolower(dir_norm)

  identical(path_norm_lower, dir_norm_lower) ||
    startsWith(path_norm_lower, paste0(dir_norm_lower, "/"))
}

lstf_data_proc_url <- function(file_path, data_proc_dir, resource_path = DATA_PROC_RESOURCE_PATH) {
  if (is.null(file_path) || length(file_path) == 0 || is.na(file_path) || !nzchar(file_path)) {
    return(NULL)
  }

  if (!file.exists(file_path)) {
    return(NULL)
  }

  if (!lstf_path_is_inside_dir(file_path, data_proc_dir)) {
    return(NULL)
  }

  file_path <- lstf_norm_path(file_path, mustWork = TRUE)
  data_proc_dir <- lstf_norm_path(data_proc_dir, mustWork = TRUE)

  rel <- substring(file_path, nchar(data_proc_dir) + 2)
  rel_parts <- strsplit(rel, "/", fixed = TRUE)[[1]]
  rel_url <- paste(utils::URLencode(rel_parts, reserved = TRUE), collapse = "/")

  version <- as.numeric(file.info(file_path)$mtime)

  resource_path <- lstf_make_instance_key(resource_path, fallback = DATA_PROC_RESOURCE_PATH)

  paste0(resource_path, "/", rel_url, "?v=", version)
}

lstf_data_proc_download_url <- function(file_path, data_proc_dir, resource_path = DATA_PROC_RESOURCE_PATH) {
  # Same as lstf_data_proc_url(), but without the cache-busting query string.
  # For real downloads this is safer because some browsers use the URL suffix
  # when they guess the file extension. The <a download="..."> attribute below
  # provides the exact filename.
  url <- lstf_data_proc_url(file_path = file_path, data_proc_dir = data_proc_dir, resource_path = resource_path)

  if (is.null(url) || length(url) == 0 || is.na(url[[1]]) || !nzchar(url[[1]])) {
    return(NULL)
  }

  sub("\\?v=.*$", "", url)
}

lstf_write_pipeline_bridge <- function() {
  bridge_code <- c(
    "import argparse",
    "import json",
    "import sys",
    "import traceback",
    "",
    "from legion_goes.pycode_actions.pack01.a03_processing.sp001_single.f03_pipelines.ABI_L2_LSTF.pipeline_ABI_L2_LSTF import run_pipeline_ABI_L2_LSTF",
    "",
    "def str_to_bool(x):",
    "    return str(x).strip().lower() in ['1', 'true', 'yes', 'y']",
    "",
    "parser = argparse.ArgumentParser()",
    "parser.add_argument('--nc-path', required=True)",
    "parser.add_argument('--data-proc-dir', required=True)",
    "parser.add_argument('--json-out', required=True)",
    "parser.add_argument('--overwrite', default='false')",
    "parser.add_argument('--fnps', default='fnp01')",
    "parser.add_argument('--echo-logs', default='true')",
    "args = parser.parse_args()",
    "",
    "payload = None",
    "",
    "try:",
    "    fnps = [x.strip() for x in args.fnps.split(',') if x.strip()]",
    "    payload = run_pipeline_ABI_L2_LSTF(",
    "        nc_path=args.nc_path,",
    "        data_proc_dir=args.data_proc_dir,",
    "        overwrite=str_to_bool(args.overwrite),",
    "        fnps=fnps,",
    "        echo_logs=str_to_bool(args.echo_logs)",
    "    )",
    "except Exception:",
    "    payload = {",
    "        'success': False,",
    "        'status': 'r_bridge_exception',",
    "        'error': traceback.format_exc(),",
    "        'nc_path': args.nc_path,",
    "        'data_proc_dir': args.data_proc_dir",
    "    }",
    "",
    "with open(args.json_out, 'w', encoding='utf-8') as f:",
    "    json.dump(payload, f, ensure_ascii=False, indent=2)",
    "",
    "if payload.get('success') is True:",
    "    sys.exit(0)",
    "else:",
    "    sys.exit(2)"
  )

  bridge_file <- tempfile(pattern = "legion_lstf_pipeline_bridge_", fileext = ".py")
  writeLines(bridge_code, bridge_file, useBytes = TRUE)
  lstf_norm_path(bridge_file, mustWork = TRUE)
}

lstf_run_python_pipeline <- function(
    nc_file,
    data_proc_dir,
    overwrite = FALSE,
    fnps = c("fnp01"),
    echo_logs = TRUE
) {
  runtime <- lstf_guess_python_runtime()

  python_exe <- runtime$python_exe
  python_code <- runtime$python_code

  if (!file.exists(python_exe)) {
    stop("Portable Python does not exist: ", python_exe)
  }

  if (!dir.exists(python_code)) {
    stop("python_code does not exist: ", python_code)
  }

  if (!file.exists(nc_file)) {
    stop("NC file does not exist: ", nc_file)
  }

  dir.create(data_proc_dir, recursive = TRUE, showWarnings = FALSE)
  data_proc_dir <- lstf_norm_path(data_proc_dir, mustWork = TRUE)

  bridge_file <- lstf_write_pipeline_bridge()
  json_out <- tempfile(pattern = "legion_lstf_pipeline_manifest_copy_", fileext = ".json")

  old_pythonpath <- Sys.getenv("PYTHONPATH")
  old_path <- Sys.getenv("PATH")

  on.exit({
    Sys.setenv(PYTHONPATH = old_pythonpath, PATH = old_path)

    if (file.exists(bridge_file)) {
      unlink(bridge_file)
    }

    if (file.exists(json_out)) {
      unlink(json_out)
    }
  }, add = TRUE)

  env <- c(
    PYTHONPATH = python_code,
    PATH = paste(
      dirname(python_exe),
      file.path(dirname(python_exe), "Scripts"),
      old_path,
      sep = .Platform$path.sep
    )
  )

  res <- processx::run(
    command = python_exe,
    args = c(
      bridge_file,
      "--nc-path", lstf_norm_path(nc_file, mustWork = TRUE),
      "--data-proc-dir", data_proc_dir,
      "--json-out", json_out,
      "--overwrite", ifelse(isTRUE(overwrite), "true", "false"),
      "--fnps", paste(fnps, collapse = ","),
      "--echo-logs", ifelse(isTRUE(echo_logs), "true", "false")
    ),
    wd = python_code,
    env = env,
    error_on_status = FALSE,
    echo_cmd = FALSE,
    echo = FALSE
  )

  manifest <- NULL

  if (file.exists(json_out)) {
    manifest <- jsonlite::fromJSON(json_out, simplifyVector = FALSE)
  } else {
    stop(
      "Python did not generate the output JSON.\n\nSTDOUT:\n",
      paste(res$stdout, collapse = "\n"),
      "\n\nSTDERR:\n",
      paste(res$stderr, collapse = "\n")
    )
  }

  list(
    process = res,
    manifest = manifest
  )
}

lstf_get_output_path <- function(manifest, key, fnp_id = "fnp01") {
  if (is.null(manifest$outputs[[fnp_id]][[key]])) {
    return(NA_character_)
  }

  p <- manifest$outputs[[fnp_id]][[key]]$path

  if (is.null(p) || is.na(p) || !nzchar(p)) {
    return(NA_character_)
  }

  if (!file.exists(p)) {
    return(NA_character_)
  }

  lstf_norm_path(p, mustWork = TRUE)
}

lstf_first_existing_output <- function(manifest, keys, fnp_id = "fnp01") {
  for (k in keys) {
    p <- lstf_get_output_path(manifest, k, fnp_id = fnp_id)

    if (!is.na(p) && file.exists(p)) {
      return(p)
    }
  }

  NA_character_
}


lstf_outputs_df_from_manifest <- function(manifest, fnp_id = "fnp01") {
  empty <- data.frame(
    fnp_id = character(),
    key = character(),
    file_name = character(),
    path = character(),
    extension = character(),
    size_bytes = numeric(),
    size_mb = numeric(),
    stringsAsFactors = FALSE
  )

  if (is.null(manifest) || is.null(manifest$outputs) || is.null(manifest$outputs[[fnp_id]])) {
    return(empty)
  }

  outs <- manifest$outputs[[fnp_id]]

  if (length(outs) == 0) {
    return(empty)
  }

  rows <- lapply(names(outs), function(k) {
    x <- outs[[k]]

    p <- if (!is.null(x$path)) x$path else NA_character_
    file_name <- if (!is.null(x$file_name)) x$file_name else if (!is.na(p)) basename(p) else NA_character_
    exists <- isTRUE(x$exists) && !is.na(p) && file.exists(p)
    size_bytes <- if (!is.null(x$size_bytes)) suppressWarnings(as.numeric(x$size_bytes)) else NA_real_

    if (exists && (is.na(size_bytes) || size_bytes <= 0)) {
      size_bytes <- file.info(p)$size
    }

    ext <- tolower(tools::file_ext(file_name))

    data.frame(
      fnp_id = fnp_id,
      key = k,
      file_name = file_name,
      path = if (exists) lstf_norm_path(p, mustWork = TRUE) else NA_character_,
      extension = ext,
      size_bytes = size_bytes,
      size_mb = round(size_bytes / 1024^2, 3),
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  out <- out[!is.na(out$path) & file.exists(out$path), , drop = FALSE]

  if (nrow(out) > 0) {
    out <- out[order(out$fnp_id, out$extension, out$key), , drop = FALSE]
  }

  rownames(out) <- NULL
  out
}

lstf_outputs_df_all_from_manifest <- function(manifest, fnp_ids = NULL) {
  if (is.null(manifest) || is.null(manifest$outputs) || length(manifest$outputs) == 0) {
    return(data.frame(
      fnp_id = character(),
      key = character(),
      file_name = character(),
      path = character(),
      extension = character(),
      size_bytes = numeric(),
      size_mb = numeric(),
      stringsAsFactors = FALSE
    ))
  }

  if (is.null(fnp_ids)) {
    fnp_ids <- names(manifest$outputs)
  }

  pieces <- lapply(fnp_ids, function(fid) {
    lstf_outputs_df_from_manifest(manifest, fnp_id = fid)
  })

  pieces <- pieces[vapply(pieces, nrow, integer(1)) > 0]

  if (length(pieces) == 0) {
    return(data.frame(
      fnp_id = character(),
      key = character(),
      file_name = character(),
      path = character(),
      extension = character(),
      size_bytes = numeric(),
      size_mb = numeric(),
      stringsAsFactors = FALSE
    ))
  }

  out <- do.call(rbind, pieces)
  rownames(out) <- NULL
  out
}

lstf_read_python_table_json <- function(manifest, key, fnp_id = "fnp02") {
  p <- lstf_get_output_path(manifest, key, fnp_id = fnp_id)

  if (is.na(p) || !file.exists(p)) {
    return(NULL)
  }

  out <- jsonlite::fromJSON(p, simplifyDataFrame = TRUE)

  if (is.data.frame(out)) {
    return(out)
  }

  as.data.frame(out, stringsAsFactors = FALSE)
}

lstf_download_id_from_key <- function(key) {
  key <- as.character(key[[1]])
  key <- gsub("[^A-Za-z0-9_]", "_", key)

  if (!nzchar(key)) {
    key <- "unknown"
  }

  paste0("download_product_", key)
}

lstf_download_choices_from_processed <- function(processed) {
  if (is.null(processed) || is.null(processed$outputs_df)) {
    return(character())
  }

  df <- processed$outputs_df

  if (is.null(df) || nrow(df) == 0) {
    return(character())
  }

  labels <- paste0(
    df$key,
    " | ",
    toupper(df$extension),
    " | ",
    df$file_name,
    " | ",
    df$size_mb,
    " MB"
  )

  # Importante:
  # El value del selectInput es la key del output, no el path.
  # Esto evita problemas raros de nombres/extensiones al descargar.
  stats::setNames(df$key, labels)
}

lstf_download_row_from_processed <- function(processed, selected_key) {
  if (is.null(processed) || is.null(processed$outputs_df)) {
    return(NULL)
  }

  df <- processed$outputs_df

  if (is.null(df) || nrow(df) == 0) {
    return(NULL)
  }

  if (is.null(selected_key) || length(selected_key) == 0 || is.na(selected_key[[1]]) || !nzchar(selected_key[[1]])) {
    return(NULL)
  }

  idx <- which(df$key == selected_key[[1]])

  if (length(idx) == 0) {
    return(NULL)
  }

  df[idx[[1]], , drop = FALSE]
}

lstf_make_outputs_zip <- function(zipfile, files) {
  # Robust ZIP creation for Shiny downloads.
  # Important: Shiny passes a temporary output path usually WITHOUT .zip extension.
  # Some zip backends behave better when creating a real temporary .zip first,
  # then copying that binary ZIP to Shiny's target path.

  if (!requireNamespace("zip", quietly = TRUE)) {
    stop("To download all products as ZIP, install the R package 'zip': install.packages('zip')")
  }

  files <- as.character(files)
  files <- files[!is.na(files) & nzchar(files)]
  files <- normalizePath(files, winslash = "/", mustWork = FALSE)
  files <- unique(files[file.exists(files) & !file.info(files)$isdir])

  if (length(files) == 0) {
    stop("There are no output files available to compress.")
  }

  staging_dir <- tempfile("lstf_outputs_zip_")
  dir.create(staging_dir, recursive = TRUE, showWarnings = FALSE)

  staged_names <- character()

  for (src in files) {
    src_size <- file.info(src)$size

    if (is.na(src_size) || src_size <= 0) {
      next
    }

    safe_name <- lstf_sanitize_download_filename(
      basename(src),
      fallback = paste0("lstf_product_", length(staged_names) + 1L, ".bin")
    )

    dst <- file.path(staging_dir, safe_name)

    # If names collide, add a counter before the extension.
    if (file.exists(dst) || safe_name %in% staged_names) {
      ext <- tools::file_ext(safe_name)
      stem <- tools::file_path_sans_ext(safe_name)
      i <- 2L

      repeat {
        safe_candidate <- if (nzchar(ext)) {
          paste0(stem, "_", i, ".", ext)
        } else {
          paste0(stem, "_", i)
        }

        dst_candidate <- file.path(staging_dir, safe_candidate)

        if (!file.exists(dst_candidate) && !(safe_candidate %in% staged_names)) {
          safe_name <- safe_candidate
          dst <- dst_candidate
          break
        }

        i <- i + 1L
      }
    }

    ok <- file.copy(src, dst, overwrite = TRUE, copy.date = TRUE)

    if (!isTRUE(ok) || !file.exists(dst)) {
      stop("Could not copy file to ZIP staging folder: ", src)
    }

    dst_size <- file.info(dst)$size

    if (is.na(dst_size) || dst_size != src_size) {
      stop("The ZIP staging copy size does not match the original file: ", src)
    }

    staged_names <- c(staged_names, safe_name)
  }

  if (length(staged_names) == 0) {
    stop("No valid files could be prepared for the ZIP.")
  }

  # Create a real .zip first. Do not write directly to Shiny's extensionless temp file.
  tmp_zip <- tempfile("lstf_outputs_", fileext = ".zip")

  old_wd <- getwd()
  on.exit({
    try(setwd(old_wd), silent = TRUE)
    try(unlink(staging_dir, recursive = TRUE, force = TRUE), silent = TRUE)
    try(unlink(tmp_zip, force = TRUE), silent = TRUE)
  }, add = TRUE)

  setwd(staging_dir)

  zip::zipr(
    zipfile = tmp_zip,
    files = staged_names,
    recurse = FALSE
  )

  if (!file.exists(tmp_zip)) {
    stop("Could not create the temporary ZIP file.")
  }

  zip_size <- file.info(tmp_zip)$size

  if (is.na(zip_size) || zip_size <= 0) {
    stop("The temporary ZIP file is empty or invalid.")
  }

  if (file.exists(zipfile)) {
    unlink(zipfile, force = TRUE)
  }

  ok_zip <- file.copy(tmp_zip, zipfile, overwrite = TRUE)

  if (!isTRUE(ok_zip) || !file.exists(zipfile)) {
    stop("Could not copy the final ZIP to Shiny download destination.")
  }

  final_size <- file.info(zipfile)$size

  if (is.na(final_size) || final_size != zip_size) {
    stop("The final ZIP size does not match the temporary ZIP size.")
  }

  invisible(zipfile)
}

lstf_download_mime_type <- function(path) {
  ext <- tolower(tools::file_ext(path))

  if (identical(ext, "png")) {
    return("image/png")
  }

  if (ext %in% c("tif", "tiff")) {
    return("image/tiff")
  }

  if (identical(ext, "zip")) {
    return("application/zip")
  }

  "application/octet-stream"
}

lstf_sanitize_download_filename <- function(x, fallback = "lstf_product.bin") {
  if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
    return(fallback)
  }

  x <- basename(x[[1]])

  # Remover caracteres CR/LF reales sin tocar letras r/n.
  x <- gsub(intToUtf8(13), "", x, fixed = TRUE)
  x <- gsub(intToUtf8(10), "", x, fixed = TRUE)

  # Windows/browser safe enough: replace only characters invalid in Windows filenames.
  x <- gsub("[\\/:*?\"<>|]", "_", x, perl = TRUE)

  if (!nzchar(x)) {
    return(fallback)
  }

  x
}

lstf_copy_download_file <- function(src, dest) {
  if (is.null(src) || length(src) == 0 || is.na(src[[1]]) || !nzchar(src[[1]])) {
    stop("No product was selected for download.")
  }

  src <- lstf_norm_path(src[[1]], mustWork = TRUE)

  if (!file.exists(src)) {
    stop("The selected product does not exist: ", src)
  }

  if (isTRUE(file.info(src)$isdir)) {
    stop("The selected product is not a file: ", src)
  }

  src_size <- file.info(src)$size

  if (is.na(src_size) || src_size <= 0) {
    stop("The selected product is empty or does not have a valid size: ", src)
  }

  # Shiny gives us a temporary path without extension. Remove any previous
  # placeholder and copy the bytes there. If this fails, Shiny would otherwise
  # return an HTML error page to the browser.
  if (file.exists(dest)) {
    unlink(dest, force = TRUE)
  }

  ok <- file.copy(
    from = src,
    to = dest,
    overwrite = TRUE,
    copy.mode = FALSE,
    copy.date = FALSE
  )

  if (!isTRUE(ok) || !file.exists(dest)) {
    stop("Could not copy the product for download: ", src)
  }

  dest_size <- file.info(dest)$size

  if (is.na(dest_size) || dest_size != src_size) {
    stop(
      "The download copy does not match the original file. ",
      "Original: ", src_size, " bytes; copia: ", dest_size, " bytes."
    )
  }

  invisible(dest)
}

lstf_png_dimensions <- function(png_path) {
  if (is.na(png_path) || !file.exists(png_path)) {
    return(c(nrow = 5424, ncol = 5424))
  }

  dims <- tryCatch({
    img <- png::readPNG(png_path)
    dim(img)
  }, error = function(e) {
    NULL
  })

  if (is.null(dims) || length(dims) < 2) {
    return(c(nrow = 5424, ncol = 5424))
  }

  c(nrow = dims[[1]], ncol = dims[[2]])
}


# ============================================================
# 2) FONDOS POR PROYECCIÓN
# ============================================================

BASE_MAPS_MERCATOR <- c(
  "Dark - CartoDB DarkMatter"       = "CartoDB.DarkMatter",
  "Light - CartoDB Positron"          = "CartoDB.Positron",
  "Voyager - CartoDB"                 = "CartoDB.Voyager",
  "OpenStreetMap"                     = "OpenStreetMap",
  "Topographic - OpenTopoMap"         = "OpenTopoMap",

  "ESRI Satellite imagery"             = "Esri.WorldImagery",
  "ESRI Streets"                       = "Esri.WorldStreetMap",
  "ESRI Topographic"                  = "Esri.WorldTopoMap",
  "ESRI Terrain"                      = "Esri.WorldTerrain",
  "ESRI Physical"                       = "Esri.WorldPhysical",
  "ESRI Gray"                         = "Esri.WorldGrayCanvas",
  "ESRI National Geographic"          = "Esri.NatGeoWorldMap",
  "ESRI Shaded relief"            = "Esri.WorldShadedRelief",

  "Stadia Alidade Smooth"             = "Stadia.AlidadeSmooth",
  "Stadia Alidade Smooth Dark"        = "Stadia.AlidadeSmoothDark",
  "Stadia Outdoors"                   = "Stadia.Outdoors",
  "Stadia OSM Bright"                 = "Stadia.OSMBright",

  "NASA GIBS VIIRS Night 2012"        = "NASAGIBS.ViirsEarthAtNight2012",
  "NASA GIBS Blue Marble"             = "NASAGIBS.BlueMarble",
  "NASA GIBS Modis Terra TrueColor"   = "NASAGIBS.ModisTerraTrueColorCR",
  "NASA GIBS Modis Aqua TrueColor"    = "NASAGIBS.ModisAquaTrueColorCR"
)

BASE_MAPS_MERCATOR <- BASE_MAPS_MERCATOR[
  vapply(BASE_MAPS_MERCATOR, provider_available, logical(1))
]

if (length(BASE_MAPS_MERCATOR) == 0) {
  BASE_MAPS_MERCATOR <- c("OpenStreetMap" = "OpenStreetMap")
}

BASE_MAPS_WGS84 <- c(
  "NASA GIBS VIIRS night lights 2012" = "gibs_viirs_night_2012",
  "OSM WMS - terrestris streets/roads"    = "wms_terrestris_osm",
  "NASA GIBS Blue Marble NG"             = "gibs_blue_marble_ng",
  "No geographic base map"                 = "none"
)

BASE_MAPS_GOES <- c(
  "No geographic base map" = "none"
)

BASE_MAPS_BY_PROJECTION <- list(
  mercator = BASE_MAPS_MERCATOR,
  wgs84 = BASE_MAPS_WGS84,
  goes = BASE_MAPS_GOES
)

GIBS_WGS84_LAYERS <- list(
  gibs_blue_marble_shaded = list(
    layer = "BlueMarble_ShadedRelief",
    format = "image/jpeg",
    transparent = FALSE
  ),
  gibs_blue_marble_ng = list(
    layer = "BlueMarble_NextGeneration",
    format = "image/jpeg",
    transparent = FALSE
  ),
  gibs_viirs_night_2012 = list(
    layer = "VIIRS_CityLights_2012",
    format = "image/jpeg",
    transparent = FALSE
  ),
  gibs_modis_terra_true = list(
    layer = "MODIS_Terra_CorrectedReflectance_TrueColor",
    format = "image/jpeg",
    transparent = FALSE
  ),
  gibs_modis_aqua_true = list(
    layer = "MODIS_Aqua_CorrectedReflectance_TrueColor",
    format = "image/jpeg",
    transparent = FALSE
  )
)

default_base_for_projection <- function(projection) {
  choices <- BASE_MAPS_BY_PROJECTION[[projection]]

  if (is.null(choices) || length(choices) == 0) {
    return("none")
  }

  if (projection == "mercator" && "CartoDB.DarkMatter" %in% choices) {
    return("CartoDB.DarkMatter")
  }

  if (projection == "wgs84" && "gibs_viirs_night_2012" %in% choices) {
    return("gibs_viirs_night_2012")
  }

  unname(choices[[1]])
}

add_base_layer_to_map <- function(m, projection, base_id) {
  if (is.null(base_id) || base_id == "none") {
    return(m)
  }

  if (projection == "mercator") {
    provider <- get_leaflet_provider(base_id)

    if (!is.null(provider)) {
      m <- m %>%
        addProviderTiles(
          provider = provider,
          group = "base_tiles"
        )
    }

    return(m)
  }

  if (projection == "wgs84") {

    if (base_id == "wms_terrestris_osm") {
      m <- m %>%
        addWMSTiles(
          baseUrl = TERRASTRIS_OSM_WMS,
          layers = "OSM-WMS",
          group = "base_tiles",
          options = WMSTileOptions(
            format = "image/png",
            transparent = FALSE,
            version = "1.1.1"
          )
        )

      return(m)
    }

    layer_info <- GIBS_WGS84_LAYERS[[base_id]]

    if (!is.null(layer_info)) {
      m <- m %>%
        addWMSTiles(
          baseUrl = GIBS_WMS_EPSG4326,
          layers = layer_info$layer,
          group = "base_tiles",
          options = WMSTileOptions(
            format = layer_info$format,
            transparent = layer_info$transparent,
            version = "1.1.1"
          )
        )
    }

    return(m)
  }

  m
}

add_base_layer_to_proxy <- function(proxy, projection, base_id) {
  proxy <- proxy %>% clearGroup("base_tiles")

  if (is.null(base_id) || base_id == "none") {
    return(proxy)
  }

  if (projection == "mercator") {
    provider <- get_leaflet_provider(base_id)

    if (!is.null(provider)) {
      proxy <- proxy %>%
        addProviderTiles(
          provider = provider,
          group = "base_tiles"
        )
    }

    return(proxy)
  }

  if (projection == "wgs84") {

    if (base_id == "wms_terrestris_osm") {
      proxy <- proxy %>%
        addWMSTiles(
          baseUrl = TERRASTRIS_OSM_WMS,
          layers = "OSM-WMS",
          group = "base_tiles",
          options = WMSTileOptions(
            format = "image/png",
            transparent = FALSE,
            version = "1.1.1"
          )
        )

      return(proxy)
    }

    if (base_id == "wms_terrestris_osm_gray") {
      proxy <- proxy %>%
        addWMSTiles(
          baseUrl = TERRASTRIS_OSM_WMS,
          layers = "OSM-WMS-GRAY",
          group = "base_tiles",
          options = WMSTileOptions(
            format = "image/png",
            transparent = FALSE,
            version = "1.1.1"
          )
        )

      return(proxy)
    }

    layer_info <- GIBS_WGS84_LAYERS[[base_id]]

    if (!is.null(layer_info)) {
      proxy <- proxy %>%
        addWMSTiles(
          baseUrl = GIBS_WMS_EPSG4326,
          layers = layer_info$layer,
          group = "base_tiles",
          options = WMSTileOptions(
            format = layer_info$format,
            transparent = layer_info$transparent,
            version = "1.1.1"
          )
        )
    }

    return(proxy)
  }

  proxy
}


# ============================================================
# 3) CAPAS REFERENCIALES
# ============================================================

load_reference_layers <- function() {
  countries <- tryCatch({
    rnaturalearth::ne_countries(
      scale = "medium",
      returnclass = "sf"
    )
  }, error = function(e) {
    message("Could not load international borders: ", e$message)
    NULL
  })

  admin1_argentina <- tryCatch({
    rnaturalearth::ne_states(
      country = "Argentina",
      returnclass = "sf"
    )
  }, error = function(e) {
    message("Could not load provinces/states: ", e$message)
    NULL
  })

  capitals <- tryCatch({
    pp <- rnaturalearth::ne_download(
      scale = 110,
      type = "populated_places",
      category = "cultural",
      returnclass = "sf"
    )

    if ("FEATURECLA" %in% names(pp)) {
      pp <- pp[pp$FEATURECLA %in% c("Admin-0 capital", "Admin-0 capital alt"), ]
    }

    pp
  }, error = function(e) {
    message("Could not load capitals: ", e$message)
    NULL
  })

  list(
    countries = countries,
    admin1_argentina = admin1_argentina,
    capitals = capitals
  )
}

REF_LAYERS <- load_reference_layers()


# ============================================================
# 4) FUNCIONES PARA LISTAR ARCHIVOS GOES EN S3
# ============================================================

make_goes_prefix <- function(time_utc, product = PRODUCT) {
  time_utc <- lubridate::with_tz(time_utc, "UTC")

  year <- format(time_utc, "%Y")
  doy  <- format(time_utc, "%j")
  hour <- format(time_utc, "%H")

  paste0(product, "/", year, "/", doy, "/", hour, "/")
}

list_s3_keys <- function(bucket, prefix) {
  url <- paste0(
    "https://", bucket, ".s3.amazonaws.com/",
    "?list-type=2&prefix=", utils::URLencode(prefix, reserved = TRUE)
  )

  res <- httr::GET(url)

  if (httr::status_code(res) != 200) {
    warning("Could not list S3. HTTP: ", httr::status_code(res))
    return(character())
  }

  txt <- httr::content(res, as = "text", encoding = "UTF-8")

  doc <- xml2::read_xml(txt)
  xml2::xml_ns_strip(doc)

  keys <- xml2::xml_text(xml2::xml_find_all(doc, ".//Contents/Key"))

  keys[keys != ""]
}

get_latest_lstf_key <- function(
    bucket = BUCKET,
    product = PRODUCT,
    hours_back = 6,
    status_fun = default_status_fun
) {
  status_fun("Searching for the latest available image...")

  now_utc <- lubridate::with_tz(Sys.time(), "UTC")

  times <- seq(
    from = now_utc - lubridate::hours(hours_back),
    to   = now_utc,
    by   = "1 hour"
  )

  prefixes <- unique(vapply(
    times,
    make_goes_prefix,
    character(1),
    product = product
  ))

  keys <- purrr::map(prefixes, function(px) {
    status_fun(paste("Listando:", bucket, "/", px))
    list_s3_keys(bucket, px)
  }) |>
    unlist(use.names = FALSE) |>
    unique()

  keys <- keys[stringr::str_detect(keys, "\\.nc$")]

  if (length(keys) == 0) {
    stop("No recent files were found for ", product)
  }

  latest_key <- sort(keys) |> tail(1)

  status_fun(paste("Latest file found:", basename(latest_key)))

  latest_key
}


# ============================================================
# 5) DESCARGA ROBUSTA A CARPETA TEMPORAL
# ============================================================

get_online_file_size <- function(bucket, key) {
  url <- paste0("https://", bucket, ".s3.amazonaws.com/", key)

  res <- httr::HEAD(url)

  if (httr::status_code(res) != 200) {
    warning("Could not query online file size. HTTP: ", httr::status_code(res))
    return(NA_real_)
  }

  size <- httr::headers(res)[["content-length"]]

  if (is.null(size)) {
    return(NA_real_)
  }

  as.numeric(size)
}

download_s3_object <- function(
    bucket,
    key,
    dest_dir = NC_DIR,
    status_fun = default_status_fun
) {
  filename <- basename(key)
  dest <- file.path(dest_dir, filename)

  url <- paste0("https://", bucket, ".s3.amazonaws.com/", key)

  status_fun("Checking remote file size...")

  online_size <- get_online_file_size(bucket, key)

  if (!is.na(online_size)) {
    status_fun(paste(
      "Peso online:",
      round(online_size / 1024^2, 2),
      "MB"
    ))
  } else {
    status_fun("Online size is not available.")
  }

  if (file.exists(dest)) {
    local_size <- file.info(dest)$size

    status_fun(paste(
      "Existing local file. Local size:",
      round(local_size / 1024^2, 2),
      "MB"
    ))

    if (!is.na(online_size) &&
        !is.na(local_size) &&
        online_size == local_size) {
      status_fun("The local file matches the remote file. Reusing it.")
      return(dest)
    }

    status_fun("The local file does not match the remote file. It will be deleted and downloaded again.")
    unlink(dest)
  }

  status_fun("Downloading NetCDF file...")

  ok <- tryCatch({
    utils::download.file(
      url = url,
      destfile = dest,
      mode = "wb",
      quiet = FALSE
    )
    TRUE
  }, error = function(e) {
    warning("Error downloading file: ", e$message)
    FALSE
  })

  if (!ok) {
    return(NA_character_)
  }

  if (!file.exists(dest)) {
    return(NA_character_)
  }

  local_size <- file.info(dest)$size

  status_fun(paste(
    "Download finished. Downloaded size:",
    round(local_size / 1024^2, 2),
    "MB"
  ))

  if (!is.na(online_size) &&
      !is.na(local_size) &&
      online_size != local_size) {
    unlink(dest)
    stop(
      "The download was incomplete. ",
      "Online: ", online_size, " bytes; ",
      "Local: ", local_size, " bytes."
    )
  }

  dest
}

download_latest_lstf <- function(
    bucket = BUCKET,
    product = PRODUCT,
    hours_back = 6,
    dest_dir = NC_DIR,
    status_fun = default_status_fun
) {
  latest_key <- get_latest_lstf_key(
    bucket = bucket,
    product = product,
    hours_back = hours_back,
    status_fun = status_fun
  )

  latest_path <- download_s3_object(
    bucket = bucket,
    key = latest_key,
    dest_dir = dest_dir,
    status_fun = status_fun
  )

  if (is.na(latest_path) || !file.exists(latest_path)) {
    stop("Could not download the latest LSTF file.")
  }

  list(
    key = latest_key,
    path = latest_path,
    bucket = bucket
  )
}

lstf_download_latest_for_position <- function(
    position = "EAST",
    download_dir = NC_DIR,
    product = PRODUCT,
    hours_back = LSTF_LATEST_LOOKBACK_HOURS,
    status_fun = default_status_fun
) {
  lstf_check_goes_core()

  position <- toupper(as.character(position[[1]]))

  if (!position %in% c("EAST", "WEST")) {
    stop("Invalid satellite position. Use EAST or WEST.")
  }

  hours_back <- suppressWarnings(as.integer(hours_back[[1]]))

  if (is.na(hours_back) || hours_back < 1) {
    hours_back <- LSTF_LATEST_LOOKBACK_HOURS
  }

  hours_back <- min(hours_back, 72L)

  download_dir <- lstf_normalize_download_dir(download_dir)

  core_resolve_satellite <- lstf_goes_core_function("goes_resolve_satellite")
  core_satellite_code <- lstf_goes_core_function("goes_satellite_code")

  now_utc <- lubridate::with_tz(Sys.time(), "UTC")

  times <- seq(
    from = now_utc - lubridate::hours(hours_back),
    to = now_utc,
    by = "1 hour"
  )

  times <- sort(times)

  status_fun("Searching for the latest available LSTF file...")
  status_fun(paste("Position:", position))
  # Internal lookback deliberately not displayed in the UI/status log.

  candidates <- list()

  for (tt in times) {
    tt <- lubridate::with_tz(tt, "UTC")
    d <- as.Date(tt, tz = "UTC")

    sat <- core_resolve_satellite(position, d)
    bucket_now <- sat$bucket
    satellite_now <- sat$satellite
    goes_code <- core_satellite_code(satellite_now)

    px <- make_goes_prefix(tt, product = product)

    status_fun(paste("Listando:", bucket_now, "/", px))

    keys <- list_s3_keys(bucket_now, px)
    keys <- keys[stringr::str_detect(keys, "\\.nc$")]

    if (length(keys) > 0 && !is.null(goes_code) && nzchar(goes_code)) {
      keys <- keys[grepl(paste0("_", goes_code, "_s"), basename(keys), fixed = TRUE)]
    }

    if (length(keys) > 0) {
      candidates[[length(candidates) + 1L]] <- data.frame(
        bucket = bucket_now,
        key = keys,
        satellite = satellite_now,
        file = basename(keys),
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(candidates) == 0) {
    stop("No available LSTF file was found.")
  }

  candidates <- do.call(rbind, candidates)
  candidates$start_time_utc <- lstf_parse_goes_start_time_from_file(candidates$file)

  candidates <- candidates[
    !is.na(candidates$start_time_utc),
    ,
    drop = FALSE
  ]

  if (nrow(candidates) == 0) {
    stop("Files were found, but the date/time could not be parsed from the name.")
  }

  candidates <- candidates[
    order(candidates$start_time_utc, candidates$key, decreasing = TRUE),
    ,
    drop = FALSE
  ]

  latest <- candidates[1, , drop = FALSE]

  status_fun(paste("Latest available file:", latest$file[[1]]))
  status_fun(paste("UTC time:", format(latest$start_time_utc[[1]], "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")))

  latest_path <- download_s3_object(
    bucket = latest$bucket[[1]],
    key = latest$key[[1]],
    dest_dir = download_dir,
    status_fun = status_fun
  )

  if (is.na(latest_path) || !file.exists(latest_path)) {
    stop("Could not download the latest LSTF file.")
  }

  list(
    key = latest$key[[1]],
    path = normalizePath(latest_path, winslash = "/", mustWork = TRUE),
    bucket = latest$bucket[[1]],
    satellite = latest$satellite[[1]],
    start_time_utc = latest$start_time_utc[[1]]
  )
}


lstf_candidate_row_from_file <- function(
    path,
    position = "EAST",
    bucket = NA_character_,
    satellite = NA_character_,
    key = NA_character_,
    start_time_utc = NA
) {
  if (is.null(path) || length(path) == 0 || is.na(path[[1]]) || !nzchar(path[[1]]) || !file.exists(path[[1]])) {
    return(data.frame())
  }

  path <- normalizePath(path[[1]], winslash = "/", mustWork = TRUE)
  file_name <- basename(path)
  size_mb <- round(file.info(path)$size / 1024^2, 3)

  if (is.null(start_time_utc) || length(start_time_utc) == 0 || is.na(start_time_utc[[1]])) {
    start_time_utc <- lstf_parse_goes_start_time_from_file(file_name)
  }

  if (is.null(key) || length(key) == 0 || is.na(key[[1]]) || !nzchar(key[[1]])) {
    key <- file_name
  }

  date_utc <- if (!is.na(start_time_utc[[1]])) {
    as.character(as.Date(start_time_utc[[1]], tz = "UTC"))
  } else {
    NA_character_
  }

  hour_utc <- if (!is.na(start_time_utc[[1]])) {
    format(start_time_utc[[1]], "%H", tz = "UTC")
  } else {
    NA_character_
  }

  short_label <- if (!is.na(start_time_utc[[1]])) {
    paste0(format(start_time_utc[[1]], "%Y-%m-%d %H:%M UTC", tz = "UTC"), " | ", size_mb, " MB")
  } else {
    paste0(file_name, " | ", size_mb, " MB")
  }

  data.frame(
    path = path,
    file = file_name,
    size_mb = size_mb,
    start_time_utc = start_time_utc,
    position = position,
    date_utc = date_utc,
    hour_utc = hour_utc,
    slot_key = paste(date_utc, hour_utc, sep = "|"),
    satellite = satellite,
    bucket = bucket,
    key = key,
    short_label = short_label,
    label = paste0(short_label, " | ", file_name),
    stringsAsFactors = FALSE
  )
}


# ============================================================
# 6) RASTER A PNG
# Se conserva por compatibilidad, aunque v05 no lo usa para generar
# los PNG principales. Python pipeline genera los outputs en data_proc.
# ============================================================

raster_to_png <- function(
    r,
    output_png,
    min_c = LST_COLOR_MIN_C,
    max_c = LST_COLOR_MAX_C,
    opacity = 1,
    flip_vertical = FALSE,
    status_fun = default_status_fun
) {
  status_fun(paste("Convirtiendo raster a PNG:", basename(output_png)))

  m <- terra::as.matrix(r, wide = TRUE)

  if (isTRUE(flip_vertical)) {
    m <- m[nrow(m):1, ]
  }

  m_clamped <- pmin(pmax(m, min_c), max_c)

  z <- (m_clamped - min_c) / (max_c - min_c)
  z[z < 0] <- 0
  z[z > 1] <- 1

  pal <- lst_palette(256)
  rgb <- grDevices::col2rgb(pal) / 255

  idx <- floor(z * 255) + 1
  idx[is.na(idx)] <- 1

  img <- array(0, dim = c(nrow(m), ncol(m), 4))

  img[, , 1] <- matrix(rgb[1, idx], nrow = nrow(m), ncol = ncol(m))
  img[, , 2] <- matrix(rgb[2, idx], nrow = nrow(m), ncol = ncol(m))
  img[, , 3] <- matrix(rgb[3, idx], nrow = nrow(m), ncol = ncol(m))

  img[, , 4] <- ifelse(is.na(m), 0, opacity)

  png::writePNG(img, target = output_png)

  status_fun(paste("PNG creado:", basename(output_png)))

  invisible(output_png)
}


# ============================================================
# 7) ESTADÍSTICAS
# ============================================================

compute_lst_statistics <- function(
    r_stats,
    r_nc,
    nc_filename = NA_character_,
    status_fun = default_status_fun
) {
  status_fun("Computing general details for the original NetCDF...")
  status_fun("Computing pixel details for the original NetCDF...")
  status_fun("Computing position and dispersion statistics...")

  nc_rows <- terra::nrow(r_nc)
  nc_cols <- terra::ncol(r_nc)
  nc_total <- terra::ncell(r_nc)

  nc_res <- terra::res(r_nc)
  wgs84_res <- terra::res(r_stats)

  nc_res_x <- as.numeric(nc_res[1])
  nc_res_y <- as.numeric(nc_res[2])

  wgs84_res_x <- as.numeric(wgs84_res[1])
  wgs84_res_y <- as.numeric(wgs84_res[2])

  general_info <- data.frame(
    Measure = c(
      "File name",
      "Original X resolution, meters",
      "Original Y resolution, meters",
      "WGS84 X resolution, degrees",
      "WGS84 Y resolution, degrees",
      "Pixel rows",
      "Pixel columns"
    ),
    Value = c(
      nc_filename,
      round(nc_res_x, 4),
      round(nc_res_y, 4),
      round(wgs84_res_x, 6),
      round(wgs84_res_y, 6),
      nc_rows,
      nc_cols
    )
  )

  nc_na <- terra::global(
    is.na(r_nc),
    fun = "sum",
    na.rm = TRUE
  )[1, 1]

  nc_na <- as.numeric(nc_na)
  nc_valid <- nc_total - nc_na

  pixel_info <- data.frame(
    Measure = c(
      "Total number of pixels",
      "Number of no-data pixels",
      "Number of valid-data pixels"
    ),
    n = c(
      nc_total,
      nc_na,
      nc_valid
    ),
    Percentage = c(
      100,
      round((nc_na / nc_total) * 100, 4),
      round((nc_valid / nc_total) * 100, 4)
    )
  )

  vals <- terra::values(r_stats, mat = FALSE)
  vals <- vals[is.finite(vals)]

  if (length(vals) == 0) {
    empty <- data.frame(
      Measure = character(),
      Value = numeric()
    )

    return(list(
      general_info = general_info,
      pixel_info = pixel_info,
      position_stats = empty,
      dispersion_stats = empty,
      hist_values = numeric()
    ))
  }

  n_valid <- length(vals)

  qs <- stats::quantile(
    vals,
    probs = c(0, 0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99, 1),
    na.rm = TRUE,
    names = FALSE
  )

  position_stats <- data.frame(
    Measure = c(
      "n",
      "Minimum",
      "Percentile 1",
      "Percentile 5",
      "First quartile",
      "Mean",
      "Median",
      "Third quartile",
      "Percentile 95",
      "Percentile 99",
      "Maximum"
    ),
    Value = c(
      n_valid,
      qs[1],
      qs[2],
      qs[3],
      qs[4],
      mean(vals),
      qs[5],
      qs[6],
      qs[7],
      qs[8],
      qs[9]
    )
  )

  dispersion_stats <- data.frame(
    Measure = c(
      "n",
      "Standard deviation",
      "Variance",
      "Interquartile range",
      "Range",
      "Median absolute deviation",
      "Coefficient of variation"
    ),
    Value = c(
      n_valid,
      stats::sd(vals),
      stats::var(vals),
      stats::IQR(vals),
      diff(range(vals)),
      stats::mad(vals),
      stats::sd(vals) / abs(mean(vals))
    )
  )

  position_stats$Value <- round(position_stats$Value, 4)
  dispersion_stats$Value <- round(dispersion_stats$Value, 4)

  set.seed(123)

  hist_values <- if (length(vals) > 300000) {
    sample(vals, 300000)
  } else {
    vals
  }

  list(
    general_info = general_info,
    pixel_info = pixel_info,
    position_stats = position_stats,
    dispersion_stats = dispersion_stats,
    hist_values = hist_values
  )
}

lstf_compute_statistics_from_pipeline <- function(
    nc_file,
    wgs84_tif,
    nc_filename = NA_character_,
    status_fun = default_status_fun
) {
  if (is.na(wgs84_tif) || !file.exists(wgs84_tif)) {
    status_fun("There is no WGS84 GeoTIFF for statistics. Empty tables will be returned.")

    return(list(
      general_info = data.frame(Measure = "No data", Value = ""),
      pixel_info = data.frame(Measure = "No data", n = "", Percentage = ""),
      position_stats = data.frame(Measure = "No data", Value = ""),
      dispersion_stats = data.frame(Measure = "No data", Value = ""),
      hist_values = numeric()
    ))
  }

  status_fun("Reading WGS84 GeoTIFF generated by Python for statistics...")

  r_wgs84 <- terra::rast(wgs84_tif)

  r_nc <- tryCatch({
    s <- terra::sds(nc_file)
    s_names <- names(s)
    i_lst <- which(s_names == "LST")

    if (length(i_lst) == 0) {
      i_lst <- grep("LST", s_names)
    }

    if (length(i_lst) == 0) {
      NULL
    } else {
      r0 <- s[[i_lst[[1]]]]
      r0 <- r0 - 273.15
      r0 <- terra::ifel(r0 < -100 | r0 > 100, NA, r0)
      r0
    }
  }, error = function(e) {
    NULL
  })

  if (is.null(r_nc)) {
    r_nc <- r_wgs84
  }

  compute_lst_statistics(
    r_stats = r_wgs84,
    r_nc = r_nc,
    nc_filename = nc_filename,
    status_fun = status_fun
  )
}


# ============================================================
# 8) PROCESAMIENTO LSTF
# v05: el procesamiento principal se hace en Python; la UI separa modo rápido y manual.
# ============================================================

lstf_process_existing_nc <- function(
    nc_file,
    source_label = NA_character_,
    status_fun = default_status_fun,
    data_proc_resource_path = DATA_PROC_RESOURCE_PATH
) {
  if (is.null(nc_file) || length(nc_file) == 0 || !nzchar(nc_file)) {
    stop("No local NetCDF file was provided.")
  }

  if (!file.exists(nc_file)) {
    stop("The local NetCDF file does not exist: ", nc_file)
  }

  nc_file_norm <- normalizePath(
    nc_file,
    winslash = "/",
    mustWork = TRUE
  )

  data_proc_dir <- lstf_data_proc_from_nc(nc_file_norm)

  status_fun("NetCDF file ready.")
  status_fun(paste("NC:", basename(nc_file_norm)))
  status_fun(paste("data_proc:", data_proc_dir))
  status_fun("Running Python LSTF pipeline...")

  data_proc_resource_path <- lstf_make_instance_key(
    data_proc_resource_path,
    fallback = DATA_PROC_RESOURCE_PATH
  )

  lstf_set_data_proc_resource_path(
    data_proc_dir,
    resource_path = data_proc_resource_path
  )

  pipeline <- lstf_run_python_pipeline(
    nc_file = nc_file_norm,
    data_proc_dir = data_proc_dir,
    overwrite = FALSE,
    fnps = c("fnp01", "fnp02"),
    echo_logs = TRUE
  )

  manifest <- pipeline$manifest

  if (!isTRUE(manifest$success)) {
    stop(
      "The Python pipeline did not finish correctly. Status: ",
      manifest$status,
      "\nError: ",
      manifest$error
    )
  }

  status_fun(paste("Pipeline finished:", manifest$status))
  status_fun(paste("Manifest:", manifest$manifest_path))

  goes_png <- lstf_first_existing_output(
    manifest,
    c("goes_native_color_png", "goes_native_grey_png")
  )

  wgs84_png <- lstf_first_existing_output(
    manifest,
    c("wgs84_color_png", "wgs84_grey_png")
  )

  # Mercator ahora debe venir generado por el pipeline Python.
  # Se prefiere el PNG color y se usa el gris como fallback.
  mercator_png <- lstf_first_existing_output(
    manifest,
    c("mercator_color_png", "mercator_grey_png")
  )

  wgs84_tif <- lstf_first_existing_output(
    manifest,
    c("wgs84_grey_tif", "wgs84_color_tif")
  )

  if (is.na(goes_png) || !file.exists(goes_png)) {
    stop("The pipeline finished, but no native GOES PNG was found in the manifest.")
  }

  if (is.na(wgs84_png) || !file.exists(wgs84_png)) {
    stop("The pipeline finished, but no WGS84 PNG was found in the manifest.")
  }

  if (is.na(mercator_png) || !file.exists(mercator_png)) {
    stop("The pipeline finished, but no Mercator PNG was found in the manifest.")
  }

  status_fun(paste("PNG GOES:", basename(goes_png)))
  status_fun(paste("PNG WGS84:", basename(wgs84_png)))
  status_fun(paste("PNG Mercator:", basename(mercator_png)))

  dims_goes <- lstf_png_dimensions(goes_png)

  status_fun("Reading charts and tables generated by Python/FNP02...")

  histogram_plot_html <- lstf_first_existing_output(
    manifest,
    c("histogram_plot_html"),
    fnp_id = "fnp02"
  )

  boxplot_plot_html <- lstf_first_existing_output(
    manifest,
    c("boxplot_plot_html"),
    fnp_id = "fnp02"
  )

  histogram_plot_png <- lstf_first_existing_output(
    manifest,
    c("histogram_plot_png"),
    fnp_id = "fnp02"
  )

  boxplot_plot_png <- lstf_first_existing_output(
    manifest,
    c("boxplot_plot_png"),
    fnp_id = "fnp02"
  )

  if (is.na(histogram_plot_html) || !file.exists(histogram_plot_html)) {
    stop("The pipeline finished, but the FNP02 histogram HTML was not found in the manifest.")
  }

  if (is.na(boxplot_plot_html) || !file.exists(boxplot_plot_html)) {
    stop("The pipeline finished, but the FNP02 boxplot HTML was not found in the manifest.")
  }

  general_info <- lstf_read_python_table_json(
    manifest,
    "table_general_info_json",
    fnp_id = "fnp02"
  )

  pixel_info <- lstf_read_python_table_json(
    manifest,
    "table_pixel_info_json",
    fnp_id = "fnp02"
  )

  position_stats <- lstf_read_python_table_json(
    manifest,
    "table_position_stats_json",
    fnp_id = "fnp02"
  )

  dispersion_stats <- lstf_read_python_table_json(
    manifest,
    "table_dispersion_stats_json",
    fnp_id = "fnp02"
  )

  status_fun(paste("Plotly histogram:", basename(histogram_plot_html)))
  status_fun(paste("Boxplot Plotly:", basename(boxplot_plot_html)))
  status_fun("Processing complete.")

  list(
    key = ifelse(
      is.na(source_label) || !nzchar(source_label),
      basename(nc_file_norm),
      source_label
    ),
    path = nc_file_norm,
    processed = list(
      original_png = goes_png,
      original_nrow = unname(dims_goes[["nrow"]]),
      original_ncol = unname(dims_goes[["ncol"]]),
      wgs84_png = wgs84_png,
      mercator_png = mercator_png,
      data_proc_dir = data_proc_dir,
      data_proc_resource_path = data_proc_resource_path,
      manifest = manifest,
      outputs_df = lstf_outputs_df_all_from_manifest(manifest),
      manifest_path = manifest$manifest_path,
      pipeline_log_path = manifest$pipeline_log_path,
      error_log_path = manifest$error_log_path,
      histogram_plot_html = histogram_plot_html,
      histogram_plot_png = histogram_plot_png,
      boxplot_plot_html = boxplot_plot_html,
      boxplot_plot_png = boxplot_plot_png,
      general_info = general_info,
      pixel_info = pixel_info,
      position_stats = position_stats,
      dispersion_stats = dispersion_stats,
      hist_values = NULL
    )
  )
}

update_lstf_image <- function(
    bucket = BUCKET,
    product = PRODUCT,
    hours_back = 6,
    status_fun = default_status_fun
) {
  status_fun("Starting LSTF update...")

  latest <- download_latest_lstf(
    bucket = bucket,
    product = product,
    hours_back = hours_back,
    status_fun = status_fun
  )

  status_fun("NetCDF file ready. Starting Python processing...")

  processed <- lstf_process_existing_nc(
    nc_file = latest$path,
    source_label = latest$key,
    status_fun = status_fun
  )

  status_fun("Processing complete.")

  processed
}


# ============================================================
# 9B) SELECCIÓN DE FUENTE LSTF
#     - Archivo local .nc
#     - Fecha/hora UTC usando goes_downloader_core.R
# ============================================================

lstf_goes_core_function <- function(fn) {
  if (exists(fn, mode = "function", inherits = TRUE)) {
    return(get(fn, mode = "function", inherits = TRUE))
  }

  ns_candidates <- c(
    "legionGOES.downloader",
    loadedNamespaces()
  )

  ns_candidates <- unique(ns_candidates)

  for (ns_name in ns_candidates) {
    ns <- tryCatch(asNamespace(ns_name), error = function(e) NULL)

    if (!is.null(ns) && exists(fn, envir = ns, mode = "function", inherits = FALSE)) {
      return(get(fn, envir = ns, mode = "function", inherits = FALSE))
    }
  }

  NULL
}

lstf_check_goes_core <- function() {
  required <- c(
    "goes_prepare_download_plan",
    "goes_download_plan",
    "goes_resolve_satellite",
    "goes_satellite_code"
  )

  missing <- required[
    !vapply(
      required,
      function(fn) !is.null(lstf_goes_core_function(fn)),
      logical(1)
    )
  ]

  if (length(missing) > 0) {
    stop(
      "Missing GOES core functions. Load goes_downloader_core.R first or load/install the updated legionGOES.downloader package. Missing: ",
      paste(missing, collapse = ", ")
    )
  }

  invisible(TRUE)
}

lstf_download_by_utc_date_core <- function(
    position = "EAST",
    date_utc,
    hour_utc,
    download_dir = NC_DIR,
    status_fun = default_status_fun
) {
  lstf_check_goes_core()

  date_utc <- as.Date(date_utc)

  if (is.na(date_utc)) {
    stop("Invalid UTC date.")
  }

  hour_utc <- sprintf("%02d", as.integer(hour_utc))

  if (is.na(as.integer(hour_utc)) || as.integer(hour_utc) < 0 || as.integer(hour_utc) > 23) {
    stop("Invalid UTC hour.")
  }

  product_times <- list(
    list(
      product = "LSTF",
      hour = hour_utc,
      minute = "FIRST",
      second = "FIRST"
    )
  )

  status_fun("Preparing LSTF download plan with goes_downloader_core.R...")
  status_fun(paste("Position:", position))
  status_fun(paste("UTC date:", as.character(date_utc)))
  status_fun(paste("UTC hour:", hour_utc))

  core_prepare_download_plan <- lstf_goes_core_function("goes_prepare_download_plan")
  core_download_plan <- lstf_goes_core_function("goes_download_plan")

  prepared <- core_prepare_download_plan(
    position = position,
    year = as.integer(format(date_utc, "%Y")),
    date_format = "gregorian",
    month = as.integer(format(date_utc, "%m")),
    day = as.integer(format(date_utc, "%d")),
    product_times = product_times,
    download_dir = download_dir
  )

  verification <- prepared$verification_table
  plan <- prepared$download_plan

  if (is.null(verification) || nrow(verification) == 0) {
    stop("Could not prepare LSTF verification.")
  }

  download_result <- NULL

  if (!is.null(plan) && nrow(plan) > 0) {
    status_fun("Downloading LSTF file using the plan generated by the core...")

    download_result <- core_download_plan(
      plan = plan,
      overwrite = TRUE,
      status_fun = status_fun
    )

    candidate <- plan$destination[[1]]

    if (!file.exists(candidate)) {
      stop("The plan indicated a download, but the file does not exist after downloading: ", candidate)
    }

    return(list(
      key = plan$online_key[[1]],
      path = normalizePath(candidate, winslash = "/", mustWork = TRUE),
      prepared = prepared,
      download_result = download_result
    ))
  }

  local_ok <- verification[
    isTRUE(verification$local_found) |
      (!is.na(verification$local_found) & verification$local_found),
    ,
    drop = FALSE
  ]

  if (nrow(local_ok) > 0 && !is.na(local_ok$local_path[[1]]) && file.exists(local_ok$local_path[[1]])) {
    status_fun("The file already exists locally and matches the online file. Reusing it.")

    return(list(
      key = ifelse(
        !is.na(local_ok$online_key[[1]]) && nzchar(local_ok$online_key[[1]]),
        local_ok$online_key[[1]],
        local_ok$local_file[[1]]
      ),
      path = normalizePath(local_ok$local_path[[1]], winslash = "/", mustWork = TRUE),
      prepared = prepared,
      download_result = download_result
    ))
  }

  no_online <- verification[
    !isTRUE(verification$online_found) &
      (is.na(verification$online_found) | !verification$online_found),
    ,
    drop = FALSE
  ]

  if (nrow(no_online) > 0) {
    stop("No online LSTF file was found for that UTC date/hour.")
  }

  stop("There is no usable local LSTF file and no pending download for that date/hour.")
}

lstf_update_from_core_date <- function(
    position = "EAST",
    date_utc,
    hour_utc,
    download_dir = NC_DIR,
    status_fun = default_status_fun
) {
  status_fun("Starting LSTF selection by UTC date/hour...")

  downloaded <- lstf_download_by_utc_date_core(
    position = position,
    date_utc = date_utc,
    hour_utc = hour_utc,
    download_dir = download_dir,
    status_fun = status_fun
  )

  lstf_process_existing_nc(
    nc_file = downloaded$path,
    source_label = downloaded$key,
    status_fun = status_fun
  )
}

lstf_normalize_download_dir <- function(download_dir) {
  if (is.null(download_dir) || length(download_dir) == 0 || !nzchar(trimws(download_dir[[1]]))) {
    stop("str_folder_path_data_raw is required for this LSTF module.")
  }

  download_dir <- normalizePath(
    trimws(download_dir[[1]]),
    winslash = "/",
    mustWork = FALSE
  )

  dir.create(download_dir, recursive = TRUE, showWarnings = FALSE)

  normalizePath(download_dir, winslash = "/", mustWork = TRUE)
}

lstf_list_local_nc_files_in_download_dir <- function(download_dir) {
  download_dir <- normalizePath(download_dir, winslash = "/", mustWork = TRUE)

  paths <- list.files(
    download_dir,
    pattern = "\\.nc$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(paths) == 0) {
    return(data.frame(
      path = character(),
      label = character(),
      file = character(),
      size_mb = numeric(),
      modified = as.POSIXct(character()),
      stringsAsFactors = FALSE
    ))
  }

  paths <- normalizePath(paths, winslash = "/", mustWork = FALSE)

  is_lstf <- grepl("ABI-L2-LSTF|LSTF", basename(paths), ignore.case = TRUE) |
    grepl("ABI-L2-LSTF", paths, ignore.case = TRUE)

  paths <- paths[is_lstf]

  if (length(paths) == 0) {
    return(data.frame(
      path = character(),
      label = character(),
      file = character(),
      size_mb = numeric(),
      modified = as.POSIXct(character()),
      stringsAsFactors = FALSE
    ))
  }

  info <- file.info(paths)
  rel <- sub(
    pattern = paste0("^", gsub("([\\.\\^\\$\\|\\(\\)\\[\\]\\*\\+\\?\\{\\}])", "\\\\\\1", download_dir), "/?"),
    replacement = "",
    x = paths
  )

  out <- data.frame(
    path = paths,
    label = paste0(rel, "  (", round(info$size / 1024^2, 2), " MB)"),
    file = basename(paths),
    size_mb = round(info$size / 1024^2, 3),
    modified = info$mtime,
    stringsAsFactors = FALSE
  )

  out <- out[order(out$modified, decreasing = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}

lstf_parse_goes_start_time_from_file <- function(file) {
  stamp <- sub("^.*_s([0-9]{13,14}).*$", "\\1", basename(file))

  out <- rep(
    as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"),
    length(file)
  )

  ok <- grepl("^[0-9]{13,14}$", stamp)

  if (!any(ok)) {
    return(out)
  }

  stamp_ok <- stamp[ok]

  year <- as.integer(substr(stamp_ok, 1, 4))
  jday <- as.integer(substr(stamp_ok, 5, 7))
  hour <- as.integer(substr(stamp_ok, 8, 9))
  minute <- as.integer(substr(stamp_ok, 10, 11))
  second <- as.integer(substr(stamp_ok, 12, 13))

  day <- as.Date(
    jday - 1,
    origin = sprintf("%04d-01-01", year)
  )

  out[ok] <- as.POSIXct(
    paste(day, sprintf("%02d:%02d:%02d", hour, minute, second)),
    tz = "UTC"
  )

  out
}

lstf_make_date_sequence <- function(date_mode, single_date, date_range) {
  date_mode <- as.character(if (is.null(date_mode) || length(date_mode) == 0) "single" else date_mode[[1]])

  if (identical(date_mode, "single")) {
    d <- as.Date(single_date)

    if (is.na(d)) {
      stop("Invalid UTC date.")
    }

    return(d)
  }

  dr <- as.Date(date_range)

  if (length(dr) < 2 || any(is.na(dr))) {
    stop("Invalid UTC date range.")
  }

  if (dr[[2]] < dr[[1]]) {
    stop("The UTC date range end cannot be earlier than the start.")
  }

  seq.Date(from = dr[[1]], to = dr[[2]], by = "day")
}

lstf_make_requested_slots <- function(dates_utc, hour_utc = "ALL") {
  dates_utc <- as.Date(dates_utc)
  dates_utc <- dates_utc[!is.na(dates_utc)]

  if (length(dates_utc) == 0) {
    stop("No valid UTC dates were provided.")
  }

  if (is.null(hour_utc) || length(hour_utc) == 0) {
    hour_utc <- "ALL"
  }

  hour_utc <- as.character(hour_utc[[1]])

  hours <- if (identical(hour_utc, "ALL")) {
    sprintf("%02d", 0:23)
  } else {
    hh <- as.integer(hour_utc)

    if (is.na(hh) || hh < 0 || hh > 23) {
      stop("Invalid UTC hour.")
    }

    sprintf("%02d", hh)
  }

  grid <- expand.grid(
    date_utc = as.character(dates_utc),
    hour_utc = hours,
    stringsAsFactors = FALSE
  )

  grid$slot_key <- paste(grid$date_utc, grid$hour_utc, sep = "|")
  grid
}

lstf_filter_local_candidates <- function(
    download_dir,
    position = "EAST",
    dates_utc,
    hour_utc = "ALL"
) {
  files <- lstf_list_local_nc_files_in_download_dir(download_dir)

  if (is.null(files) || nrow(files) == 0) {
    return(files)
  }

  dates_utc <- as.Date(dates_utc)
  dates_utc <- dates_utc[!is.na(dates_utc)]

  if (length(dates_utc) == 0) {
    stop("Invalid UTC date selection.")
  }

  if (is.null(hour_utc) || length(hour_utc) == 0) {
    hour_utc <- "ALL"
  }

  hour_utc <- as.character(hour_utc[[1]])

  if (!identical(hour_utc, "ALL")) {
    hh <- as.integer(hour_utc)

    if (is.na(hh) || hh < 0 || hh > 23) {
      stop("Invalid UTC hour.")
    }

    hour_utc <- sprintf("%02d", hh)
  }

  core_resolve_satellite <- lstf_goes_core_function("goes_resolve_satellite")
  core_satellite_code <- lstf_goes_core_function("goes_satellite_code")

  start_time <- lstf_parse_goes_start_time_from_file(files$file)
  file_date <- as.Date(start_time, tz = "UTC")
  file_hour <- format(start_time, "%H", tz = "UTC")

  keep_date <- !is.na(start_time) & file_date %in% dates_utc
  keep_hour <- if (identical(hour_utc, "ALL")) {
    rep(TRUE, length(start_time))
  } else {
    file_hour == hour_utc
  }

  keep_sat <- rep(FALSE, length(start_time))

  valid_dates <- unique(file_date[keep_date & !is.na(file_date)])

  for (d_chr in as.character(valid_dates)) {
    d <- as.Date(d_chr)
    sat <- core_resolve_satellite(position, d)
    goes_code <- core_satellite_code(sat$satellite)
    idx <- which(file_date == d)
    keep_sat[idx] <- grepl(paste0("_", goes_code, "_s"), files$file[idx], fixed = TRUE)
  }

  keep <- keep_date & keep_hour & keep_sat
  out <- files[keep, , drop = FALSE]

  if (nrow(out) == 0) {
    return(out)
  }

  start_time_keep <- start_time[keep]
  out$start_time_utc <- start_time_keep
  out$position <- position
  out$date_utc <- as.character(as.Date(start_time_keep, tz = "UTC"))
  out$hour_utc <- format(start_time_keep, "%H", tz = "UTC")
  out$slot_key <- paste(out$date_utc, out$hour_utc, sep = "|")

  out$satellite <- NA_character_
  out$bucket <- NA_character_

  for (d_chr in as.character(unique(as.Date(out$date_utc)))) {
    d <- as.Date(d_chr)
    sat <- core_resolve_satellite(position, d)
    idx <- as.Date(out$date_utc) == d
    out$satellite[idx] <- sat$satellite
    out$bucket[idx] <- sat$bucket
  }

  out <- out[order(out$start_time_utc, out$file), , drop = FALSE]

  out$short_label <- paste0(
    sprintf("%03d", seq_len(nrow(out))),
    " | ",
    format(out$start_time_utc, "%Y-%m-%d %H:%M UTC", tz = "UTC"),
    " | ",
    out$size_mb,
    " MB"
  )

  out$label <- paste0(
    out$short_label,
    " | ",
    out$file
  )

  rownames(out) <- NULL
  out
}

lstf_search_or_download_selection <- function(
    download_dir,
    position = "EAST",
    date_mode = "single",
    single_date_utc,
    date_range_utc,
    hour_utc = "ALL",
    search_action = "local_download",
    status_fun = default_status_fun
) {
  lstf_check_goes_core()

  dates_utc <- lstf_make_date_sequence(
    date_mode = date_mode,
    single_date = single_date_utc,
    date_range = date_range_utc
  )

  requested_slots <- lstf_make_requested_slots(
    dates_utc = dates_utc,
    hour_utc = hour_utc
  )

  status_fun("Searching local LSTF files in the configured download folder...")
  status_fun(paste("UTC days:", paste(as.character(dates_utc), collapse = ", ")))
  status_fun(paste("UTC hour:", as.character(hour_utc)))

  local_candidates <- lstf_filter_local_candidates(
    download_dir = download_dir,
    position = position,
    dates_utc = dates_utc,
    hour_utc = hour_utc
  )

  local_slots <- if (!is.null(local_candidates) && nrow(local_candidates) > 0) {
    unique(local_candidates$slot_key)
  } else {
    character()
  }

  missing_slots <- requested_slots[
    !requested_slots$slot_key %in% local_slots,
    ,
    drop = FALSE
  ]

  if (identical(search_action, "local_only")) {
    status_fun(paste("Local LSTF files found:", nrow(local_candidates)))
    status_fun("Search mode is local only. No download was attempted.")

    return(list(
      candidates = local_candidates,
      downloaded = FALSE,
      requested_slots = requested_slots,
      missing_slots = missing_slots
    ))
  }

  # --------------------------------------------------------------------------
  # Local/download mode
  # --------------------------------------------------------------------------
  # Previous behavior:
  #   - If at least one local file existed, no remote check was attempted.
  #   - If no local file existed and hour_utc = ALL, only the first requested
  #     slot was downloaded, usually 00 UTC.
  #
  # New behavior:
  #   - Keep all local files already available.
  #   - For local/download mode, attempt every missing requested slot.
  #   - After the remote check, refresh the local candidate list so the selector
  #     shows everything available locally and remotely.
  # --------------------------------------------------------------------------

  n_local_before <- if (is.null(local_candidates)) 0L else nrow(local_candidates)

  status_fun(paste("Local LSTF files found:", n_local_before))

  if (nrow(missing_slots) == 0) {
    status_fun("All requested LSTF slots are already available locally.")

    return(list(
      candidates = local_candidates,
      downloaded = FALSE,
      requested_slots = requested_slots,
      missing_slots = missing_slots
    ))
  }

  slots_to_download <- missing_slots

  status_fun(paste(
    "Remote verification/download mode enabled.",
    "Missing requested slots:",
    nrow(slots_to_download)
  ))

  if (identical(as.character(hour_utc[[1]]), "ALL")) {
    status_fun(
      "UTC hour is ALL: attempting every missing hour in the selected date/range."
    )
  }

  downloaded_any <- FALSE

  for (i in seq_len(nrow(slots_to_download))) {
    slot_date <- as.Date(slots_to_download$date_utc[[i]])
    slot_hour <- slots_to_download$hour_utc[[i]]

    status_fun(paste0(
      "Checking/downloading slot [", i, "/", nrow(slots_to_download), "]: ",
      slots_to_download$date_utc[[i]], " ", slot_hour, ":00 UTC"
    ))

    # Defensive re-check just before downloading, to avoid repeated downloads
    # if the file appeared locally after the first scan.
    slot_local <- lstf_filter_local_candidates(
      download_dir = download_dir,
      position = position,
      dates_utc = slot_date,
      hour_utc = slot_hour
    )

    if (!is.null(slot_local) && nrow(slot_local) > 0) {
      status_fun("The slot is already available locally. Skipping download.")
      next
    }

    downloaded_slot <- tryCatch({
      lstf_download_by_utc_date_core(
        position = position,
        date_utc = slot_date,
        hour_utc = slot_hour,
        download_dir = download_dir,
        status_fun = status_fun
      )
    }, error = function(e) {
      status_fun(paste("Slot not downloaded:", conditionMessage(e)))
      NULL
    })

    if (!is.null(downloaded_slot)) {
      downloaded_any <- TRUE
    }
  }

  status_fun("Remote check/download attempt finished. Refreshing local candidate list...")

  local_candidates <- lstf_filter_local_candidates(
    download_dir = download_dir,
    position = position,
    dates_utc = dates_utc,
    hour_utc = hour_utc
  )

  local_slots_after <- if (!is.null(local_candidates) && nrow(local_candidates) > 0) {
    unique(local_candidates$slot_key)
  } else {
    character()
  }

  missing_slots_after <- requested_slots[
    !requested_slots$slot_key %in% local_slots_after,
    ,
    drop = FALSE
  ]

  if (!is.null(local_candidates) && nrow(local_candidates) > 0) {
    status_fun(paste("Available LSTF files for selection:", nrow(local_candidates)))
  } else {
    status_fun("No local LSTF file is available for the selected criteria.")
  }

  if (nrow(missing_slots_after) > 0) {
    status_fun(paste(
      "Some requested slots are still unavailable locally:",
      nrow(missing_slots_after)
    ))
  } else {
    status_fun("All requested slots are now available locally.")
  }

  list(
    candidates = local_candidates,
    downloaded = downloaded_any,
    requested_slots = requested_slots,
    missing_slots = missing_slots_after
  )
}


# ============================================================
# 9C) TIME ZONE HELPERS
# ============================================================

lstf_system_timezone <- function() {
  tz <- Sys.timezone()

  if (is.na(tz) || !nzchar(tz)) {
    tz <- "UTC"
  }

  tz
}

lstf_resolve_timezone <- function(tz_value) {
  if (is.null(tz_value) || length(tz_value) == 0 || is.na(tz_value[[1]]) || !nzchar(tz_value[[1]])) {
    return(lstf_system_timezone())
  }

  tz_value <- as.character(tz_value[[1]])

  if (identical(tz_value, "__system__")) {
    return(lstf_system_timezone())
  }

  if (!tz_value %in% OlsonNames()) {
    return("UTC")
  }

  tz_value
}

lstf_format_time_for_timezone <- function(tz_value) {
  tz <- lstf_resolve_timezone(tz_value)
  paste0(format(lubridate::with_tz(Sys.time(), tz), "%Y-%m-%d %H:%M:%S %Z", tz = tz), " | ", tz)
}

# ============================================================
# 10) MÓDULO UI LSTF
# ============================================================

mod_goes_lstf_05_python_ui <- function(
    id,
    home_button_left = "20px",
    home_button_bottom = "20px"
) {
  ns <- NS(id)
  js_id <- gsub("[^A-Za-z0-9_]", "_", id)

  default_other_tz <- lstf_system_timezone()

  if (!default_other_tz %in% unname(LSTF_TIMEZONE_CHOICES)) {
    default_other_tz <- "__system__"
  }

  tagList(
    tags$head(
      tags$script(src = "https://cdn.jsdelivr.net/npm/html2canvas@1.4.1/dist/html2canvas.min.js"),

      tags$style(HTML(paste0("
        *,
        *::before,
        *::after {
          box-sizing: border-box;
        }

        html,
        body {
          width: 100%;
          height: 100vh;
          min-height: 100vh;
          margin: 0 !important;
          padding: 0 !important;
          overflow: hidden !important;
          background: #000000 !important;
        }

        /* Hide a classic Shiny titlePanel() placed above this module, e.g. Mi app principal. */
        body > .container-fluid > h1:first-child,
        body > .container-fluid > h2:first-child,
        body > .container-fluid > .title:first-child {
          display: none !important;
          height: 0 !important;
          margin: 0 !important;
          padding: 0 !important;
        }

        body > .container-fluid {
          width: 100% !important;
          height: 100vh !important;
          min-height: 100vh !important;
          margin: 0 !important;
          padding: 0 !important;
          overflow: hidden !important;
        }

        .lstf-bslib-page {
          width: 100%;
          height: 100vh;
          min-height: 0;
          max-height: 100vh;
          overflow: hidden !important;
          background: #000000 !important;
        }

        .lstf-bslib-page .bslib-sidebar-layout {
          height: 100vh !important;
          min-height: 0 !important;
          max-height: 100vh !important;
          overflow: hidden !important;
        }

        .lstf-bslib-page .bslib-page-main,
        .lstf-bslib-page .bslib-sidebar-layout > main,
        .lstf-bslib-page .bslib-sidebar-layout > .main,
        .lstf-bslib-page main,
        .lstf-bslib-page .main {
          min-height: 0 !important;
          height: 100vh !important;
          max-height: 100vh !important;
          margin: 0 !important;
          padding: 0 !important;
          overflow: hidden !important;
        }

        .lstf-bslib-page .sidebar,
        .lstf-bslib-page .lstf-bslib-sidebar {
          font-family: Arial, sans-serif;
          max-height: 100vh !important;
          overflow-y: auto !important;
        }

        .lstf-bslib-page .collapse-toggle,
        .lstf-bslib-page .sidebar-toggle,
        .lstf-bslib-page button[data-bs-toggle='collapse'],
        .lstf-bslib-page .bslib-sidebar-layout > button {
          background: #00bcd4 !important;
          border-color: #00bcd4 !important;
          color: #001f24 !important;
          border-radius: 999px !important;
          font-weight: 800 !important;
          box-shadow: 0 0 0 3px rgba(0,188,212,0.28), 0 6px 18px rgba(0,0,0,0.28) !important;
        }

        .lstf-bslib-page .collapse-toggle:hover,
        .lstf-bslib-page .sidebar-toggle:hover,
        .lstf-bslib-page button[data-bs-toggle='collapse']:hover,
        .lstf-bslib-page .bslib-sidebar-layout > button:hover {
          background: #24d9ef !important;
          border-color: #24d9ef !important;
        }

        #", ns("goes_lstf_app"), " {
          width: 100%;
          height: 100vh;
          max-height: 100vh;
          min-height: 0;
          overflow: hidden;
          display: grid;
          grid-template-rows: 6px 44px minmax(0, 1fr) 6px;
          font-family: Arial, sans-serif;
          background: #000000 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-map-boundary-top {
          height: 6px;
          min-height: 6px;
          background: linear-gradient(90deg, #00bcd4, #006d77, #00bcd4);
          box-shadow: 0 1px 0 rgba(255,255,255,0.20) inset;
        }

        #", ns("goes_lstf_app"), " .lstf-map-boundary-bottom {
          height: 6px;
          min-height: 6px;
          background: linear-gradient(90deg, #006d77, #00bcd4, #006d77);
          box-shadow: 0 -1px 0 rgba(255,255,255,0.20) inset;
        }

        #", ns("goes_lstf_app"), " .lstf-map-workspace {
          position: relative;
          min-height: 0;
          width: 100%;
          height: 100%;
          overflow: hidden;
          background: #000000;
        }

        #", ns("goes_lstf_app"), " .lstf-map-host {
          position: absolute;
          inset: 0;
          width: 100%;
          height: 100%;
          min-width: 0;
          min-height: 0;
          background: #000000;
          overflow: hidden;
          display: grid;
          grid-template-columns: minmax(0, 1fr) auto;
          gap: 6px;
          padding: 6px;
        }

        #", ns("goes_lstf_app"), " .lstf-multi-map-grid {
          position: relative;
          inset: auto;
          display: grid;
          gap: 6px;
          padding: 0;
          width: 100%;
          height: 100%;
          min-width: 0;
          min-height: 0;
          overflow: hidden;
          background: #050505;
        }

        #", ns("goes_lstf_app"), " .lstf-grid-1 {
          grid-template-columns: 1fr;
          grid-template-rows: 1fr;
        }

        #", ns("goes_lstf_app"), " .lstf-grid-2 {
          grid-template-columns: repeat(2, minmax(0, 1fr));
          grid-template-rows: 1fr;
        }

        #", ns("goes_lstf_app"), " .lstf-grid-3,
        #", ns("goes_lstf_app"), " .lstf-grid-4 {
          grid-template-columns: repeat(2, minmax(0, 1fr));
          grid-template-rows: repeat(2, minmax(0, 1fr));
        }

        #", ns("goes_lstf_app"), " .lstf-map-card {
          position: relative;
          width: 100%;
          height: 100%;
          min-width: 0;
          min-height: 0;
          overflow: hidden;
          border: 1px solid rgba(0, 188, 212, 0.55);
          border-radius: 8px;
          background: #000000;
          box-shadow: 0 0 12px rgba(0,0,0,0.35);
          box-sizing: border-box;
          display: grid;
          grid-template-rows: minmax(0, 1fr);
        }

        #", ns("goes_lstf_app"), " .lstf-map-card > .shiny-bound-output,
        #", ns("goes_lstf_app"), " .lstf-map-card > .html-widget-output {
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          max-width: 100% !important;
          max-height: 100% !important;
          overflow: hidden !important;
        }

        #", ns("goes_lstf_app"), " .lstf-map-card-header {
          position: absolute;
          top: 8px;
          left: 8px;
          right: 8px;
          z-index: 750;
          display: grid;
          grid-template-columns: auto minmax(118px, 150px) minmax(145px, 190px);
          align-items: center;
          gap: 6px;
          max-width: calc(100% - 16px);
          padding: 5px 7px;
          border-radius: 10px;
          color: #e9feff;
          background: rgba(0, 29, 36, 0.82);
          border: 1px solid rgba(0, 188, 212, 0.50);
          font-size: 11px;
          font-weight: 700;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-map-card-title {
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
          min-width: 0;
        }

        #", ns("goes_lstf_app"), " .lstf-map-card-header .form-group {
          margin: 0 !important;
          padding: 0 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-map-card-header label {
          display: none !important;
        }

        #", ns("goes_lstf_app"), " .lstf-map-card-header select {
          width: 100% !important;
          max-width: 100% !important;
          height: 24px !important;
          min-height: 24px !important;
          padding: 2px 24px 2px 6px !important;
          border-radius: 6px !important;
          border: 1px solid rgba(0,188,212,0.45) !important;
          background: rgba(255,255,255,0.96) !important;
          color: #111 !important;
          font-size: 11px !important;
          line-height: 18px !important;
        }

        #", ns("goes_lstf_app"), " .lstf-matrix-host {
          display: grid !important;
          grid-template-rows: minmax(0, 1fr);
          grid-template-columns: minmax(0, 1fr);
          align-items: stretch;
          justify-items: stretch;
          width: 100%;
          height: 100%;
          min-width: 0;
          min-height: 0;
          padding: 6px;
          gap: 0;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-matrix-host > .shiny-html-output,
        #", ns("goes_lstf_app"), " #", ns("multi_map_grid_ui"), " {
          display: block !important;
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          max-width: 100% !important;
          max-height: 100% !important;
          overflow: hidden !important;
          box-sizing: border-box !important;
        }

        #", ns("goes_lstf_app"), " .lstf-matrix-grid {
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          max-width: 100% !important;
          max-height: 100% !important;
          display: grid !important;
          align-items: stretch !important;
          justify-items: stretch !important;
          grid-auto-rows: minmax(0, 1fr);
          grid-auto-columns: minmax(0, 1fr);
          gap: 6px;
          background: #050505;
          overflow: hidden;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-matrix-grid > * {
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          max-width: 100% !important;
          max-height: 100% !important;
          align-self: stretch !important;
          justify-self: stretch !important;
          box-sizing: border-box !important;
        }

        #", ns("goes_lstf_app"), " .lstf-matrix-stage {
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          max-width: 100% !important;
          max-height: 100% !important;
          display: grid !important;
          grid-template-rows: auto minmax(0, 1fr);
          gap: 6px;
          overflow: hidden !important;
          box-sizing: border-box !important;
        }

        #", ns("goes_lstf_app"), " .lstf-matrix-stage-no-top {
          grid-template-rows: minmax(0, 1fr);
        }

        #", ns("goes_lstf_app"), " .lstf-matrix-top-info-row {
          position: relative;
          width: 100%;
          min-width: 0;
          height: 72px;
          min-height: 72px;
          max-height: 72px;
          overflow: hidden;
          border: 1px solid rgba(0, 188, 212, 0.65);
          border-radius: 8px;
          background: linear-gradient(90deg, rgba(0, 34, 42, 0.96), rgba(2, 13, 17, 0.96));
          box-shadow: 0 0 12px rgba(0,0,0,0.35);
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-floating-info-item {
          position: absolute;
          z-index: 25;
          min-width: 190px;
          max-width: min(360px, 38vw);
          height: 52px;
          padding: 7px 10px;
          border-radius: 10px;
          border: 1px solid rgba(0, 225, 255, 0.78);
          background: rgba(3, 26, 33, 0.94);
          color: #efffff;
          box-shadow: 0 4px 12px rgba(0,0,0,0.38);
          cursor: grab;
          user-select: none;
          touch-action: none;
          overflow: hidden;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-floating-info-item-wide {
          min-width: 310px;
          max-width: min(520px, 52vw);
          height: 58px;
        }

        #", ns("goes_lstf_app"), " .lstf-floating-info-dragging {
          cursor: grabbing;
          border-color: #ffffff;
          box-shadow: 0 0 0 2px rgba(0, 225, 255, 0.45), 0 8px 18px rgba(0,0,0,0.52);
        }

        #", ns("goes_lstf_app"), " .lstf-floating-info-title {
          color: #7eefff;
          font-size: 10px;
          line-height: 1;
          font-weight: 900;
          letter-spacing: 0.06em;
          text-transform: uppercase;
          margin-bottom: 5px;
        }

        #", ns("goes_lstf_app"), " .lstf-floating-info-value {
          color: #ffffff;
          font-size: 12px;
          line-height: 1.25;
          font-weight: 800;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }

        #", ns("goes_lstf_app"), " .lstf-floating-info-item .lstf-info-stats {
          grid-template-columns: repeat(5, auto);
          display: grid;
          gap: 8px;
          align-items: center;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-floating-info-item .lstf-info-stat-row {
          border-bottom: 0;
          padding-bottom: 0;
          gap: 4px;
        }

        #", ns("goes_lstf_app"), " .lstf-floating-info-placeholder {
          height: 100%;
          display: flex;
          align-items: center;
          padding: 0 14px;
          color: rgba(234, 254, 255, 0.65);
          font-size: 12px;
          font-weight: 700;
        }

        #", ns("goes_lstf_app"), " .lstf-layout-size-grid {
          display: grid;
          grid-template-columns: 1fr 1fr;
          gap: 8px;
          align-items: end;
        }

        #", ns("goes_lstf_app"), " .lstf-layout-panel {
          width: min(460px, 96vw);
        }

        #", ns("goes_lstf_app"), " .lstf-layout-cell-config {
          border: 1px solid rgba(0,188,212,0.32);
          border-radius: 10px;
          padding: 8px;
          margin-bottom: 8px;
          background: rgba(255,255,255,0.045);
        }

        #", ns("goes_lstf_app"), " .lstf-layout-cell-config h4 {
          margin: 0 0 6px 0;
          color: #dffcff;
          font-size: 12px;
          font-weight: 800;
        }

        #", ns("goes_lstf_app"), " .lstf-layout-cell-config .form-group {
          margin-bottom: 7px !important;
        }

        #", ns("goes_lstf_app"), " .lstf-map-card-header {
          grid-template-columns: minmax(0, 1fr) auto !important;
          pointer-events: none;
        }

        #", ns("goes_lstf_app"), " .lstf-card-badge {
          padding: 2px 7px;
          border-radius: 999px;
          background: rgba(0,188,212,0.20);
          border: 1px solid rgba(0,188,212,0.45);
          white-space: nowrap;
          color: #e9feff;
          font-size: 10px;
          font-weight: 800;
        }

        #", ns("goes_lstf_app"), " .lstf-info-card,
        #", ns("goes_lstf_app"), " .lstf-empty-card {
          position: relative;
          width: 100%;
          height: 100%;
          min-width: 0;
          min-height: 0;
          overflow: hidden;
          border: 1px solid rgba(0,188,212,0.55);
          border-radius: 8px;
          background: rgba(4, 17, 22, 0.96);
          color: #eefcff;
          box-shadow: 0 0 12px rgba(0,0,0,0.35);
          padding: 10px;
          font-size: 11px;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-info-card > .shiny-html-output {
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          overflow: hidden !important;
        }

        #", ns("goes_lstf_app"), " .lstf-empty-card {
          display: flex;
          align-items: center;
          justify-content: center;
          color: rgba(233,254,255,0.45);
          background: rgba(255,255,255,0.025);
          border-style: dashed;
        }

        #", ns("goes_lstf_app"), " .lstf-info-card-title {
          font-size: 12px;
          font-weight: 900;
          color: #dffcff;
          margin-bottom: 8px;
          padding-bottom: 5px;
          border-bottom: 1px solid rgba(0,188,212,0.24);
        }

        #", ns("goes_lstf_app"), " .lstf-info-card-grid {
          display: grid;
          grid-template-columns: 1fr;
          gap: 6px;
        }

        #", ns("goes_lstf_app"), " .lstf-info-line {
          display: grid;
          grid-template-columns: 82px minmax(0, 1fr);
          gap: 7px;
          align-items: start;
          min-width: 0;
        }

        #", ns("goes_lstf_app"), " .lstf-info-line-name {
          color: #8fefff;
          font-weight: 800;
          white-space: nowrap;
        }

        #", ns("goes_lstf_app"), " .lstf-info-line-value {
          color: #ffffff;
          min-width: 0;
          overflow: hidden;
          text-overflow: ellipsis;
        }

        #", ns("goes_lstf_app"), " .lstf-info-card .lstf-info-stats {
          margin-top: 2px;
        }

        #", ns("goes_lstf_app"), " .lstf-info-column {
          width: min(310px, 27vw);
          min-width: 250px;
          height: 100%;
          min-height: 0;
          max-height: 100%;
          overflow: hidden;
          border: 1px solid rgba(0, 188, 212, 0.55);
          border-radius: 8px;
          background: rgba(4, 17, 22, 0.96);
          color: #eefcff;
          box-shadow: 0 0 12px rgba(0,0,0,0.35);
          display: flex;
          flex-direction: column;
        }

        #", ns("goes_lstf_app"), " .lstf-info-header {
          flex: 0 0 auto;
          padding: 7px 9px;
          background: rgba(0, 188, 212, 0.18);
          border-bottom: 1px solid rgba(0, 188, 212, 0.30);
          font-weight: 800;
          font-size: 12px;
        }

        #", ns("goes_lstf_app"), " .lstf-info-body {
          flex: 1 1 auto;
          min-height: 0;
          overflow: hidden;
          padding: 8px;
          display: grid;
          grid-template-rows: auto auto minmax(0, 1fr);
          gap: 7px;
          font-size: 11px;
        }

        #", ns("goes_lstf_app"), " .lstf-info-options {
          display: grid;
          grid-template-columns: 1fr 1fr;
          gap: 2px 8px;
          padding-bottom: 5px;
          border-bottom: 1px solid rgba(255,255,255,0.10);
        }

        #", ns("goes_lstf_app"), " .lstf-info-options .form-group,
        #", ns("goes_lstf_app"), " .lstf-info-options .checkbox {
          margin: 0 !important;
          padding: 0 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-info-options label {
          color: #eefcff !important;
          font-size: 10px !important;
          font-weight: 600 !important;
          margin: 0 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-info-options input[type='checkbox'] {
          position: static !important;
          margin: 0 4px 0 0 !important;
          opacity: 1 !important;
          display: inline-block !important;
        }

        #", ns("goes_lstf_app"), " .lstf-info-block {
          min-height: 0;
          overflow: hidden;
          padding: 6px;
          border-radius: 7px;
          background: rgba(255,255,255,0.06);
          border: 1px solid rgba(255,255,255,0.10);
        }

        #", ns("goes_lstf_app"), " .lstf-info-title {
          font-size: 10px;
          font-weight: 800;
          color: #7eefff;
          text-transform: uppercase;
          letter-spacing: 0.04em;
          margin-bottom: 3px;
        }

        #", ns("goes_lstf_app"), " .lstf-info-value {
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
          line-height: 1.35;
        }

        #", ns("goes_lstf_app"), " .lstf-info-stats {
          min-height: 0;
          overflow: hidden;
          display: grid;
          gap: 4px;
        }

        #", ns("goes_lstf_app"), " .lstf-info-stat-row {
          display: flex;
          justify-content: space-between;
          gap: 8px;
          border-bottom: 1px solid rgba(255,255,255,0.08);
          padding-bottom: 2px;
        }

        #", ns("goes_lstf_app"), " .lstf-info-stat-name {
          color: #b6edf5;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }

        #", ns("goes_lstf_app"), " .lstf-info-stat-value {
          color: #ffffff;
          font-weight: 800;
          white-space: nowrap;
        }

        #", ns("goes_lstf_app"), " .lstf-map-card .html-widget,
        #", ns("goes_lstf_app"), " .lstf-map-card .leaflet,
        #", ns("goes_lstf_app"), " .lstf-map-card .leaflet-container {
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          max-height: 100% !important;
          overflow: hidden !important;
        }

        #", ns("goes_lstf_app"), " .lstf-view-config-grid {
          display: grid;
          grid-template-columns: 1fr;
          gap: 10px;
        }

        #", ns("goes_lstf_app"), " .lstf-view-config-card {
          padding: 10px;
          border-radius: 10px;
          background: rgba(255,255,255,0.08);
          border: 1px solid rgba(255,255,255,0.12);
        }

        #", ns("goes_lstf_app"), " .lstf-view-config-card h4 {
          margin: 0 0 8px 0;
          color: #ffffff;
          font-size: 14px;
        }

        #", ns("goes_lstf_app"), " #", ns("map"), " {
          width: 100% !important;
          height: 100% !important;
          min-height: 0 !important;
          max-height: 100% !important;
          overflow: hidden !important;
        }

        #", ns("goes_lstf_app"), " #", ns("map"), " .leaflet,
        #", ns("goes_lstf_app"), " #", ns("map"), " .leaflet-container,
        #", ns("goes_lstf_app"), " .leaflet-container {
          height: 100% !important;
          min-height: 0 !important;
          max-height: 100% !important;
          overflow: hidden !important;
        }

        #", ns("goes_lstf_app"), " .leaflet-container {
          background: #000000 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-top-bar {
          height: 44px;
          min-height: 44px;
          max-height: 44px;
          display: flex;
          flex-wrap: nowrap;
          gap: 8px;
          align-items: center;
          justify-content: space-between;
          padding: 4px 8px;
          background: linear-gradient(90deg, rgba(2, 37, 46, 0.99), rgba(6, 64, 78, 0.99));
          border-bottom: 1px solid rgba(0, 188, 212, 0.55);
          box-shadow: 0 4px 14px rgba(0,0,0,0.32);
          z-index: 10000;
          overflow-x: auto;
          overflow-y: hidden;
          scrollbar-width: thin;
        }

        #", ns("goes_lstf_app"), " .lstf-toolbar-left,
        #", ns("goes_lstf_app"), " .lstf-toolbar-right {
          display: flex;
          flex: 0 0 auto;
          align-items: center;
          gap: 7px;
          min-width: 0;
        }

        #", ns("goes_lstf_app"), " .lstf-toolbar-right {
          margin-left: auto;
          justify-content: flex-end;
        }

        #", ns("goes_lstf_app"), " .bottom-control {
          display: flex;
          align-items: center;
          gap: 8px;
          color: white;
        }

        #", ns("goes_lstf_app"), " .bottom-control .form-group,
        #", ns("goes_lstf_app"), " .bottom-control .checkbox {
          margin: 0 !important;
          padding: 0 !important;
        }

        #", ns("goes_lstf_app"), " .bottom-control label {
          margin: 0 !important;
          color: white !important;
          font-size: 13px !important;
          font-weight: normal !important;
        }

        #", ns("goes_lstf_app"), " .bottom-control input[type='checkbox'] {
          position: static !important;
          margin: 0 5px 0 0 !important;
          opacity: 1 !important;
          display: inline-block !important;
          width: auto !important;
          height: auto !important;
        }

        #", ns("goes_lstf_app"), " .bottom-control select {
          height: 30px !important;
          min-height: 30px !important;
          padding: 3px 28px 3px 8px !important;
          font-size: 12px !important;
          border-radius: 6px !important;
          border: none !important;
          color: #111 !important;
        }

        #", ns("goes_lstf_app"), " .toolbar-btn {
          background: #1f78b4;
          color: white;
          border: none;
          padding: 6px 10px;
          border-radius: 7px;
          cursor: pointer;
          font-size: 12px;
          font-weight: bold;
          white-space: nowrap;
          height: 30px;
          line-height: 18px;
        }

        #", ns("goes_lstf_app"), " .toolbar-btn:hover {
          background: #145a86;
        }

        #", ns("goes_lstf_app"), " .toolbar-btn.left-panel-btn {
          background: #1864ab;
        }

        #", ns("goes_lstf_app"), " .toolbar-btn.left-panel-btn:hover {
          background: #0b4f8a;
        }

        #", ns("goes_lstf_app"), " .toolbar-btn.right-panel-btn {
          background: #5f3dc4;
        }

        #", ns("goes_lstf_app"), " .toolbar-btn.right-panel-btn:hover {
          background: #4527a0;
        }

        #", ns("goes_lstf_app"), " .lstf-side-panel {
          display: none;
          position: absolute;
          top: 0;
          bottom: 0;
          flex-direction: column;
          min-height: 0;
          height: auto;
          border: none;
          font-family: Arial, sans-serif;
          box-shadow: 0 0 26px rgba(0,0,0,0.52);
          z-index: 9000;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-side-panel.open {
          display: flex;
        }

        #", ns("goes_lstf_app"), " .lstf-left-panel {
          left: 0;
          width: min(390px, 36vw);
          min-width: 310px;
          border-right: 1px solid rgba(255,255,255,0.16);
          background: rgba(255,255,255,0.98);
          color: #111;
        }

        #", ns("goes_lstf_app"), " .lstf-right-panel {
          right: 0;
          width: min(820px, 48vw);
          min-width: 380px;
          border-left: 1px solid rgba(255,255,255,0.16);
          background: rgba(255,255,255,0.98);
          color: #111;
        }

        #", ns("goes_lstf_app"), " #", ns("panel_process"), " {
          background: rgba(15, 15, 15, 0.98);
          color: white;
        }

        #", ns("goes_lstf_app"), " #", ns("panel_scale"), " {
          width: min(680px, 44vw);
        }

        #", ns("goes_lstf_app"), " #", ns("panel_screenshot"), " {
          width: min(420px, 34vw);
        }

        #", ns("goes_lstf_app"), " .panel-header {
          flex: 0 0 auto;
          user-select: none;
          font-weight: bold;
          padding: 10px 12px;
          border-bottom: 1px solid rgba(0,0,0,0.10);
          display: flex;
          align-items: center;
          justify-content: space-between;
          gap: 10px;
        }

        #", ns("goes_lstf_app"), " .lstf-left-panel .panel-header,
        #", ns("goes_lstf_app"), " .lstf-right-panel .panel-header {
          background: rgba(235, 235, 235, 0.98);
        }

        #", ns("goes_lstf_app"), " #", ns("panel_process"), " .panel-header {
          background: rgba(20, 20, 20, 0.98);
          border-bottom: 1px solid rgba(255,255,255,0.15);
        }

        #", ns("goes_lstf_app"), " .panel-close-btn {
          border: none;
          background: rgba(0,0,0,0.10);
          color: inherit;
          border-radius: 999px;
          width: 28px;
          height: 28px;
          line-height: 26px;
          text-align: center;
          cursor: pointer;
          font-weight: bold;
        }

        #", ns("goes_lstf_app"), " .panel-close-btn:hover {
          background: rgba(0,0,0,0.20);
        }

        #", ns("goes_lstf_app"), " .panel-body {
          flex: 1 1 auto;
          min-height: 0;
          overflow-y: auto;
          padding: 12px 14px;
        }

        #", ns("panel_process"), " pre {
          color: white;
          background: transparent;
          border: none;
          padding: 0;
          margin: 8px 0 0 0;
          white-space: pre-wrap;
          max-height: 300px;
          overflow-y: auto;
        }

        #", ns("refresh_lstf"), " {
          background: #00a870;
          color: white;
          border: none;
          padding: 8px 12px;
          border-radius: 5px;
          cursor: pointer;
          margin-top: 8px;
          font-weight: bold;
          width: 100%;
        }

        #", ns("refresh_lstf"), ":hover {
          background: #007c54;
        }

        #", ns("goes_lstf_app"), " .lstf-mode-grid {
          display: grid;
          grid-template-columns: 1fr;
          gap: 12px;
          align-items: start;
        }

        #", ns("goes_lstf_app"), " .lstf-mode-card {
          border: 1px solid rgba(255,255,255,0.20);
          border-radius: 10px;
          padding: 12px;
          background: rgba(255,255,255,0.08);
        }

        #", ns("goes_lstf_app"), " .lstf-mode-card h4 {
          margin-top: 0;
          margin-bottom: 8px;
          color: white;
          font-size: 15px;
          font-weight: bold;
        }

        #", ns("goes_lstf_app"), " .lstf-mode-card .form-group {
          margin-bottom: 8px;
        }

        #", ns("goes_lstf_app"), " .lstf-clock-grid {
          display: grid;
          grid-template-columns: 1fr;
          gap: 8px;
          margin: 8px 0 10px 0;
        }

        #", ns("goes_lstf_app"), " .lstf-clock-box,
        .lstf-bslib-page .lstf-clock-box {
          border: 1px solid rgba(0,0,0,0.12);
          border-radius: 8px;
          padding: 8px 10px;
          background: rgba(245,245,245,0.96);
        }

        #", ns("goes_lstf_app"), " .lstf-clock-title,
        .lstf-bslib-page .lstf-clock-title {
          font-size: 11px;
          color: #1c4d75;
          text-transform: uppercase;
          letter-spacing: 0.04em;
          margin-bottom: 3px;
        }

        #", ns("goes_lstf_app"), " .lstf-clock-value,
        .lstf-bslib-page .lstf-clock-value {
          font-size: 13px;
          font-weight: bold;
          color: #111;
          white-space: normal;
          overflow-wrap: anywhere;
        }

        #", ns("goes_lstf_app"), " .lstf-main-action,
        #", ns("goes_lstf_app"), " .lstf-process-action {
          color: white !important;
          border: none !important;
          padding: 9px 12px !important;
          border-radius: 6px !important;
          cursor: pointer !important;
          margin-top: 8px !important;
          font-weight: bold !important;
          width: 100% !important;
        }

        #", ns("goes_lstf_app"), " .lstf-main-action {
          background: #00a870 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-main-action:hover {
          background: #007c54 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-process-action {
          background: #2f9e44 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-process-action:hover {
          background: #237032 !important;
        }

        #", ns("panel_process"), " .dataTables_wrapper {
          color: black !important;
          background: rgba(255, 255, 255, 0.96) !important;
          border-radius: 8px !important;
          padding: 8px !important;
          margin-top: 8px !important;
          margin-bottom: 8px !important;
          overflow-x: auto !important;
        }

        #", ns("panel_process"), " .dataTables_wrapper table {
          font-size: 11px !important;
          white-space: nowrap !important;
        }

        #", ns("panel_process"), " .form-group label,
        #", ns("panel_process"), " .radio label,
        #", ns("panel_process"), " .checkbox label {
          color: white !important;
        }

        #", ns("panel_process"), " select,
        #", ns("panel_process"), " .selectize-input,
        #", ns("panel_process"), " input {
          color: #111 !important;
        }

        #", ns("panel_process"), " #", ns("process_lstf"), " {
          width: 100% !important;
          margin-top: 8px !important;
          font-weight: bold !important;
        }

        #", ns("lst_hist"), " {
          height: 390px !important;
        }

        #", ns("panel_scale"), " .panel-body {
          padding: 8px 18px 12px 18px;
        }

        #", ns("color_scale_plot"), " {
          width: 100% !important;
          height: 105px !important;
        }

        #", ns("panel_downloads"), " .download-all-row .btn,
        #", ns("panel_downloads"), " .download-all-row button,
        #", ns("panel_downloads"), " .download-all-row a {
          width: 100%;
          margin-bottom: 7px;
        }

        #", ns("panel_downloads"), " .lstf-download-list {
          display: flex;
          flex-direction: column;
          gap: 8px;
          margin-top: 10px;
        }

        #", ns("panel_downloads"), " .lstf-download-row {
          display: grid;
          grid-template-columns: minmax(0, 1fr) 150px;
          gap: 10px;
          align-items: center;
          background: rgba(241, 245, 249, 0.98);
          border: 1px solid rgba(148, 163, 184, 0.55);
          border-radius: 8px;
          padding: 8px 10px;
        }

        #", ns("panel_downloads"), " .lstf-download-file-name {
          font-family: Consolas, 'Courier New', monospace;
          font-size: 12px;
          line-height: 1.25;
          white-space: normal;
          overflow-wrap: anywhere;
          word-break: break-word;
          color: #111827;
        }

        #", ns("panel_downloads"), " .lstf-download-meta {
          font-size: 11px;
          color: #475569;
          margin-top: 3px;
        }

        #", ns("panel_downloads"), " .lstf-download-row .btn,
        #", ns("panel_downloads"), " .lstf-download-row button,
        #", ns("panel_downloads"), " .lstf-download-row a {
          width: 100%;
          margin-bottom: 0;
          white-space: normal;
        }

        #", ns("panel_screenshot"), " .btn,
        #", ns("panel_screenshot"), " button,
        #", ns("panel_screenshot"), " a {
          width: 100%;
          margin-bottom: 7px;
        }

        #", ns("take_screenshot"), " {
          background: #7b2cbf;
          color: white;
          border: none;
          padding: 7px 11px;
          border-radius: 5px;
          cursor: pointer;
          width: 100%;
          margin-bottom: 7px;
        }

        #", ns("take_screenshot"), ":hover {
          background: #5a189a;
        }

        #", ns("goes_lstf_app"), " table {
          font-size: 12px;
        }

        #", ns("goes_lstf_app"), " .table-section-title {
          margin-top: 12px;
          margin-bottom: 6px;
          font-weight: bold;
        }

        #", ns("goes_lstf_app"), " .shiny-input-container,
        .lstf-bslib-page .shiny-input-container {
          width: 100%;
        }

        #", ns("goes_lstf_app"), " .small-note,
        .lstf-bslib-page .small-note {
          font-size: 12px;
          color: #555;
        }

        #", ns("panel_process"), " .small-note {
          color: #d0d0d0;
        }

        #", ns("goes_lstf_app"), " .stats-source-box {
          background: rgba(245, 245, 245, 0.98);
          border: 1px solid rgba(0, 0, 0, 0.12);
          border-radius: 6px;
          padding: 8px 10px;
          font-size: 13px;
          margin-bottom: 8px;
        }

        #", ns("goes_lstf_app"), " .stats-source-box small {
          color: #444;
        }

        .lstf-bslib-page .lstf-sidebar-section {
          border: 1px solid rgba(0,0,0,0.10);
          border-radius: 10px;
          padding: 10px 12px;
          background: rgba(248,250,252,0.95);
          margin-bottom: 10px;
        }

        .lstf-bslib-page .lstf-sidebar-section h4 {
          font-size: 15px;
          margin: 0 0 8px 0;
        }

        .lstf-bslib-page pre {
          white-space: pre-wrap;
          overflow-wrap: anywhere;
          font-size: 11px;
          max-height: 120px;
        }

        @media (max-width: 1100px) {
          #", ns("goes_lstf_app"), " .lstf-left-panel,
          #", ns("goes_lstf_app"), " .lstf-right-panel {
            width: min(430px, 58vw);
            min-width: 300px;
          }
        }

        @media (max-width: 780px) {
          #", ns("goes_lstf_app"), " {
            height: 100vh;
            grid-template-rows: 6px 44px minmax(0, 1fr) 6px;
          }

          #", ns("goes_lstf_app"), " .lstf-side-panel.open {
            position: absolute;
            top: 0;
            bottom: 0;
            width: min(420px, 92vw);
          }

          #", ns("goes_lstf_app"), " .lstf-left-panel.open {
            left: 0;
          }

          #", ns("goes_lstf_app"), " .lstf-right-panel.open {
            right: 0;
          }
        }
      "))),

      tags$script(HTML(paste0("
        function lstf_getEl_", js_id, "(id) {
          return document.getElementById(id);
        }

        function lstf_invalidateMapSize_", js_id, "() {
          var widget = HTMLWidgets.find('#", ns("map"), "');
          if (!widget) return;

          var map = widget.getMap();
          if (!map) return;

          map.invalidateSize(false);
        }

        function lstf_togglePanel_", js_id, "(id) {
          var el = lstf_getEl_", js_id, "(id);
          if (!el) return;

          var app = lstf_getEl_", js_id, "('", ns("goes_lstf_app"), "');
          var wasOpen = el.classList.contains('open');
          var selector = '.lstf-side-panel.open';

          if (el.classList.contains('lstf-left-panel')) {
            selector = '.lstf-left-panel.open';
          }

          if (el.classList.contains('lstf-right-panel')) {
            selector = '.lstf-right-panel.open';
          }

          if (app) {
            app.querySelectorAll(selector).forEach(function(panel) {
              if (panel !== el) panel.classList.remove('open');
            });
          }

          if (wasOpen) {
            el.classList.remove('open');
          } else {
            el.classList.add('open');
          }

          window.setTimeout(lstf_invalidateMapSize_", js_id, ", 80);
          window.setTimeout(lstf_invalidateMapSize_", js_id, ", 260);
        }

        function lstf_closePanel_", js_id, "(id) {
          var el = lstf_getEl_", js_id, "(id);
          if (!el) return;
          el.classList.remove('open');
          window.setTimeout(lstf_invalidateMapSize_", js_id, ", 80);
          window.setTimeout(lstf_invalidateMapSize_", js_id, ", 260);
        }

        function lstf_captureMapScreenshot_", js_id, "() {
          var mapEl = lstf_getEl_", js_id, "('", ns("map_workspace_capture"), "');

          if (!mapEl) {
            alert('The map could not be found for capture.');
            return;
          }

          if (typeof html2canvas === 'undefined') {
            alert('html2canvas is not loaded.');
            return;
          }

          html2canvas(mapEl, {
            useCORS: true,
            allowTaint: false,
            backgroundColor: '#000000',
            scale: 1
          }).then(function(canvas) {
            var dataUrl = canvas.toDataURL('image/png');

            Shiny.setInputValue(
              '", ns("map_screenshot_data"), "',
              {
                data: dataUrl,
                nonce: Math.random()
              },
              {priority: 'event'}
            );
          }).catch(function(error) {
            console.error('Error capturing screenshot:', error);
            alert('The map could not be captured. This may be a CORS issue from an external base map.');
          });
        }

        function lstf_addOrUpdateOverlay_", js_id, "(map, message) {
          var url = message.url;
          var visible = message.visible;
          var projection = message.projection;

          var imageBounds;

          if (projection === 'goes') {
            var ncol = message.ncol || 5424;
            var nrow = message.nrow || 5424;

            imageBounds = [
              [0, 0],
              [nrow, ncol]
            ];

          } else if (projection === 'wgs84') {

            imageBounds = [
              [-90, -180],
              [ 90,  180]
            ];

          } else {

            imageBounds = [
              [-85.05112878, -180],
              [ 85.05112878,  180]
            ];

          }

          map.lstfUrl = url;
          map.lstfProjection = projection;
          map.lstfBounds = imageBounds;
          map.lstfNrow = message.nrow;
          map.lstfNcol = message.ncol;

          if (!map.getPane('pngPane')) {
            map.createPane('pngPane');
            map.getPane('pngPane').style.zIndex = 450;
          }

          if (!map.getPane('refPane')) {
            map.createPane('refPane');
            map.getPane('refPane').style.zIndex = 650;
          }

          if (map.lstfOverlay) {
            map.removeLayer(map.lstfOverlay);
            map.lstfOverlay = null;
          }

          if (!visible) {
            return;
          }

          var overlay = L.imageOverlay(
            url,
            imageBounds,
            {
              opacity: 1,
              interactive: false,
              pane: 'pngPane'
            }
          );

          overlay.on('load', function() {
            console.log('LSTF loaded:', url);
          });

          overlay.on('error', function(e) {
            console.error('Error loading LSTF:', url, e);
            alert('The LSTF image could not be loaded.');
          });

          overlay.addTo(map);
          map.lstfOverlay = overlay;
        }

        window.addEventListener('resize', function() {
          window.setTimeout(lstf_invalidateMapSize_", js_id, ", 120);
        });

        document.addEventListener('DOMContentLoaded', function() {
          window.setTimeout(lstf_invalidateMapSize_", js_id, ", 400);
        });

        Shiny.addCustomMessageHandler('", ns("reload-lstf"), "', function(message) {
          var widget = HTMLWidgets.find('#", ns("map"), "');

          if (!widget) {
            console.error('The Leaflet widget was not found');
            return;
          }

          var map = widget.getMap();

          if (!map) {
            console.error('The Leaflet object was not found');
            return;
          }

          lstf_addOrUpdateOverlay_", js_id, "(map, message);
          window.setTimeout(lstf_invalidateMapSize_", js_id, ", 120);
        });

        Shiny.addCustomMessageHandler('", ns("toggle-lstf"), "', function(message) {
          var widget = HTMLWidgets.find('#", ns("map"), "');

          if (!widget) {
            console.error('The Leaflet widget was not found');
            return;
          }

          var map = widget.getMap();

          if (!map) {
            console.error('The Leaflet object was not found');
            return;
          }

          if (!map.lstfUrl) {
            return;
          }

          lstf_addOrUpdateOverlay_", js_id, "(map, {
            url: map.lstfUrl,
            visible: message.visible,
            projection: map.lstfProjection,
            nrow: map.lstfNrow,
            ncol: map.lstfNcol
          });
        });

        Shiny.addCustomMessageHandler('", ns("update-status-live"), "', function(message) {
          var el = lstf_getEl_", js_id, "('", ns("lstf_status"), "');

          if (el) {
            el.textContent = message.text;
            el.scrollTop = el.scrollHeight;
          }
        });
      ")))
    ),

    div(
      class = "lstf-bslib-page",
      bslib::page_sidebar(
        title = NULL,
        fillable = TRUE,
        fillable_mobile = TRUE,
        sidebar = bslib::sidebar(
          title = "App menu",
          width = 330,
          open = "closed",
          bg = "#071820",
          fg = "#f6feff",
          class = "lstf-bslib-sidebar",
          div(
            class = "lstf-sidebar-section",
            tags$h4("Time reference"),
            selectInput(
              inputId = ns("lstf_other_timezone"),
              label = "Optional comparison time zone",
              choices = LSTF_TIMEZONE_CHOICES,
              selected = default_other_tz,
              width = "100%",
              selectize = FALSE
            ),
            div(
              class = "lstf-clock-grid",
              div(
                class = "lstf-clock-box",
                div(class = "lstf-clock-title", "Current UTC time"),
                div(class = "lstf-clock-value", textOutput(ns("lstf_current_utc_time"), inline = TRUE))
              ),
              div(
                class = "lstf-clock-box",
                div(class = "lstf-clock-title", "Local / system time"),
                div(class = "lstf-clock-value", textOutput(ns("lstf_current_system_time"), inline = TRUE))
              ),
              div(
                class = "lstf-clock-box",
                div(class = "lstf-clock-title", "Selected time zone"),
                div(class = "lstf-clock-value", textOutput(ns("lstf_current_other_time"), inline = TRUE))
              )
            )
          ),
          div(
            class = "lstf-sidebar-section",
            tags$h4("Working folders"),
            strong("Download folder / data_raw"),
            verbatimTextOutput(ns("lstf_download_dir")),
            strong("Processing folder / data_proc"),
            verbatimTextOutput(ns("lstf_data_proc_dir"))
          ),
          div(
            class = "lstf-sidebar-section",
            tags$h4("Layout note"),
            div(
              class = "small-note",
              "This bslib sidebar is independent from the map side panels. Use it for global information and keep the map controls in the top bar."
            )
          )
        ),

        div(
          id = ns("goes_lstf_app"),

          div(class = "lstf-map-boundary-top"),

          div(
            class = "lstf-top-bar",
            div(
              class = "lstf-toolbar-left",
              tags$button(
                class = "toolbar-btn left-panel-btn",
                onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_views"), "')"),
                "Layout"
              ),
              div(
                class = "bottom-control",
                checkboxInput(
                  inputId = ns("show_lstf"),
                  label = "LSTF",
                  value = TRUE
                )
              ),
              tags$button(
                class = "toolbar-btn left-panel-btn",
                onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_base"), "')"),
                "Base maps"
              ),
              tags$button(
                class = "toolbar-btn left-panel-btn",
                onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_layers"), "')"),
                "Layers"
              )
            ),
            div(
              class = "lstf-toolbar-right",
              tags$button(
                class = "toolbar-btn right-panel-btn",
                onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_process"), "')"),
                "Processing"
              ),
              tags$button(
                class = "toolbar-btn right-panel-btn",
                onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_stats"), "')"),
                "Statistics"
              ),
              tags$button(
                class = "toolbar-btn right-panel-btn",
                onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_scale"), "')"),
                "Color scale"
              ),
              tags$button(
                class = "toolbar-btn right-panel-btn",
                onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_downloads"), "')"),
                "Downloads"
              ),
              tags$button(
                class = "toolbar-btn right-panel-btn",
                onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_screenshot"), "')"),
                "Screenshot"
              )
            )
          ),

          div(
            class = "lstf-map-workspace",

            div(
              id = ns("panel_views"),
              class = "lstf-side-panel lstf-left-panel lstf-layout-panel",
              div(
                class = "panel-header",
                span("Matrix layout"),
                tags$button(
                  class = "panel-close-btn",
                  type = "button",
                  onclick = paste0("lstf_closePanel_", js_id, "('", ns("panel_views"), "')"),
                  "×"
                )
              ),
              div(
                class = "panel-body",
                div(
                  class = "small-note",
                  "Build a custom matrix. Each slot can be a map, an information card, or empty. Processing remains global and is reused by all map slots."
                ),
                tags$hr(),
                div(
                  class = "lstf-layout-size-grid",
                  selectInput(
                    inputId = ns("layout_rows"),
                    label = "Rows below top info row",
                    choices = stats::setNames(as.character(1:10), as.character(1:10)),
                    selected = "1",
                    width = "100%",
                    selectize = FALSE
                  ),
                  selectInput(
                    inputId = ns("layout_cols"),
                    label = "Columns",
                    choices = stats::setNames(as.character(1:10), as.character(1:10)),
                    selected = "3",
                    width = "100%",
                    selectize = FALSE
                  )
                ),
                tags$hr(),
                div(
                  class = "small-note",
                  "The first visual row is reserved for movable information objects. The matrix below can contain maps, information cards, or empty slots."
                ),
                checkboxInput(
                  inputId = ns("matrix_show_top_info"),
                  label = "Show top information row",
                  value = TRUE
                ),
                checkboxInput(
                  inputId = ns("matrix_show_top_utc"),
                  label = "Show file UTC time object",
                  value = TRUE
                ),
                checkboxInput(
                  inputId = ns("matrix_show_top_local"),
                  label = "Show file local/system time object",
                  value = TRUE
                ),
                checkboxInput(
                  inputId = ns("matrix_show_top_stats"),
                  label = "Show compact statistics object",
                  value = FALSE
                ),
                tags$hr(),
                div(
                  class = "small-note",
                  "Typical examples: 1×2 for WGS84 + Mercator; 1×3 with the third column as information; 3×3 or larger for projection walls. Maximum matrix below: 10×10."
                ),
                uiOutput(ns("layout_cells_config_ui"))
              )
            ),

            div(
              id = ns("panel_base"),
              class = "lstf-side-panel lstf-left-panel",
              div(
                class = "panel-header",
                span("Base maps"),
                tags$button(
                  class = "panel-close-btn",
                  type = "button",
                  onclick = paste0("lstf_closePanel_", js_id, "('", ns("panel_base"), "')"),
                  "×"
                )
              ),
              div(
                class = "panel-body",
                div(
                  class = "small-note",
                  "Base maps are now selected per map slot from the Matrix layout panel. Native GOES slots do not use geographic base maps."
                ),
                tags$hr(),
                div(
                  class = "small-note",
                  "Use Matrix layout to choose each slot type, projection, base map, or information preset. WGS84 slots use EPSG:4326-compatible backgrounds; Mercator slots use standard web map providers; native GOES slots do not use geographic base maps."
                )
              )
            ),

            div(
              id = ns("panel_layers"),
              class = "lstf-side-panel lstf-left-panel",
              div(
                class = "panel-header",
                span("Reference layers"),
                tags$button(
                  class = "panel-close-btn",
                  type = "button",
                  onclick = paste0("lstf_closePanel_", js_id, "('", ns("panel_layers"), "')"),
                  "×"
                )
              ),
              div(
                class = "panel-body",
                checkboxGroupInput(
                  inputId = ns("reference_layers"),
                  label = NULL,
                  choices = c(
                    "International borders" = "countries",
                    "Provincial / administrative borders" = "admin1",
                    "Capitals" = "capitals"
                  ),
                  selected = character()
                ),
                div(
                  class = "small-note",
                  "Geographic reference layers are displayed above LSTF. They are disabled in the native GOES projection."
                )
              )
            ),

            div(
              id = ns("map_workspace_capture"),
              class = "lstf-map-host lstf-matrix-host",
              uiOutput(ns("multi_map_grid_ui"))
            ),

            div(
              id = ns("panel_process"),
              class = "lstf-side-panel lstf-right-panel",
              div(
                class = "panel-header",
                span("GOES LSTF processing v05"),
                tags$button(
                  class = "panel-close-btn",
                  type = "button",
                  onclick = paste0("lstf_closePanel_", js_id, "('", ns("panel_process"), "')"),
                  "×"
                )
              ),
              div(
                class = "panel-body",
                div(
                  class = "small-note",
                  "Simplified workflow: choose the file selection mode, prepare the candidate list, then process the selected file."
                ),
                tags$hr(),
                div(
                  class = "lstf-mode-grid",
                  div(
                    class = "lstf-mode-card",
                    tags$h4("File selection"),
                    selectInput(
                      inputId = ns("lstf_selection_mode"),
                      label = "Selection mode",
                      choices = c(
                        "Latest available file" = "latest",
                        "Specific file by UTC date/hour" = "single",
                        "File range by UTC date/hour" = "range"
                      ),
                      selected = "latest",
                      selectize = FALSE
                    ),
                    selectInput(
                      inputId = ns("lstf_position"),
                      label = "Satellite position",
                      choices = c("EAST", "WEST"),
                      selected = "EAST",
                      selectize = FALSE
                    ),
                    conditionalPanel(
                      condition = sprintf("input['%s'] == 'latest'", ns("lstf_selection_mode")),
                      div(
                        class = "small-note",
                        "The app finds the latest available LSTF file, downloads it when needed, and leaves it selected for processing."
                      )
                    ),
                    conditionalPanel(
                      condition = sprintf("input['%s'] == 'single'", ns("lstf_selection_mode")),
                      dateInput(
                        inputId = ns("lstf_single_date_utc"),
                        label = "UTC date",
                        value = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))
                      )
                    ),
                    conditionalPanel(
                      condition = sprintf("input['%s'] == 'range'", ns("lstf_selection_mode")),
                      dateRangeInput(
                        inputId = ns("lstf_date_range_utc"),
                        label = "UTC date range",
                        start = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC")),
                        end = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))
                      )
                    ),
                    conditionalPanel(
                      condition = sprintf("input['%s'] && input['%s'] != 'latest'", ns("lstf_selection_mode"), ns("lstf_selection_mode")),
                      selectInput(
                        inputId = ns("lstf_hour_utc"),
                        label = "UTC hour",
                        choices = c("ALL", sprintf("%02d", 0:23)),
                        selected = "ALL",
                        selectize = FALSE
                      ),
                      selectInput(
                        inputId = ns("lstf_search_action"),
                        label = "Search source",
                        choices = c(
                          "Only local files in data_raw" = "local_only",
                          "Local files and download missing files" = "local_download"
                        ),
                        selected = "local_download",
                        selectize = FALSE
                      ),
                      div(
                        class = "small-note",
                        "For a specific file, choose one UTC date and one UTC hour. For a range, use ALL to list all available hours."
                      )
                    ),
                    actionButton(
                      inputId = ns("refresh_lstf"),
                      label = "Search / prepare files",
                      class = "lstf-main-action"
                    )
                  )
                ),

                tags$hr(),
                strong("File selected for processing"),
                uiOutput(ns("lstf_candidate_selector")),
                uiOutput(ns("process_lstf_ui")),
                br(),
                DT::DTOutput(ns("lstf_candidate_table")),
                br(),
                strong("Status:"),
                verbatimTextOutput(ns("lstf_status"))
              )
            ),

            div(
              id = ns("panel_stats"),
              class = "lstf-side-panel lstf-right-panel",
              div(
                class = "panel-header",
                span("LST statistics and histogram"),
                tags$button(
                  class = "panel-close-btn",
                  type = "button",
                  onclick = paste0("lstf_closePanel_", js_id, "('", ns("panel_stats"), "')"),
                  "×"
                )
              ),
              div(
                class = "panel-body",
                div(
                  class = "stats-source-box",
                  strong("Original NetCDF file:"),
                  br(),
                  textOutput(ns("stats_source_file")),
                  br(),
                  tags$small(
                    "Statistics, histogram, and boxplot are read from products generated by Python/FNP02. R does not recalculate these results."
                  )
                ),
                br(),
                strong("LST histogram, °C"),
                uiOutput(ns("lst_hist_python_ui")),
                br(),
                strong("Boxplot LST, °C"),
                uiOutput(ns("lst_boxplot_python_ui")),
                div(class = "table-section-title", "General information for the original NetCDF file"),
                tableOutput(ns("general_info_table")),
                div(class = "table-section-title", "Pixel details for the original NetCDF file"),
                tableOutput(ns("pixel_info_table")),
                div(class = "table-section-title", "Position statistics, °C"),
                tableOutput(ns("position_stats_table")),
                div(class = "table-section-title", "Dispersion statistics, °C"),
                tableOutput(ns("dispersion_stats_table"))
              )
            ),

            div(
              id = ns("panel_scale"),
              class = "lstf-side-panel lstf-right-panel",
              div(
                class = "panel-header",
                span("Color scale"),
                tags$button(
                  class = "panel-close-btn",
                  type = "button",
                  onclick = paste0("lstf_closePanel_", js_id, "('", ns("panel_scale"), "')"),
                  "×"
                )
              ),
              div(
                class = "panel-body",
                plotlyOutput(ns("color_scale_plot"), height = "105px")
              )
            ),

            div(
              id = ns("panel_downloads"),
              class = "lstf-side-panel lstf-right-panel",
              div(
                class = "panel-header",
                span("Product downloads"),
                tags$button(
                  class = "panel-close-btn",
                  type = "button",
                  onclick = paste0("lstf_closePanel_", js_id, "('", ns("panel_downloads"), "')"),
                  "×"
                )
              ),
              div(
                class = "panel-body",
                strong("Products generated by processing"),
                div(
                  class = "small-note",
                  "Download any output generated by Python: GOES PNG, WGS84 PNG, Mercator PNG, and GeoTIFF. Individual downloads use binary mode to avoid HTML error pages. You can also download everything together as a ZIP file created with the R package zip."
                ),
                br(),
                div(
                  class = "download-all-row",
                  downloadButton(
                    outputId = ns("download_all_products_zip"),
                    label = "Download all products (.zip)"
                  )
                ),
                uiOutput(ns("lstf_download_outputs_list"))
              )
            ),

            div(
              id = ns("panel_screenshot"),
              class = "lstf-side-panel lstf-right-panel",
              div(
                class = "panel-header",
                span("Map screenshot"),
                tags$button(
                  class = "panel-close-btn",
                  type = "button",
                  onclick = paste0("lstf_closePanel_", js_id, "('", ns("panel_screenshot"), "')"),
                  "×"
                )
              ),
              div(
                class = "panel-body",
                strong("Visible map screenshot"),
                div(
                  class = "small-note",
                  "This does not download the original products or GeoTIFFs. It only captures a PNG image of what is visible in the browser."
                ),
                br(),
                tags$button(
                  id = ns("take_screenshot"),
                  type = "button",
                  onclick = paste0("lstf_captureMapScreenshot_", js_id, "();"),
                  "Take screenshot"
                ),
                downloadButton(
                  outputId = ns("download_map_screenshot"),
                  label = "Download screenshot"
                ),
                tags$small(
                  "The capture depends on what is visible in the browser. Some external base maps may block the capture through CORS."
                )
              )
            )
          ),

          div(class = "lstf-map-boundary-bottom")
        )
      )
    )
  )
}

# ============================================================
# 11) MÓDULO SERVER LSTF
# ============================================================

mod_goes_lstf_05_python_server <- function(id, str_folder_path_data_raw) {
  download_dir <- lstf_normalize_download_dir(str_folder_path_data_raw)
  data_proc_dir <- lstf_data_proc_from_data_raw(download_dir)

  moduleServer(id, function(input, output, session) {

    instance_key <- lstf_make_instance_key(session$ns("lstf"))
    data_proc_resource_path <- lstf_make_data_proc_resource_path(instance_key)
    map_screenshot_png <- file.path(
      tempdir(),
      paste0("map_screenshot_", instance_key, ".png")
    )

    lstf_set_data_proc_resource_path(
      data_proc_dir,
      resource_path = data_proc_resource_path
    )

    current_key <- reactiveVal(NULL)
    current_path <- reactiveVal(NULL)
    last_update <- reactiveVal(NULL)
    last_processed <- reactiveVal(NULL)
    stats_source_file <- reactiveVal(NULL)

    status_text <- reactiveVal(
      "App started.\nMap ready.\nChoose a file selection mode, prepare candidates, then process the selected file. Processing runs through Python and outputs are saved in data_proc."
    )

    general_info_data <- reactiveVal(NULL)
    pixel_info_data <- reactiveVal(NULL)
    position_stats_data <- reactiveVal(NULL)
    dispersion_stats_data <- reactiveVal(NULL)
    hist_data <- reactiveVal(NULL)

    lstf_candidates <- reactiveVal(NULL)
    lstf_file_locked <- reactiveVal(FALSE)
    lstf_locked_file <- reactiveVal(NULL)

    local_nc_refresh_counter <- reactiveVal(0L)

    local_lstf_files <- reactive({
      local_nc_refresh_counter()
      lstf_list_local_nc_files_in_download_dir(download_dir)
    })

    output$lstf_download_dir <- renderText({
      download_dir
    })

    output$lstf_data_proc_dir <- renderText({
      data_proc_dir
    })

    output$lstf_current_utc_time <- renderText({
      invalidateLater(1000, session)
      format(lubridate::with_tz(Sys.time(), "UTC"), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
    })

    output$lstf_current_system_time <- renderText({
      invalidateLater(1000, session)
      tz_sys <- lstf_system_timezone()
      paste0(format(lubridate::with_tz(Sys.time(), tz_sys), "%Y-%m-%d %H:%M:%S %Z", tz = tz_sys), " | ", tz_sys)
    })

    output$lstf_current_other_time <- renderText({
      invalidateLater(1000, session)
      lstf_format_time_for_timezone(input$lstf_other_timezone)
    })

    current_file_start_time_utc <- reactive({
      x <- current_key()

      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
        x <- current_path()
      }

      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
        return(as.POSIXct(NA))
      }

      lstf_parse_goes_start_time_from_file(basename(x[[1]]))
    })

    output$lstf_info_file_name <- renderText({
      x <- current_key()

      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
        return("No processed file yet")
      }

      basename(x[[1]])
    })

    output$lstf_info_file_utc_time <- renderText({
      tt <- current_file_start_time_utc()

      if (is.na(tt)) {
        return("Not available")
      }

      format(tt, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
    })

    output$lstf_info_file_local_time <- renderText({
      tt <- current_file_start_time_utc()

      if (is.na(tt)) {
        return("Not available")
      }

      tz_sys <- lstf_system_timezone()
      paste0(format(lubridate::with_tz(tt, tz_sys), "%Y-%m-%d %H:%M:%S %Z", tz = tz_sys), " | ", tz_sys)
    })

    output$lstf_info_file_selected_tz_time <- renderText({
      tt <- current_file_start_time_utc()

      if (is.na(tt)) {
        return("Not available")
      }

      tz_sel <- input$lstf_other_timezone

      if (is.null(tz_sel) || length(tz_sel) == 0 || is.na(tz_sel[[1]]) || !nzchar(tz_sel[[1]])) {
        tz_sel <- "UTC"
      }

      paste0(format(lubridate::with_tz(tt, tz_sel), "%Y-%m-%d %H:%M:%S %Z", tz = tz_sel), " | ", tz_sel)
    })

    lstf_stat_lookup <- function(df, labels, value_cols = c("Value", "Valor", "n", "Percentage", "Porcentaje")) {
      if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
        return(NA_character_)
      }

      measure_col <- intersect(c("Measure", "Medida", "measure", "medida"), names(df))
      value_col <- intersect(value_cols, names(df))

      if (length(measure_col) == 0 || length(value_col) == 0) {
        return(NA_character_)
      }

      pattern <- paste(labels, collapse = "|")
      idx <- grep(pattern, as.character(df[[measure_col[[1]]]]), ignore.case = TRUE)

      if (length(idx) == 0) {
        return(NA_character_)
      }

      val <- df[[value_col[[1]]]][idx[[1]]]

      if (is.null(val) || length(val) == 0 || is.na(val[[1]])) {
        return(NA_character_)
      }

      as.character(val[[1]])
    }

    lstf_format_compact_stat <- function(x, suffix = "") {
      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
        return("—")
      }

      num <- suppressWarnings(as.numeric(x[[1]]))

      if (!is.na(num)) {
        return(paste0(format(round(num, 3), trim = TRUE, scientific = FALSE), suffix))
      }

      paste0(x[[1]], suffix)
    }

    output$lstf_info_stats_compact <- renderUI({
      pos <- position_stats_data()
      disp <- dispersion_stats_data()

      rows <- list(
        list("Mean", lstf_format_compact_stat(lstf_stat_lookup(pos, c("^Mean$", "Media")), " °C")),
        list("Min", lstf_format_compact_stat(lstf_stat_lookup(pos, c("Minimum", "Mínimo", "Minimo")), " °C")),
        list("Max", lstf_format_compact_stat(lstf_stat_lookup(pos, c("Maximum", "Máximo", "Maximo")), " °C")),
        list("SD", lstf_format_compact_stat(lstf_stat_lookup(disp, c("Standard deviation", "Desvío", "Desvio")), " °C")),
        list("n", lstf_format_compact_stat(lstf_stat_lookup(pos, c("^n$"))))
      )

      div(
        class = "lstf-info-stats",
        lapply(rows, function(x) {
          div(
            class = "lstf-info-stat-row",
            span(class = "lstf-info-stat-name", x[[1]]),
            span(class = "lstf-info-stat-value", x[[2]])
          )
        })
      )
    })

    output$local_nc_file_selector <- renderUI({
      files <- local_lstf_files()

      if (is.null(files) || nrow(files) == 0) {
        return(div(
          class = "small-note",
          "No LSTF .nc files were found inside the configured download folder."
        ))
      }

      selectInput(
        inputId = session$ns("local_nc_file"),
        label = "Local LSTF .nc file",
        choices = stats::setNames(files$path, files$label),
        selected = files$path[[1]],
        width = "100%",
        selectize = FALSE
      )
    })

    observeEvent(input$refresh_local_nc_files, {
      local_nc_refresh_counter(local_nc_refresh_counter() + 1L)
    }, ignoreInit = TRUE)

    output$lstf_candidate_selector <- renderUI({
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        return(div(
          class = "small-note",
          "No candidates yet. Choose a selection mode and press Search / prepare files."
        ))
      }

      label_col <- if ("short_label" %in% names(candidates)) {
        candidates$short_label
      } else {
        candidates$label
      }

      selectInput(
        inputId = session$ns("lstf_candidate_file"),
        label = "Available LSTF file",
        choices = stats::setNames(candidates$path, label_col),
        selected = candidates$path[[1]],
        width = "100%",
        selectize = FALSE
      )
    })

    output$lstf_candidate_table <- DT::renderDT({
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        return(DT::datatable(
          data.frame(Message = "No candidate files yet."),
          rownames = FALSE,
          options = list(dom = "t")
        ))
      }

      tab <- data.frame(
        index = seq_len(nrow(candidates)),
        utc_time = format(candidates$start_time_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"),
        file = candidates$file,
        size_mb = candidates$size_mb,
        local_path = candidates$path,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        tab,
        rownames = FALSE,
        options = list(
          pageLength = 6,
          scrollX = TRUE,
          autoWidth = TRUE
        )
      )
    })

    output$lstf_file_lock_ui <- renderUI({
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        return(NULL)
      }

      locked <- isTRUE(lstf_file_locked())
      switch_class <- if (locked) "lstf-lock-switch locked" else "lstf-lock-switch unlocked"
      knob_icon <- if (locked) "🔒" else "🔓"

      tagList(
        actionButton(
          inputId = session$ns("toggle_lstf_file_lock"),
          label = tagList(
            tags$span(class = "lstf-lock-label closed-label", "LOCK"),
            tags$span(class = "lstf-lock-label open-label", "OPEN"),
            tags$span(class = "lstf-lock-knob", knob_icon)
          ),
          class = switch_class
        ),
        div(
          class = "small-note",
          if (locked) {
            paste0("Locked file: ", basename(lstf_locked_file()))
          } else {
            "Close the lock to freeze the selected file and enable processing."
          }
        )
      )
    })

    output$process_lstf_ui <- renderUI({
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        return(actionButton(
          inputId = session$ns("process_lstf"),
          label = "Process selected file",
          class = "lstf-process-action",
          disabled = "disabled"
        ))
      }

      actionButton(
        inputId = session$ns("process_lstf"),
        label = "Process selected file",
        class = "lstf-process-action"
      )
    })

    lstf_set_selection_inputs_enabled <- function(enabled) {
      if (!requireNamespace("shinyjs", quietly = TRUE)) {
        return(invisible(FALSE))
      }

      ids <- c(
        "lstf_selection_mode",
        "lstf_search_action",
        "lstf_position",
        "lstf_single_date_utc",
        "lstf_date_range_utc",
        "lstf_hour_utc",
        "refresh_lstf",
        "lstf_candidate_file",
        "process_lstf"
      )

      for (x in ids) {
        if (isTRUE(enabled)) {
          try(shinyjs::enable(x), silent = TRUE)
        } else {
          try(shinyjs::disable(x), silent = TRUE)
        }
      }

      invisible(TRUE)
    }

    selected_lstf_url <- function(projection, processed) {
      if (is.null(processed)) {
        return(NULL)
      }

      if (is.null(processed$data_proc_dir) || !dir.exists(processed$data_proc_dir)) {
        return(NULL)
      }

      resource_path_now <- processed$data_proc_resource_path

      if (is.null(resource_path_now) || length(resource_path_now) == 0 || is.na(resource_path_now[[1]]) || !nzchar(resource_path_now[[1]])) {
        resource_path_now <- data_proc_resource_path
      }

      lstf_set_data_proc_resource_path(
        processed$data_proc_dir,
        resource_path = resource_path_now
      )

      if (projection == "goes") {
        return(lstf_data_proc_url(
          file_path = processed$original_png,
          data_proc_dir = processed$data_proc_dir,
          resource_path = resource_path_now
        ))
      }

      if (projection == "wgs84") {
        return(lstf_data_proc_url(
          file_path = processed$wgs84_png,
          data_proc_dir = processed$data_proc_dir,
          resource_path = resource_path_now
        ))
      }

      lstf_data_proc_url(
        file_path = processed$mercator_png,
        data_proc_dir = processed$data_proc_dir,
        resource_path = resource_path_now
      )
    }


    layout_rows <- reactive({
      x <- suppressWarnings(as.integer(input$layout_rows))
      if (is.na(x) || x < 1L) {
        x <- 1L
      }
      min(max(x, 1L), 10L)
    })

    layout_cols <- reactive({
      x <- suppressWarnings(as.integer(input$layout_cols))
      if (is.na(x) || x < 1L) {
        x <- 1L
      }
      min(max(x, 1L), 10L)
    })

    layout_slot_count <- reactive({
      layout_rows() * layout_cols()
    })

    active_view_count <- reactive({
      layout_slot_count()
    })

    cell_type <- function(i) {
      x <- input[[paste0("cell_", i, "_type")]]
      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
        if (i == 1L) {
          return("map")
        }
        return("empty")
      }
      x[[1]]
    }

    info_preset <- function(i) {
      x <- input[[paste0("cell_", i, "_info_preset")]]
      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
        return("summary")
      }
      x[[1]]
    }

    view_projection <- function(i) {
      x <- input[[paste0("view_", i, "_projection")]]
      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
        defaults <- rep(c("wgs84", "mercator", "goes", "mercator"), length.out = 100)
        return(defaults[[min(max(i, 1L), length(defaults))]])
      }
      x[[1]]
    }

    view_base_map <- function(i, projection) {
      x <- input[[paste0("view_", i, "_base_map")]]
      choices <- BASE_MAPS_BY_PROJECTION[[projection]]
      if (is.null(choices) || length(choices) == 0) {
        choices <- c("No geographic base map" = "none")
      }
      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]]) || !x[[1]] %in% unname(choices)) {
        return(default_base_for_projection(projection))
      }
      x[[1]]
    }

    map_bounds_for_projection <- function(projection, processed) {
      if (identical(projection, "goes")) {
        nrow <- if (!is.null(processed$original_nrow)) processed$original_nrow else 5424
        ncol <- if (!is.null(processed$original_ncol)) processed$original_ncol else 5424
        return(list(c(0, 0), c(nrow, ncol)))
      }

      if (identical(projection, "wgs84")) {
        return(list(c(-90, -180), c(90, 180)))
      }

      list(c(-85.05112878, -180), c(85.05112878, 180))
    }

    add_reference_layers_to_leaflet <- function(m, projection, selected) {
      if (identical(projection, "goes")) {
        return(m)
      }

      if (is.null(selected) || length(selected) == 0) {
        return(m)
      }

      if ("countries" %in% selected && !is.null(REF_LAYERS$countries)) {
        m <- m %>%
          addPolygons(
            data = REF_LAYERS$countries,
            group = "countries",
            fill = FALSE,
            color = "#ffffff",
            weight = 1.2,
            opacity = 1,
            label = ~name,
            options = pathOptions(pane = "refPane")
          )
      }

      if ("admin1" %in% selected && !is.null(REF_LAYERS$admin1_argentina)) {
        label_col <- if ("name" %in% names(REF_LAYERS$admin1_argentina)) {
          REF_LAYERS$admin1_argentina$name
        } else {
          rep("Admin 1", nrow(REF_LAYERS$admin1_argentina))
        }

        m <- m %>%
          addPolygons(
            data = REF_LAYERS$admin1_argentina,
            group = "admin1",
            fill = FALSE,
            color = "#00ffff",
            weight = 1.6,
            opacity = 1,
            label = label_col,
            options = pathOptions(pane = "refPane")
          )
      }

      if ("capitals" %in% selected && !is.null(REF_LAYERS$capitals)) {
        cap_label <- if ("NAME" %in% names(REF_LAYERS$capitals)) {
          REF_LAYERS$capitals$NAME
        } else if ("name" %in% names(REF_LAYERS$capitals)) {
          REF_LAYERS$capitals$name
        } else {
          rep("Capital", nrow(REF_LAYERS$capitals))
        }

        m <- m %>%
          addCircleMarkers(
            data = REF_LAYERS$capitals,
            group = "capitals",
            radius = 3,
            stroke = TRUE,
            weight = 1,
            color = "#000000",
            fillColor = "#ffff00",
            fillOpacity = 0.95,
            opacity = 1,
            label = cap_label,
            options = pathOptions(pane = "refPane")
          )
      }

      m
    }

    build_view_leaflet <- function(i) {
      projection <- view_projection(i)
      base_selected <- view_base_map(i, projection)
      processed <- last_processed()

      if (identical(projection, "goes")) {
        m <- leaflet(
          options = leafletOptions(
            crs = leafletCRS(crsClass = "L.CRS.Simple"),
            zoomControl = TRUE,
            minZoom = -5,
            maxZoom = 5,
            attributionControl = FALSE
          )
        ) %>%
          addMapPane("pngPane", zIndex = 450) %>%
          addMapPane("refPane", zIndex = 650) %>%
          setView(lng = 0, lat = 0, zoom = -2)
      } else if (identical(projection, "wgs84")) {
        m <- leaflet(
          options = leafletOptions(
            crs = leafletCRS(crsClass = "L.CRS.EPSG4326"),
            zoomControl = TRUE,
            minZoom = 1,
            maxZoom = 10,
            zoomSnap = 0.10,
            zoomDelta = 0.10,
            worldCopyJump = FALSE,
            attributionControl = TRUE
          )
        ) %>%
          addMapPane("pngPane", zIndex = 450) %>%
          addMapPane("refPane", zIndex = 650) %>%
          setView(lng = 0, lat = 0, zoom = 2)

        m <- add_base_layer_to_map(
          m = m,
          projection = projection,
          base_id = base_selected
        )
      } else {
        m <- leaflet(
          options = leafletOptions(
            zoomControl = TRUE,
            minZoom = 1,
            maxZoom = 10,
            zoomSnap = 0.10,
            zoomDelta = 0.10,
            worldCopyJump = FALSE,
            attributionControl = TRUE
          )
        ) %>%
          addMapPane("pngPane", zIndex = 450) %>%
          addMapPane("refPane", zIndex = 650) %>%
          setView(lng = 0, lat = 0, zoom = 2)

        m <- add_base_layer_to_map(
          m = m,
          projection = projection,
          base_id = base_selected
        )
      }

      if (!is.null(processed) && isTRUE(input$show_lstf)) {
        url <- selected_lstf_url(projection, processed)

        if (!is.null(url) && length(url) > 0 && !is.na(url[[1]]) && nzchar(url[[1]])) {
          # leaflet for R does not provide addImageOverlay() in all versions.
          # Use Leaflet JS directly through htmlwidgets::onRender(), which is
          # the same mechanism used by the stable single-map version.
          m <- htmlwidgets::onRender(
            m,
            "
            function(el, x, data) {
              var map = this;

              if (!map || !data || !data.url) {
                return;
              }

              var mapId = el && el.id ? el.id : ('lstf_map_' + (data.viewIndex || 'x'));
              window.LSTF_MULTIVIEW_STATE = window.LSTF_MULTIVIEW_STATE || {};

              function asLatLngBounds(b) {
                if (!b || !b[0] || !b[1]) {
                  return null;
                }

                // Always build a real Leaflet LatLngBounds object. This avoids
                // small but visible shifts in EPSG:4326/WGS84 views that can
                // appear when an array is interpreted differently by the browser.
                return L.latLngBounds(
                  L.latLng(Number(b[0][0]), Number(b[0][1])),
                  L.latLng(Number(b[1][0]), Number(b[1][1]))
                );
              }

              function saveCurrentView() {
                try {
                  var c = map.getCenter();
                  var z = map.getZoom();

                  if (c && isFinite(c.lat) && isFinite(c.lng) && isFinite(z)) {
                    window.LSTF_MULTIVIEW_STATE[mapId] = {
                      projection: data.projection,
                      center: [c.lat, c.lng],
                      zoom: z
                    };
                  }
                } catch(e) {
                  // Do not interrupt map rendering because of state saving.
                }
              }

              if (!map.lstfStateHandlersAttached) {
                map.on('moveend zoomend', saveCurrentView);
                map.lstfStateHandlersAttached = true;
              }

              var saved = window.LSTF_MULTIVIEW_STATE[mapId];
              var canRestore = saved && saved.projection === data.projection &&
                saved.center && saved.center.length === 2 &&
                isFinite(saved.center[0]) && isFinite(saved.center[1]) &&
                isFinite(saved.zoom);

              if (!map.getPane('pngPane')) {
                map.createPane('pngPane');
                map.getPane('pngPane').style.zIndex = 450;
              }

              if (map.lstfOverlay) {
                map.removeLayer(map.lstfOverlay);
                map.lstfOverlay = null;
              }

              var overlayBounds = asLatLngBounds(data.bounds);

              if (!overlayBounds) {
                console.error('Invalid LSTF overlay bounds:', data.bounds);
                return;
              }

              var overlay = L.imageOverlay(
                data.url,
                overlayBounds,
                {
                  opacity: data.opacity || 1,
                  interactive: false,
                  pane: 'pngPane'
                }
              );

              overlay.on('error', function(e) {
                console.error('Error loading LSTF overlay:', data.url, e);
              });

              overlay.addTo(map);
              map.lstfOverlay = overlay;

              // Important: do not recenter the map every time a control changes.
              // First render: fit to the product bounds. Later renders in the
              // same view/projection: restore the last center/zoom used by the user.
              if (canRestore) {
                try {
                  map.setView(L.latLng(saved.center[0], saved.center[1]), saved.zoom, {
                    animate: false,
                    reset: true
                  });
                } catch(e) {
                  console.warn('Could not restore previous map view:', e);
                }
              } else if (data.fitBoundsOnce && !map.lstfInitialFitDone) {
                try {
                  map.fitBounds(overlayBounds, {
                    animate: false,
                    padding: [0, 0]
                  });
                  map.lstfInitialFitDone = true;
                } catch(e) {
                  console.warn('Could not fit map to LSTF bounds:', e);
                }
              }

              // Avoid setting maxBounds for WGS84/Mercator views. It can create
              // visual jumps when Leaflet corrects the current map position.
              if (data.maxBounds && data.projection === 'goes') {
                try {
                  map.setMaxBounds(asLatLngBounds(data.maxBounds));
                } catch(e) {
                  console.warn('Could not set max bounds:', e);
                }
              }

              window.setTimeout(function() {
                map.invalidateSize({pan: false});
                saveCurrentView();
              }, 120);

              window.setTimeout(function() {
                map.invalidateSize({pan: false});
              }, 350);
            }
            ",
            data = list(
              url = url,
              bounds = map_bounds_for_projection(projection, processed),
              maxBounds = if (identical(projection, "goes")) map_bounds_for_projection(projection, processed) else NULL,
              fitBoundsOnce = TRUE,
              projection = projection,
              viewIndex = i,
              opacity = 1
            )
          )
        }
      }

      m <- add_reference_layers_to_leaflet(
        m = m,
        projection = projection,
        selected = input$reference_layers
      )

      m
    }

    output$lstf_status <- renderText({
      extra <- ""

      if (!is.null(current_key())) {
        processed <- last_processed()

        extra <- paste0(
          "\n\nLatest file:\n",
          basename(current_key()),
          "\n\nNetCDF:\n",
          current_path(),
          "\n\nActualizado:\n",
          format(last_update(), "%Y-%m-%d %H:%M:%OS3")
        )

        if (!is.null(processed) && !is.null(processed$manifest_path)) {
          extra <- paste0(
            extra,
            "\n\nManifest:\n",
            processed$manifest_path,
            "\n\nPipeline log:\n",
            processed$pipeline_log_path
          )
        }
      }

      paste0(status_text(), extra)
    })

    output$stats_source_file <- renderText({
      x <- stats_source_file()

      if (is.null(x)) {
        "No file has been processed yet."
      } else {
        x
      }
    })


    output$layout_cells_config_ui <- renderUI({
      n <- layout_slot_count()
      defaults <- rep(c("wgs84", "mercator", "goes", "mercator"), length.out = 100)

      tagList(lapply(seq_len(n), function(i) {
        typ <- cell_type(i)
        projection <- view_projection(i)
        base_choices <- BASE_MAPS_BY_PROJECTION[[projection]]

        if (is.null(base_choices) || length(base_choices) == 0) {
          base_choices <- c("No geographic base map" = "none")
        }

        div(
          class = "lstf-layout-cell-config",
          tags$h4(paste0("Slot ", i)),
          selectInput(
            inputId = session$ns(paste0("cell_", i, "_type")),
            label = "Content",
            choices = c(
              "Map" = "map",
              "Information" = "info",
              "Empty" = "empty"
            ),
            selected = typ,
            width = "100%",
            selectize = FALSE
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] === 'map'", session$ns(paste0("cell_", i, "_type"))),
            selectInput(
              inputId = session$ns(paste0("view_", i, "_projection")),
              label = "Map projection",
              choices = PROJECTION_CHOICES,
              selected = if (i <= length(defaults)) defaults[[i]] else "wgs84",
              width = "100%",
              selectize = FALSE
            ),
            uiOutput(session$ns(paste0("cell_", i, "_base_ui")))
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] === 'info'", session$ns(paste0("cell_", i, "_type"))),
            selectInput(
              inputId = session$ns(paste0("cell_", i, "_info_preset")),
              label = "Information preset",
              choices = c(
                "File time + compact statistics" = "summary",
                "File time only" = "time",
                "Compact statistics only" = "stats",
                "Processing status" = "status"
              ),
              selected = info_preset(i),
              width = "100%",
              selectize = FALSE
            )
          )
        )
      }))
    })

    for (i in 1:100) {
      local({
        ii <- i
        output[[paste0("cell_", ii, "_base_ui")]] <- renderUI({
          projection <- view_projection(ii)
          choices <- BASE_MAPS_BY_PROJECTION[[projection]]

          if (is.null(choices) || length(choices) == 0) {
            choices <- c("No geographic base map" = "none")
          }

          selectInput(
            inputId = session$ns(paste0("view_", ii, "_base_map")),
            label = "Base map",
            choices = choices,
            selected = view_base_map(ii, projection),
            width = "100%",
            selectize = FALSE
          )
        })
      })
    }

    output$multi_map_grid_ui <- renderUI({
      rows <- layout_rows()
      cols <- layout_cols()
      n <- rows * cols

      show_top <- isTRUE(input$matrix_show_top_info)
      top_children <- list()

      if (isTRUE(input$matrix_show_top_utc)) {
        top_children <- c(top_children, list(
          div(
            class = "lstf-floating-info-item",
            `data-key` = "file_utc",
            style = "left: 10px; top: 9px;",
            div(class = "lstf-floating-info-title", "FILE UTC"),
            div(class = "lstf-floating-info-value", textOutput(session$ns("lstf_info_file_utc_time"), inline = TRUE))
          )
        ))
      }

      if (isTRUE(input$matrix_show_top_local)) {
        top_children <- c(top_children, list(
          div(
            class = "lstf-floating-info-item",
            `data-key` = "file_local",
            style = "left: 230px; top: 9px;",
            div(class = "lstf-floating-info-title", "FILE LOCAL"),
            div(class = "lstf-floating-info-value", textOutput(session$ns("lstf_info_file_local_time"), inline = TRUE))
          )
        ))
      }

      if (isTRUE(input$matrix_show_top_stats)) {
        top_children <- c(top_children, list(
          div(
            class = "lstf-floating-info-item lstf-floating-info-item-wide",
            `data-key` = "compact_stats",
            style = "left: 520px; top: 7px;",
            div(class = "lstf-floating-info-title", "COMPACT STATISTICS"),
            div(class = "lstf-floating-info-value", uiOutput(session$ns("lstf_info_stats_compact")))
          )
        ))
      }

      if (length(top_children) == 0) {
        top_children <- list(
          div(
            class = "lstf-floating-info-placeholder",
            "Top information row is enabled. Activate UTC, local time, or statistics objects from the Layout panel."
          )
        )
      }

      tagList(
        div(
          class = if (show_top) "lstf-matrix-stage" else "lstf-matrix-stage lstf-matrix-stage-no-top",
          if (show_top) {
            div(
              id = session$ns("matrix_top_info_row"),
              class = "lstf-matrix-top-info-row",
              top_children
            )
          },
          div(
            class = "lstf-matrix-grid",
            style = sprintf(
              "grid-template-columns: repeat(%s, minmax(0, 1fr)); grid-template-rows: repeat(%s, minmax(0, 1fr));",
              cols,
              rows
            ),
            lapply(seq_len(n), function(i) {
              typ <- cell_type(i)

              if (identical(typ, "info")) {
                return(div(
                  class = "lstf-info-card",
                  uiOutput(session$ns(paste0("layout_info_cell_", i)))
                ))
              }

              if (identical(typ, "empty")) {
                return(div(
                  class = "lstf-empty-card",
                  paste0("Empty slot ", i)
                ))
              }

              projection <- view_projection(i)
              projection_label <- names(PROJECTION_CHOICES)[match(projection, PROJECTION_CHOICES)]

              if (is.na(projection_label) || !nzchar(projection_label)) {
                projection_label <- projection
              }

              div(
                class = "lstf-map-card",
                div(
                  class = "lstf-map-card-header",
                  div(class = "lstf-map-card-title", paste0("Slot ", i, " · ", projection_label)),
                  div(class = "lstf-card-badge", "MAP")
                ),
                leafletOutput(session$ns(paste0("map_", i)), height = "100%")
              )
            })
          )
        ),
        tags$script(HTML(sprintf("\n          (function() {\n            var root = document.getElementById('%s');\n            if (!root) return;\n\n            function clamp(v, min, max) {\n              return Math.max(min, Math.min(max, v));\n            }\n\n            function initOne(el) {\n              if (!el || el.dataset.lstfDragReady === '1') return;\n              el.dataset.lstfDragReady = '1';\n\n              var key = 'lstf-matrix-info-pos:' + root.id + ':' + (el.getAttribute('data-key') || 'item');\n\n              try {\n                var saved = JSON.parse(window.localStorage.getItem(key) || 'null');\n                if (saved && isFinite(saved.left) && isFinite(saved.top)) {\n                  el.style.left = saved.left + 'px';\n                  el.style.top = saved.top + 'px';\n                }\n              } catch(e) {}\n\n              el.addEventListener('pointerdown', function(ev) {\n                if (ev.button !== undefined && ev.button !== 0) return;\n                ev.preventDefault();\n                el.setPointerCapture && el.setPointerCapture(ev.pointerId);\n\n                var rect = root.getBoundingClientRect();\n                var elRect = el.getBoundingClientRect();\n                var offsetX = ev.clientX - elRect.left;\n                var offsetY = ev.clientY - elRect.top;\n\n                el.classList.add('lstf-floating-info-dragging');\n\n                function move(moveEv) {\n                  var rootRect = root.getBoundingClientRect();\n                  var maxLeft = Math.max(0, rootRect.width - el.offsetWidth - 4);\n                  var maxTop = Math.max(0, rootRect.height - el.offsetHeight - 4);\n                  var left = clamp(moveEv.clientX - rootRect.left - offsetX, 4, maxLeft);\n                  var top = clamp(moveEv.clientY - rootRect.top - offsetY, 4, maxTop);\n                  el.style.left = left + 'px';\n                  el.style.top = top + 'px';\n                }\n\n                function up(upEv) {\n                  document.removeEventListener('pointermove', move);\n                  document.removeEventListener('pointerup', up);\n                  el.classList.remove('lstf-floating-info-dragging');\n                  try {\n                    window.localStorage.setItem(key, JSON.stringify({\n                      left: parseFloat(el.style.left) || 0,\n                      top: parseFloat(el.style.top) || 0\n                    }));\n                  } catch(e) {}\n                }\n\n                document.addEventListener('pointermove', move);\n                document.addEventListener('pointerup', up, {once: true});\n              });\n            }\n\n            root.querySelectorAll('.lstf-floating-info-item').forEach(initOne);\n          })();\n        ", session$ns("matrix_top_info_row"))))
      )
    })

    build_layout_info_cell <- function(i) {
      preset <- info_preset(i)
      key_now <- current_key()
      file_label <- if (is.null(key_now) || length(key_now) == 0 || is.na(key_now[[1]]) || !nzchar(key_now[[1]])) {
        "No processed file yet"
      } else {
        basename(key_now[[1]])
      }

      tt <- current_file_start_time_utc()
      utc_text <- if (is.na(tt)) "Not available" else format(tt, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
      tz_sys <- lstf_system_timezone()
      local_text <- if (is.na(tt)) "Not available" else paste0(format(lubridate::with_tz(tt, tz_sys), "%Y-%m-%d %H:%M:%S %Z", tz = tz_sys), " | ", tz_sys)
      tz_sel <- lstf_resolve_timezone(input$lstf_other_timezone)
      selected_text <- if (is.na(tt)) "Not available" else paste0(format(lubridate::with_tz(tt, tz_sel), "%Y-%m-%d %H:%M:%S %Z", tz = tz_sel), " | ", tz_sel)

      stat_rows <- list()
      if (preset %in% c("summary", "stats")) {
        pos <- position_stats_data()
        disp <- dispersion_stats_data()
        stat_rows <- list(
          list("Mean", lstf_format_compact_stat(lstf_stat_lookup(pos, c("^Mean$", "Media")), " °C")),
          list("Min", lstf_format_compact_stat(lstf_stat_lookup(pos, c("Minimum", "Mínimo", "Minimo")), " °C")),
          list("Max", lstf_format_compact_stat(lstf_stat_lookup(pos, c("Maximum", "Máximo", "Maximo")), " °C")),
          list("SD", lstf_format_compact_stat(lstf_stat_lookup(disp, c("Standard deviation", "Desvío", "Desvio")), " °C")),
          list("n", lstf_format_compact_stat(lstf_stat_lookup(pos, c("^n$"))))
        )
      }

      if (identical(preset, "status")) {
        return(div(
          div(class = "lstf-info-card-title", paste0("Slot ", i, " · Processing status")),
          div(class = "lstf-info-card-grid",
              div(class = "lstf-info-line", span(class = "lstf-info-line-name", "File"), span(class = "lstf-info-line-value", file_label)),
              div(class = "lstf-info-line", span(class = "lstf-info-line-name", "Status"), span(class = "lstf-info-line-value", status_text()))
          )
        ))
      }

      children <- list(
        div(class = "lstf-info-card-title", paste0("Slot ", i, " · Information")),
        div(class = "lstf-info-line", span(class = "lstf-info-line-name", "File"), span(class = "lstf-info-line-value", file_label))
      )

      if (preset %in% c("summary", "time")) {
        children <- c(children, list(
          div(class = "lstf-info-line", span(class = "lstf-info-line-name", "UTC"), span(class = "lstf-info-line-value", utc_text)),
          div(class = "lstf-info-line", span(class = "lstf-info-line-name", "Local"), span(class = "lstf-info-line-value", local_text)),
          div(class = "lstf-info-line", span(class = "lstf-info-line-name", "Selected TZ"), span(class = "lstf-info-line-value", selected_text))
        ))
      }

      if (length(stat_rows) > 0) {
        children <- c(children, list(
          div(
            class = "lstf-info-stats",
            lapply(stat_rows, function(x) {
              div(
                class = "lstf-info-stat-row",
                span(class = "lstf-info-stat-name", x[[1]]),
                span(class = "lstf-info-stat-value", x[[2]])
              )
            })
          )
        ))
      }

      div(class = "lstf-info-card-grid", children)
    }

    for (i in 1:100) {
      local({
        ii <- i
        output[[paste0("layout_info_cell_", ii)]] <- renderUI({
          build_layout_info_cell(ii)
        })
        output[[paste0("map_", ii)]] <- renderLeaflet({
          layout_slot_count()
          cell_type(ii)
          build_view_leaflet(ii)
        })
        outputOptions(output, paste0("map_", ii), suspendWhenHidden = FALSE)
      })
    }


    output$map <- renderLeaflet({

      projection <- input$map_projection

      if (is.null(projection)) {
        projection <- DEFAULT_PROJECTION
      }

      base_selected <- isolate(input$base_map)

      if (is.null(base_selected)) {
        base_selected <- default_base_for_projection(projection)
      }

      if (projection == "goes") {
        return(
          leaflet(
            options = leafletOptions(
              crs = leafletCRS(crsClass = "L.CRS.Simple"),
              zoomControl = TRUE,
              minZoom = -5,
              maxZoom = 5,
              attributionControl = FALSE
            )
          ) %>%
            addMapPane("pngPane", zIndex = 450) %>%
            addMapPane("refPane", zIndex = 650) %>%
            setView(lng = 0, lat = 0, zoom = -2)
        )
      }

      if (projection == "wgs84") {
        m <- leaflet(
          options = leafletOptions(
            crs = leafletCRS(crsClass = "L.CRS.EPSG4326"),
            zoomControl = TRUE,
            minZoom = 1,
            maxZoom = 10,
            zoomSnap = 0.10,
            zoomDelta = 0.10,
            worldCopyJump = FALSE,
            attributionControl = TRUE
          )
        ) %>%
          addMapPane("pngPane", zIndex = 450) %>%
          addMapPane("refPane", zIndex = 650) %>%
          setView(lng = 0, lat = 0, zoom = 2)

        m <- add_base_layer_to_map(
          m = m,
          projection = projection,
          base_id = base_selected
        )

        return(m)
      }

      m <- leaflet(
        options = leafletOptions(
          zoomControl = TRUE,
          minZoom = 1,
          maxZoom = 10,
          zoomSnap = 0.10,
          zoomDelta = 0.10,
          worldCopyJump = FALSE,
          attributionControl = TRUE
        )
      ) %>%
        addMapPane("pngPane", zIndex = 450) %>%
        addMapPane("refPane", zIndex = 650) %>%
        setView(lng = 0, lat = 0, zoom = 2)

      m <- add_base_layer_to_map(
        m = m,
        projection = projection,
        base_id = base_selected
      )

      m
    })

    observeEvent(input$map_projection, {

      projection_now <- isolate(input$map_projection)

      if (is.null(projection_now)) {
        projection_now <- DEFAULT_PROJECTION
      }

      choices_now <- BASE_MAPS_BY_PROJECTION[[projection_now]]

      if (is.null(choices_now) || length(choices_now) == 0) {
        choices_now <- c("No geographic base map" = "none")
      }

      updateRadioButtons(
        session = session,
        inputId = "base_map",
        choices = choices_now,
        selected = default_base_for_projection(projection_now)
      )

      processed <- last_processed()

      session$onFlushed(function() {

        if (is.null(processed)) {
          return()
        }

        session$sendCustomMessage(
          type = session$ns("reload-lstf"),
          message = list(
            url = selected_lstf_url(projection_now, processed),
            visible = isTRUE(isolate(input$show_lstf)),
            projection = projection_now,
            nrow = processed$original_nrow,
            ncol = processed$original_ncol
          )
        )

      }, once = TRUE)

    }, ignoreInit = TRUE)

    observeEvent(input$show_lstf, {
      session$sendCustomMessage(
        type = session$ns("toggle-lstf"),
        message = list(
          visible = isTRUE(input$show_lstf)
        )
      )
    }, ignoreInit = TRUE)

    observeEvent(input$base_map, {

      projection <- isolate(input$map_projection)

      if (is.null(projection)) {
        projection <- DEFAULT_PROJECTION
      }

      proxy <- leafletProxy("map", session = session)

      proxy <- add_base_layer_to_proxy(
        proxy = proxy,
        projection = projection,
        base_id = input$base_map
      )

    }, ignoreInit = TRUE)

    observe({

      selected <- input$reference_layers

      projection <- input$map_projection

      if (is.null(projection)) {
        projection <- DEFAULT_PROJECTION
      }

      proxy <- leafletProxy("map", session = session) %>%
        clearGroup("countries") %>%
        clearGroup("admin1") %>%
        clearGroup("capitals")

      if (projection == "goes") {
        return()
      }

      if (is.null(selected) || length(selected) == 0) {
        return()
      }

      if ("countries" %in% selected && !is.null(REF_LAYERS$countries)) {
        proxy <- proxy %>%
          addPolygons(
            data = REF_LAYERS$countries,
            group = "countries",
            fill = FALSE,
            color = "#ffffff",
            weight = 1.2,
            opacity = 1,
            label = ~name,
            options = pathOptions(pane = "refPane")
          )
      }

      if ("admin1" %in% selected && !is.null(REF_LAYERS$admin1_argentina)) {
        label_col <- if ("name" %in% names(REF_LAYERS$admin1_argentina)) {
          REF_LAYERS$admin1_argentina$name
        } else {
          rep("Admin 1", nrow(REF_LAYERS$admin1_argentina))
        }

        proxy <- proxy %>%
          addPolygons(
            data = REF_LAYERS$admin1_argentina,
            group = "admin1",
            fill = FALSE,
            color = "#00ffff",
            weight = 1.6,
            opacity = 1,
            label = label_col,
            options = pathOptions(pane = "refPane")
          )
      }

      if ("capitals" %in% selected && !is.null(REF_LAYERS$capitals)) {
        cap_label <- if ("NAME" %in% names(REF_LAYERS$capitals)) {
          REF_LAYERS$capitals$NAME
        } else if ("name" %in% names(REF_LAYERS$capitals)) {
          REF_LAYERS$capitals$name
        } else {
          rep("Capital", nrow(REF_LAYERS$capitals))
        }

        proxy <- proxy %>%
          addCircleMarkers(
            data = REF_LAYERS$capitals,
            group = "capitals",
            radius = 3,
            stroke = TRUE,
            weight = 1,
            color = "#000000",
            fillColor = "#ffff00",
            fillOpacity = 0.95,
            opacity = 1,
            label = cap_label,
            options = pathOptions(pane = "refPane")
          )
      }
    })

    output$lstf_download_outputs_list <- renderUI({
      processed <- last_processed()

      if (is.null(processed) || is.null(processed$outputs_df) || nrow(processed$outputs_df) == 0) {
        return(div(
          class = "small-note",
          "No generated products are available for download yet. Process an LSTF image first."
        ))
      }

      df <- processed$outputs_df
      df <- df[!is.na(df$path) & file.exists(df$path), , drop = FALSE]

      if (nrow(df) == 0) {
        return(div(
          class = "small-note",
          "Processing exists, but no valid files were found on disk for download."
        ))
      }

      data_proc_now <- processed$data_proc_dir

      if (is.null(data_proc_now) || length(data_proc_now) == 0 || !dir.exists(data_proc_now[[1]])) {
        data_proc_now <- data_proc_dir
      }

      lstf_set_data_proc_resource_path(data_proc_now, resource_path = data_proc_resource_path)

      rows <- lapply(seq_len(nrow(df)), function(i) {
        file_path_i <- df$path[[i]]
        file_name_i <- df$file_name[[i]]

        if (is.na(file_name_i) || !nzchar(file_name_i)) {
          file_name_i <- basename(file_path_i)
        }

        # Keep the real filename. This name is NOT too long for Windows.
        # We only remove characters that are invalid in Windows filenames.
        file_name_i <- lstf_sanitize_download_filename(file_name_i)

        url_i <- lstf_data_proc_download_url(
          file_path = file_path_i,
          data_proc_dir = data_proc_now,
          resource_path = data_proc_resource_path
        )

        fnp_i <- if ("fnp_id" %in% names(df)) df$fnp_id[[i]] else "fnp"
        key_i <- df$key[[i]]
        ext_i <- toupper(df$extension[[i]])
        size_i <- if (!is.na(df$size_mb[[i]])) paste0(df$size_mb[[i]], " MB") else "size unknown"

        div(
          class = "lstf-download-row",
          div(
            div(class = "lstf-download-file-name", file_name_i),
            div(
              class = "lstf-download-meta",
              paste0("fnp: ", fnp_i, " | key: ", key_i, " | type: ", ext_i, " | size: ", size_i)
            )
          ),
          if (is.null(url_i) || is.na(url_i) || !nzchar(url_i)) {
            tags$button(
              class = "btn btn-default disabled",
              type = "button",
              "Not available"
            )
          } else {
            tags$a(
              href = url_i,
              download = file_name_i,
              class = "btn btn-primary",
              target = "_blank",
              paste0("Download ", ext_i)
            )
          }
        )
      })

      div(class = "lstf-download-list", rows)
    })

    observe({
      processed <- last_processed()

      if (is.null(processed) || is.null(processed$outputs_df) || nrow(processed$outputs_df) == 0) {
        return()
      }

      df <- processed$outputs_df
      df <- df[!is.na(df$path) & file.exists(df$path), , drop = FALSE]

      if (nrow(df) == 0) {
        return()
      }

      for (i in seq_len(nrow(df))) {
        row_i <- df[i, , drop = FALSE]
        output_id <- lstf_download_id_from_key(row_i$key[[1]])

        local({
          row_local <- row_i
          output_local <- output_id

          output[[output_local]] <- downloadHandler(
            filename = function() {
              fname <- row_local$file_name[[1]]

              if (is.na(fname) || !nzchar(fname)) {
                fname <- basename(row_local$path[[1]])
              }

              lstf_sanitize_download_filename(fname)
            },
            content = function(file) {
              src <- row_local$path[[1]]

              if (is.na(src) || !nzchar(src) || !file.exists(src)) {
                stop("The product does not exist on disk: ", src)
              }

              lstf_copy_download_file(src, file)
            },
            contentType = "application/octet-stream"
          )
        })
      }
    })

    output$download_all_products_zip <- downloadHandler(
      filename = function() {
        processed <- last_processed()
        base_name <- if (!is.null(current_key())) {
          tools::file_path_sans_ext(basename(current_key()))
        } else {
          "lstf_outputs"
        }

        paste0(base_name, "_all_products_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip")
      },
      content = function(file) {
        processed <- last_processed()

        validate(
          need(!is.null(processed), "No image has been processed yet."),
          need(!is.null(processed$outputs_df), "No generated products table is available."),
          need(nrow(processed$outputs_df) > 0, "No generated products are available to compress.")
        )

        files <- processed$outputs_df$path
        files <- files[!is.na(files) & file.exists(files)]

        validate(
          need(length(files) > 0, "No existing products are available to compress.")
        )

        lstf_make_outputs_zip(
          zipfile = file,
          files = files
        )
      },
      contentType = "application/zip"
    )

    observeEvent(input$map_screenshot_data, {
      x <- input$map_screenshot_data$data

      if (is.null(x) || !nzchar(x)) {
        showNotification(
          "No screenshot information was received.",
          type = "error",
          duration = 6
        )
        return()
      }

      x <- sub("^data:image/png;base64,", "", x)

      ok <- tryCatch({
        base64enc::base64decode(
          what = x,
          output = map_screenshot_png
        )
        TRUE
      }, error = function(e) {
        message("Error saving screenshot: ", e$message)
        FALSE
      })

      if (ok && file.exists(map_screenshot_png)) {
        showNotification(
          "Screenshot saved in the temporary folder. You can download it now.",
          type = "message",
          duration = 5
        )
      } else {
        showNotification(
          "The screenshot could not be saved.",
          type = "error",
          duration = 6
        )
      }
    })

    output$download_map_screenshot <- downloadHandler(
      filename = function() {
        paste0("map_screenshot_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".png")
      },
      content = function(file) {
        validate(
          need(
            file.exists(map_screenshot_png),
            "Capture a map screenshot first."
          )
        )

        file.copy(map_screenshot_png, file, overwrite = TRUE)
      },
      contentType = "image/png"
    )

    output$lst_hist_python_ui <- renderUI({
      processed <- last_processed()

      if (is.null(processed) || is.null(processed$histogram_plot_html) || !file.exists(processed$histogram_plot_html)) {
        return(div(
          class = "small-note",
          "No histogram has been generated yet. Process an LSTF image with FNP02."
        ))
      }

      data_proc_now <- processed$data_proc_dir

      if (is.null(data_proc_now) || length(data_proc_now) == 0 || !dir.exists(data_proc_now[[1]])) {
        return(div(class = "small-note", "The data_proc folder was not found for serving the histogram."))
      }

      lstf_set_data_proc_resource_path(data_proc_now, resource_path = data_proc_resource_path)

      url <- lstf_data_proc_url(
        file_path = processed$histogram_plot_html,
        data_proc_dir = data_proc_now,
        resource_path = data_proc_resource_path
      )

      tags$iframe(
        src = url,
        style = "width: 100%; height: 470px; border: none; background: white; border-radius: 8px;"
      )
    })

    output$lst_boxplot_python_ui <- renderUI({
      processed <- last_processed()

      if (is.null(processed) || is.null(processed$boxplot_plot_html) || !file.exists(processed$boxplot_plot_html)) {
        return(div(
          class = "small-note",
          "No boxplot has been generated yet. Process an LSTF image with FNP02."
        ))
      }

      data_proc_now <- processed$data_proc_dir

      if (is.null(data_proc_now) || length(data_proc_now) == 0 || !dir.exists(data_proc_now[[1]])) {
        return(div(class = "small-note", "The data_proc folder was not found for serving the boxplot."))
      }

      lstf_set_data_proc_resource_path(data_proc_now, resource_path = data_proc_resource_path)

      url <- lstf_data_proc_url(
        file_path = processed$boxplot_plot_html,
        data_proc_dir = data_proc_now,
        resource_path = data_proc_resource_path
      )

      tags$iframe(
        src = url,
        style = "width: 100%; height: 470px; border: none; background: white; border-radius: 8px;"
      )
    })

    output$lst_hist <- renderPlotly({
      vals <- hist_data()

      if (is.null(vals) || length(vals) == 0) {
        plot_ly() %>%
          layout(
            title = "No data yet",
            xaxis = list(
              title = "Land surface temperature, °C",
              range = c(HIST_MIN_C, HIST_MAX_C)
            ),
            yaxis = list(title = "Frecuencia")
          )
      } else {
        vals_plot <- vals[is.finite(vals)]
        vals_plot <- vals_plot[
          vals_plot >= HIST_MIN_C &
            vals_plot <= HIST_MAX_C
        ]

        if (length(vals_plot) == 0) {
          plot_ly() %>%
            layout(
              title = "No data within the -70 to 70 °C range",
              xaxis = list(
                title = "Land surface temperature, °C",
                range = c(HIST_MIN_C, HIST_MAX_C)
              ),
              yaxis = list(title = "Frecuencia")
            )
        } else {
          breaks <- seq(HIST_MIN_C, HIST_MAX_C, by = 2)

          h <- hist(
            vals_plot,
            breaks = breaks,
            plot = FALSE,
            include.lowest = TRUE,
            right = FALSE
          )

          mids <- h$mids
          counts <- h$counts
          bar_cols <- lst_color_for_values(mids)

          hist_df <- data.frame(
            xmin = h$breaks[-length(h$breaks)],
            xmax = h$breaks[-1],
            mid = mids,
            count = counts,
            color = bar_cols,
            label = paste0(
              "[",
              h$breaks[-length(h$breaks)],
              ", ",
              h$breaks[-1],
              ") °C"
            )
          )

          plot_ly(
            data = hist_df,
            x = ~mid,
            y = ~count,
            type = "bar",
            marker = list(
              color = ~color,
              line = list(color = "rgba(255,255,255,0)", width = 0)
            ),
            width = 2,
            hovertemplate = paste(
              "Intervalo: %{customdata}<br>",
              "Centro: %{x:.1f} °C<br>",
              "Frecuencia: %{y}<extra></extra>"
            ),
            customdata = ~label
          ) %>%
            layout(
              title = "LST histogram",
              bargap = 0,
              xaxis = list(
                title = "Land surface temperature, °C",
                range = c(HIST_MIN_C, HIST_MAX_C),
                tickmode = "array",
                tickvals = seq(-70, 70, by = 10)
              ),
              yaxis = list(
                title = "Frecuencia",
                rangemode = "tozero"
              ),
              shapes = list(
                list(
                  type = "line",
                  x0 = LST_COLOR_MIN_C,
                  x1 = LST_COLOR_MIN_C,
                  y0 = 0,
                  y1 = 1,
                  yref = "paper",
                  line = list(color = "black", width = 2, dash = "dash")
                ),
                list(
                  type = "line",
                  x0 = LST_COLOR_MAX_C,
                  x1 = LST_COLOR_MAX_C,
                  y0 = 0,
                  y1 = 1,
                  yref = "paper",
                  line = list(color = "black", width = 2, dash = "dash")
                )
              ),
              annotations = list(
                list(
                  x = LST_COLOR_MIN_C,
                  y = 1,
                  yref = "paper",
                  text = "-60",
                  showarrow = FALSE,
                  xanchor = "left",
                  yanchor = "top"
                ),
                list(
                  x = LST_COLOR_MAX_C,
                  y = 1,
                  yref = "paper",
                  text = "60",
                  showarrow = FALSE,
                  xanchor = "right",
                  yanchor = "top"
                )
              ),
              margin = list(l = 70, r = 25, b = 70, t = 55)
            ) %>%
            config(
              displayModeBar = TRUE,
              responsive = TRUE
            )
        }
      }
    })

    output$general_info_table <- renderTable({
      x <- general_info_data()

      if (is.null(x)) {
        data.frame(
          Measure = "No data yet",
          Value = ""
        )
      } else {
        x
      }
    }, striped = TRUE, bordered = TRUE, spacing = "xs")

    output$pixel_info_table <- renderTable({
      x <- pixel_info_data()

      if (is.null(x)) {
        data.frame(
          Measure = "No data yet",
          n = "",
          Percentage = ""
        )
      } else {
        x
      }
    }, striped = TRUE, bordered = TRUE, spacing = "xs")

    output$position_stats_table <- renderTable({
      x <- position_stats_data()

      if (is.null(x)) {
        data.frame(
          Measure = "No data yet",
          Value = ""
        )
      } else {
        x
      }
    }, striped = TRUE, bordered = TRUE, spacing = "xs")

    output$dispersion_stats_table <- renderTable({
      x <- dispersion_stats_data()

      if (is.null(x)) {
        data.frame(
          Measure = "No data yet",
          Value = ""
        )
      } else {
        x
      }
    }, striped = TRUE, bordered = TRUE, spacing = "xs")

    output$color_scale_plot <- renderPlotly({
      pal <- lst_palette(256)

      x <- seq(LST_COLOR_MIN_C, LST_COLOR_MAX_C, length.out = 256)
      z <- matrix(x, nrow = 1)

      tick_vals <- seq(LST_COLOR_MIN_C, LST_COLOR_MAX_C, by = 20)

      plot_ly(
        x = x,
        y = c(""),
        z = z,
        type = "heatmap",
        colorscale = plotly_colorscale_from_palette(pal),
        showscale = FALSE,
        hovertemplate = "%{x:.1f} °C<extra></extra>"
      ) %>%
        layout(
          title = NULL,
          autosize = TRUE,
          xaxis = list(
            title = "",
            range = c(LST_COLOR_MIN_C, LST_COLOR_MAX_C),
            tickmode = "array",
            tickvals = tick_vals,
            ticktext = paste0(tick_vals, " °C"),
            side = "top",
            fixedrange = TRUE,
            showgrid = FALSE,
            zeroline = FALSE,
            showline = FALSE,
            ticks = "",
            tickfont = list(size = 12)
          ),
          yaxis = list(
            title = "",
            showticklabels = FALSE,
            showgrid = FALSE,
            zeroline = FALSE,
            fixedrange = TRUE
          ),
          annotations = list(
            list(
              x = 0.5,
              y = -0.62,
              xref = "paper",
              yref = "paper",
              text = "Land surface temperature, °C",
              showarrow = FALSE,
              font = list(size = 12)
            )
          ),
          margin = list(l = 0, r = 0, t = 32, b = 38),
          height = 105
        ) %>%
        config(
          displayModeBar = FALSE,
          responsive = TRUE
        )
    })

    outputOptions(output, "lst_hist_python_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "lst_boxplot_python_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "general_info_table", suspendWhenHidden = FALSE)
    outputOptions(output, "pixel_info_table", suspendWhenHidden = FALSE)
    outputOptions(output, "position_stats_table", suspendWhenHidden = FALSE)
    outputOptions(output, "dispersion_stats_table", suspendWhenHidden = FALSE)
    outputOptions(output, "color_scale_plot", suspendWhenHidden = FALSE)

    # Estos outputs viven en paneles ocultos/mostrados por JavaScript.
    # Shiny no siempre detecta ese cambio de visibilidad, así que los mantenemos activos
    # para que Descargas y Screenshot sean menús realmente independientes.
    outputOptions(output, "lstf_download_outputs_list", suspendWhenHidden = FALSE)

    lstf_process_and_load <- function(
    nc_file,
    source_label = basename(nc_file),
    progress_title = "Processing GOES LSTF"
    ) {
      if (is.null(nc_file) || length(nc_file) == 0 || !nzchar(nc_file[[1]])) {
        showNotification("No LSTF file is selected for processing.", type = "warning", duration = 6)
        return(invisible(FALSE))
      }

      if (!file.exists(nc_file[[1]])) {
        showNotification("The selected file no longer exists.", type = "error", duration = 8)
        return(invisible(FALSE))
      }

      nc_file <- normalizePath(nc_file[[1]], winslash = "/", mustWork = TRUE)

      if (!lstf_path_is_inside_dir(nc_file, download_dir)) {
        showNotification("The selected file is outside the configured data_raw folder.", type = "error", duration = 8)
        return(invisible(FALSE))
      }

      status_log <- character()

      add_status <- function(txt) {
        txt <- as.character(txt)

        status_log <<- c(
          status_log,
          paste0(timestamp_ms(), " - ", txt)
        )

        nuevo_texto <- paste(status_log, collapse = "\n")
        status_text(nuevo_texto)

        session$sendCustomMessage(
          type = session$ns("update-status-live"),
          message = list(text = nuevo_texto)
        )

        try(session$flushReact(), silent = TRUE)
        message(txt)
      }

      lstf_set_selection_inputs_enabled(FALSE)
      on.exit(lstf_set_selection_inputs_enabled(TRUE), add = TRUE)

      ok <- FALSE

      withProgress(message = progress_title, value = 0, {
        step <- 0

        progress_status <- function(txt) {
          step <<- min(step + 1, 18)
          incProgress(amount = 1 / 18, detail = txt)
          add_status(txt)
        }

        info <- tryCatch({
          progress_status("Processing selected NetCDF file with Python pipeline.")

          lstf_process_existing_nc(
            nc_file = nc_file,
            source_label = source_label,
            status_fun = progress_status,
            data_proc_resource_path = data_proc_resource_path
          )
        }, error = function(e) {
          add_status(paste("ERROR:", e$message))

          showNotification(
            paste("Error:", e$message),
            type = "error",
            duration = 10
          )

          return(NULL)
        })

        if (is.null(info)) {
          return()
        }

        progress_status("Reading FNP02 Plotly objects and statistics tables generated by Python...")

        general_info_data(info$processed$general_info)
        pixel_info_data(info$processed$pixel_info)
        position_stats_data(info$processed$position_stats)
        dispersion_stats_data(info$processed$dispersion_stats)
        hist_data(NULL)

        progress_status("Loading PNG products from data_proc into all active map views...")

        current_key(info$key)
        current_path(info$path)
        last_update(Sys.time())
        last_processed(info$processed)
        stats_source_file(basename(info$key))

        projection <- input$map_projection

        if (is.null(projection)) {
          projection <- DEFAULT_PROJECTION
        }

        session$sendCustomMessage(
          type = session$ns("reload-lstf"),
          message = list(
            url = selected_lstf_url(projection, info$processed),
            visible = isTRUE(input$show_lstf),
            projection = projection,
            nrow = info$processed$original_nrow,
            ncol = info$processed$original_ncol
          )
        )

        progress_status("Image loaded into the active map views.")

        showNotification(
          paste("LSTF image processed with Python pipeline:", basename(info$key)),
          type = "message",
          duration = 6
        )

        ok <- TRUE
      })

      invisible(ok)
    }

    observeEvent(input$process_latest_lstf, {
      status_log <- character()

      add_status <- function(txt) {
        txt <- as.character(txt)

        status_log <<- c(
          status_log,
          paste0(timestamp_ms(), " - ", txt)
        )

        nuevo_texto <- paste(status_log, collapse = "\n")
        status_text(nuevo_texto)

        session$sendCustomMessage(
          type = session$ns("update-status-live"),
          message = list(text = nuevo_texto)
        )

        try(session$flushReact(), silent = TRUE)
        message(txt)
      }

      latest <- NULL

      lstf_set_selection_inputs_enabled(FALSE)

      withProgress(message = "Searching latest GOES LSTF", value = 0, {
        latest <- tryCatch({
          lstf_download_latest_for_position(
            position = input$lstf_position,
            download_dir = download_dir,
            hours_back = LSTF_LATEST_LOOKBACK_HOURS,
            status_fun = function(txt) {
              incProgress(0.04, detail = txt)
              add_status(txt)
            }
          )
        }, error = function(e) {
          add_status(paste("ERROR:", e$message))

          showNotification(
            paste("Error:", e$message),
            type = "error",
            duration = 10
          )

          return(NULL)
        })
      })

      lstf_set_selection_inputs_enabled(TRUE)

      if (is.null(latest)) {
        return()
      }

      local_nc_refresh_counter(local_nc_refresh_counter() + 1L)

      latest_time <- latest$start_time_utc

      if (!is.null(latest_time) && !is.na(latest_time)) {
        latest_candidates <- tryCatch({
          lstf_filter_local_candidates(
            download_dir = download_dir,
            position = input$lstf_position,
            dates_utc = as.Date(latest_time, tz = "UTC"),
            hour_utc = format(latest_time, "%H", tz = "UTC")
          )
        }, error = function(e) {
          NULL
        })

        if (!is.null(latest_candidates) && nrow(latest_candidates) > 0) {
          lstf_candidates(latest_candidates)
        }
      }

      lstf_process_and_load(
        nc_file = latest$path,
        source_label = latest$key,
        progress_title = "Processing latest GOES LSTF"
      )
    }, ignoreInit = TRUE)

    observeEvent(input$refresh_lstf, {

      status_log <- character()

      add_status <- function(txt) {
        txt <- as.character(txt)

        status_log <<- c(
          status_log,
          paste0(timestamp_ms(), " - ", txt)
        )

        nuevo_texto <- paste(status_log, collapse = "\n")

        status_text(nuevo_texto)

        session$sendCustomMessage(
          type = session$ns("update-status-live"),
          message = list(text = nuevo_texto)
        )

        try(session$flushReact(), silent = TRUE)

        message(txt)
      }

      lstf_file_locked(FALSE)
      lstf_locked_file(NULL)
      lstf_set_selection_inputs_enabled(FALSE)
      on.exit(lstf_set_selection_inputs_enabled(TRUE), add = TRUE)

      mode_now <- input$lstf_selection_mode

      if (is.null(mode_now) || length(mode_now) == 0 || is.na(mode_now[[1]]) || !nzchar(mode_now[[1]])) {
        mode_now <- "latest"
      }

      mode_now <- mode_now[[1]]

      withProgress(message = "Preparing GOES LSTF files", value = 0, {
        incProgress(0.05, detail = "Preparing selection mode")

        if (identical(mode_now, "latest")) {
          latest <- tryCatch({
            add_status("Selected mode: latest available file.")

            lstf_download_latest_for_position(
              position = input$lstf_position,
              download_dir = download_dir,
              hours_back = LSTF_LATEST_LOOKBACK_HOURS,
              status_fun = function(txt) {
                incProgress(0.04, detail = txt)
                add_status(txt)
              }
            )
          }, error = function(e) {
            add_status(paste("ERROR:", e$message))

            showNotification(
              paste("Error:", e$message),
              type = "error",
              duration = 10
            )

            return(NULL)
          })

          if (is.null(latest)) {
            return()
          }

          local_nc_refresh_counter(local_nc_refresh_counter() + 1L)

          latest_candidates <- tryCatch({
            lstf_filter_local_candidates(
              download_dir = download_dir,
              position = input$lstf_position,
              dates_utc = as.Date(latest$start_time_utc, tz = "UTC"),
              hour_utc = format(latest$start_time_utc, "%H", tz = "UTC")
            )
          }, error = function(e) {
            NULL
          })

          if (!is.null(latest_candidates) && nrow(latest_candidates) > 0) {
            latest_file <- basename(latest$path)
            idx <- which(latest_candidates$file == latest_file | basename(latest_candidates$path) == latest_file)

            if (length(idx) > 0) {
              latest_candidates <- latest_candidates[idx[1], , drop = FALSE]
            }
          }

          if (is.null(latest_candidates) || nrow(latest_candidates) == 0) {
            latest_candidates <- lstf_candidate_row_from_file(
              path = latest$path,
              position = input$lstf_position,
              bucket = latest$bucket,
              satellite = latest$satellite,
              key = latest$key,
              start_time_utc = latest$start_time_utc
            )
          }

          lstf_candidates(latest_candidates)

          add_status(paste("Latest available file prepared:", basename(latest$path)))
          add_status("Now press 'Process selected file' to run the Python pipeline.")

          showNotification(
            paste("Latest available LSTF prepared:", basename(latest$path)),
            type = "message",
            duration = 6
          )

          return()
        }

        date_mode_now <- if (identical(mode_now, "range")) "range" else "single"

        add_status(if (identical(date_mode_now, "range")) {
          "Selected mode: file range."
        } else {
          "Selected mode: specific file."
        })

        result <- tryCatch({
          lstf_search_or_download_selection(
            download_dir = download_dir,
            position = input$lstf_position,
            date_mode = date_mode_now,
            single_date_utc = input$lstf_single_date_utc,
            date_range_utc = input$lstf_date_range_utc,
            hour_utc = input$lstf_hour_utc,
            search_action = input$lstf_search_action,
            status_fun = function(txt) {
              incProgress(0.04, detail = txt)
              add_status(txt)
            }
          )
        }, error = function(e) {
          add_status(paste("ERROR:", e$message))

          showNotification(
            paste("Error:", e$message),
            type = "error",
            duration = 10
          )

          return(NULL)
        })

        if (is.null(result)) {
          return()
        }

        lstf_candidates(result$candidates)
        local_nc_refresh_counter(local_nc_refresh_counter() + 1L)

        if (isTRUE(result$downloaded)) {
          add_status("Missing LSTF slot(s) were downloaded when available online.")
        } else {
          add_status("No download was performed.")
        }

        n_candidates <- if (is.null(result$candidates)) 0L else nrow(result$candidates)

        if (n_candidates > 0) {
          add_status("Choose a file from the list and press 'Process selected file'.")
        } else {
          add_status("No file is available for processing with the selected criteria.")
        }

        showNotification(
          paste("LSTF files available:", n_candidates),
          type = if (n_candidates > 0) "message" else "warning",
          duration = 5
        )
      })
    }, ignoreInit = TRUE)

    observeEvent(input$process_lstf, {
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        showNotification("Search for or download an LSTF file first.", type = "warning", duration = 6)
        return()
      }

      selected_file <- input$lstf_candidate_file

      if (is.null(selected_file) || !nzchar(selected_file) || !file.exists(selected_file)) {
        showNotification("Select a valid LSTF file before processing.", type = "error", duration = 6)
        return()
      }

      lstf_process_and_load(
        nc_file = selected_file,
        source_label = basename(selected_file),
        progress_title = "Processing selected GOES LSTF"
      )
    }, ignoreInit = TRUE)
  })
}

# Alias v05 opcionales para nuevos llamados

mod_goes_lstf_05_ui <- mod_goes_lstf_05_python_ui
mod_goes_lstf_05_server <- mod_goes_lstf_05_python_server

# Experimental multiview aliases
mod_goes_lstf_05_multiview_ui <- mod_goes_lstf_05_python_ui
mod_goes_lstf_05_multiview_server <- mod_goes_lstf_05_python_server

mod_goes_lstf_05_matrix_ui <- mod_goes_lstf_05_python_ui
mod_goes_lstf_05_matrix_server <- mod_goes_lstf_05_python_server

