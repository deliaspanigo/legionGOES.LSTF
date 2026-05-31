library(shiny)
library(bslib)
library(leaflet)
library(htmlwidgets)
library(httr)
library(xml2)
library(stringr)
library(lubridate)
library(purrr)
library(png)
library(sf)
library(rnaturalearth)
library(processx)
library(jsonlite)
library(DT)

# ============================================================
# mod_goes_lstf_02_v06_free_workspace_clean.R
#
# v05 basada en tu v04:
# - Cleaned version: removed obsolete R-side raster/plot processing.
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

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) {
    y
  } else {
    x
  }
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
          group = "base_tiles",
          options = providerTileOptions(
            noWrap = TRUE
          )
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
            version = "1.1.1",
            noWrap = TRUE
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
            version = "1.1.1",
            noWrap = TRUE
          )
        )
    }

    return(m)
  }

  m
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



lstf_find_latest_candidate_for_position <- function(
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

  status_fun("Searching latest available LSTF file without downloading...")

  candidates <- list()

  for (tt in times) {
    tt <- lubridate::with_tz(tt, "UTC")
    d <- as.Date(tt, tz = "UTC")

    sat <- core_resolve_satellite(position, d)
    bucket_now <- sat$bucket
    satellite_now <- sat$satellite
    goes_code <- core_satellite_code(satellite_now)

    px <- make_goes_prefix(tt, product = product)

    status_fun(paste("Listing:", bucket_now, "/", px))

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
  local_path <- file.path(download_dir, latest$file[[1]])

  status_fun(paste("Latest online file listed:", latest$file[[1]]))
  status_fun(paste("UTC time:", format(latest$start_time_utc[[1]], "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")))

  lstf_candidate_row_from_expected(
    path = local_path,
    position = position,
    bucket = latest$bucket[[1]],
    satellite = latest$satellite[[1]],
    key = latest$key[[1]],
    start_time_utc = latest$start_time_utc[[1]]
  )
}

lstf_list_candidates_online_local <- function(
    download_dir,
    position = "EAST",
    date_mode = "single",
    single_date_utc,
    date_range_utc,
    hour_utc = "ALL",
    product = PRODUCT,
    status_fun = default_status_fun
) {
  lstf_check_goes_core()

  download_dir <- lstf_normalize_download_dir(download_dir)

  dates_utc <- lstf_make_date_sequence(
    date_mode = date_mode,
    single_date = single_date_utc,
    date_range = date_range_utc
  )

  requested_slots <- lstf_make_requested_slots(
    dates_utc = dates_utc,
    hour_utc = hour_utc
  )

  status_fun("Listing local and online LSTF files. No download will be performed now.")
  status_fun(paste("UTC days:", paste(as.character(dates_utc), collapse = ", ")))
  status_fun(paste("UTC hour:", as.character(hour_utc)))

  local_candidates <- tryCatch({
    lstf_filter_local_candidates(
      download_dir = download_dir,
      position = position,
      dates_utc = dates_utc,
      hour_utc = hour_utc
    )
  }, error = function(e) {
    status_fun(paste("Local listing warning:", e$message))
    NULL
  })

  core_resolve_satellite <- lstf_goes_core_function("goes_resolve_satellite")
  core_satellite_code <- lstf_goes_core_function("goes_satellite_code")

  online_rows <- list()

  for (i in seq_len(nrow(requested_slots))) {
    slot_date <- as.Date(requested_slots$date_utc[[i]])
    slot_hour <- requested_slots$hour_utc[[i]]

    tt <- as.POSIXct(
      paste0(as.character(slot_date), " ", slot_hour, ":00:00"),
      tz = "UTC"
    )

    sat <- core_resolve_satellite(position, slot_date)
    bucket_now <- sat$bucket
    satellite_now <- sat$satellite
    goes_code <- core_satellite_code(satellite_now)

    px <- make_goes_prefix(tt, product = product)
    status_fun(paste("Listing online:", bucket_now, "/", px))

    keys <- tryCatch({
      list_s3_keys(bucket_now, px)
    }, error = function(e) {
      status_fun(paste("Online listing warning:", e$message))
      character()
    })

    keys <- keys[stringr::str_detect(keys, "\\.nc$")]

    if (length(keys) > 0 && !is.null(goes_code) && nzchar(goes_code)) {
      keys <- keys[grepl(paste0("_", goes_code, "_s"), basename(keys), fixed = TRUE)]
    }

    if (length(keys) == 0) {
      next
    }

    for (key_now in keys) {
      file_now <- basename(key_now)
      local_path <- file.path(download_dir, file_now)
      start_time_utc <- lstf_parse_goes_start_time_from_file(file_now)

      online_rows[[length(online_rows) + 1L]] <- lstf_candidate_row_from_expected(
        path = local_path,
        position = position,
        bucket = bucket_now,
        satellite = satellite_now,
        key = key_now,
        start_time_utc = start_time_utc
      )
    }
  }

  pieces <- list()

  if (!is.null(online_rows) && length(online_rows) > 0) {
    pieces[[length(pieces) + 1L]] <- do.call(rbind, online_rows)
  }

  if (!is.null(local_candidates) && nrow(local_candidates) > 0) {
    pieces[[length(pieces) + 1L]] <- local_candidates
  }

  if (length(pieces) == 0) {
    return(list(
      candidates = data.frame(),
      downloaded = FALSE,
      requested_slots = requested_slots,
      missing_slots = requested_slots
    ))
  }

  all_cols <- unique(unlist(lapply(pieces, names)))

  pieces <- lapply(pieces, function(df) {
    missing_cols <- setdiff(all_cols, names(df))

    for (mc in missing_cols) {
      df[[mc]] <- NA
    }

    df[, all_cols, drop = FALSE]
  })

  out <- do.call(rbind, pieces)

  out$file_key <- ifelse(!is.na(out$file) & nzchar(out$file), out$file, basename(out$path))
  out <- out[!duplicated(out$file_key), , drop = FALSE]
  out$file_key <- NULL

  if ("start_time_utc" %in% names(out)) {
    out <- out[order(out$start_time_utc, out$file), , drop = FALSE]
  }

  out$short_label <- paste0(
    sprintf("%03d", seq_len(nrow(out))),
    " | ",
    ifelse(
      !is.na(out$start_time_utc),
      format(out$start_time_utc, "%Y-%m-%d %H:%M UTC", tz = "UTC"),
      "UTC time unavailable"
    ),
    " | ",
    ifelse(file.exists(out$path), paste0(out$size_mb, " MB"), "not local")
  )

  out$label <- paste0(out$short_label, " | ", out$file)
  rownames(out) <- NULL

  local_slots <- if (!is.null(local_candidates) && nrow(local_candidates) > 0) unique(local_candidates$slot_key) else character()

  missing_slots <- requested_slots[
    !requested_slots$slot_key %in% local_slots,
    ,
    drop = FALSE
  ]

  list(
    candidates = out,
    downloaded = FALSE,
    requested_slots = requested_slots,
    missing_slots = missing_slots
  )
}


# ============================================================
# 5B) EXTERNAL JOBS FOR NON-BLOCKING UI
#     - List files worker uses processx when available.
#     - Shiny remains responsive and polls status/log/result files.
# ============================================================

lstf_job_timestamp_id <- function() {
  paste0(format(Sys.time(), "%Y%m%d_%H%M%OS3"), "_", sprintf("%04d", sample.int(9999, 1)))
}

lstf_safe_job_id <- function(x) {
  x <- gsub("[^A-Za-z0-9_\\-]", "_", as.character(x[[1]]))
  if (!nzchar(x)) {
    x <- lstf_job_timestamp_id()
  }
  x
}

lstf_job_write_json <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp_", Sys.getpid(), "_", sample.int(999999, 1))
  jsonlite::write_json(
    x,
    path = tmp,
    auto_unbox = TRUE,
    pretty = TRUE,
    null = "null"
  )
  file.rename(tmp, path)
  invisible(path)
}

lstf_job_read_json <- function(path) {
  if (is.null(path) || length(path) == 0 || !file.exists(path[[1]])) {
    return(NULL)
  }

  tryCatch(
    jsonlite::read_json(path[[1]], simplifyVector = TRUE),
    error = function(e) NULL
  )
}

lstf_job_read_log <- function(path) {
  if (is.null(path) || length(path) == 0 || !file.exists(path[[1]])) {
    return("")
  }

  paste(readLines(path[[1]], warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

lstf_job_result_candidates <- function(result) {
  if (is.null(result)) {
    return(NULL)
  }

  if (is.data.frame(result)) {
    return(result)
  }

  if (is.list(result) && "candidates" %in% names(result) && is.data.frame(result$candidates)) {
    return(result$candidates)
  }

  NULL
}

lstf_deparse_for_worker <- function(fn_name) {
  fn <- get(fn_name, mode = "function", inherits = TRUE)
  paste0(fn_name, " <- ", paste(deparse(fn), collapse = "\n"))
}

lstf_write_list_files_worker_script <- function(script_path) {
  worker_functions <- c(
    "default_status_fun",
    "make_goes_prefix",
    "list_s3_keys",
    "lstf_goes_core_function",
    "lstf_check_goes_core",
    "lstf_normalize_download_dir",
    "lstf_list_local_nc_files_in_download_dir",
    "lstf_parse_goes_start_time_from_file",
    "lstf_make_date_sequence",
    "lstf_make_requested_slots",
    "lstf_filter_local_candidates",
    "lstf_candidate_row_from_expected",
    "lstf_find_latest_candidate_for_position",
    "lstf_list_candidates_online_local"
  )

  fn_src <- paste(vapply(worker_functions, lstf_deparse_for_worker, character(1)), collapse = "\n\n")

  script <- paste0(
    "options(warn = 1)\n",
    "suppressPackageStartupMessages({\n",
    "  library(jsonlite)\n",
    "  library(lubridate)\n",
    "  library(httr)\n",
    "  library(xml2)\n",
    "  library(stringr)\n",
    "})\n\n",
    "try(suppressPackageStartupMessages(library(legionGOES.downloader)), silent = TRUE)\n\n",
    "BUCKET <- \"", BUCKET, "\"\n",
    "PRODUCT <- \"", PRODUCT, "\"\n",
    "LSTF_LATEST_LOOKBACK_HOURS <- ", as.integer(LSTF_LATEST_LOOKBACK_HOURS), "L\n\n",
    "timestamp_ms <- function() format(Sys.time(), \"%Y-%m-%d %H:%M:%OS3\")\n\n",
    "lstf_worker_write_json <- function(x, path) {\n",
    "  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)\n",
    "  tmp <- paste0(path, '.tmp_', Sys.getpid(), '_', sample.int(999999, 1))\n",
    "  jsonlite::write_json(x, tmp, auto_unbox = TRUE, pretty = TRUE, null = 'null')\n",
    "  file.rename(tmp, path)\n",
    "  invisible(path)\n",
    "}\n\n",
    fn_src,
    "\n\n",
    "args <- commandArgs(trailingOnly = TRUE)\n",
    "if (length(args) < 1) stop('Missing request path.')\n",
    "request_path <- normalizePath(args[[1]], winslash = '/', mustWork = TRUE)\n",
    "request <- jsonlite::read_json(request_path, simplifyVector = FALSE)\n",
    "paths <- request$paths\n",
    "payload <- request$payload\n",
    "status_path <- paths$status_path\n",
    "log_path <- paths$log_path\n",
    "result_path <- paths$result_path\n",
    "\n",
    "log_line <- function(txt) {\n",
    "  txt <- paste0(timestamp_ms(), ' - ', as.character(txt))\n",
    "  cat(txt, '\\n', file = log_path, append = TRUE)\n",
    "  flush.console()\n",
    "  invisible(txt)\n",
    "}\n",
    "\n",
    "set_status <- function(state, message, progress = NA_real_) {\n",
    "  lstf_worker_write_json(list(\n",
    "    job_id = request$job_id,\n",
    "    type = request$type,\n",
    "    state = state,\n",
    "    message = as.character(message),\n",
    "    progress = progress,\n",
    "    updated = timestamp_ms()\n",
    "  ), status_path)\n",
    "}\n",
    "\n",
    "status_fun <- function(txt) {\n",
    "  log_line(txt)\n",
    "  set_status('running', txt, NA_real_)\n",
    "}\n",
    "\n",
    "set_status('running', 'Worker started.', 0)\n",
    "log_line(paste('Worker started:', request$job_id))\n",
    "\n",
    "tryCatch({\n",
    "  mode_now <- payload$selection_mode\n",
    "  if (is.null(mode_now) || !nzchar(mode_now)) mode_now <- 'latest'\n",
    "  position_now <- payload$position\n",
    "  if (is.null(position_now) || !nzchar(position_now)) position_now <- 'EAST'\n",
    "  download_dir_now <- payload$download_dir\n",
    "\n",
    "  if (identical(mode_now, 'latest')) {\n",
    "    status_fun('Listing latest available file in external worker. No download will be performed.')\n",
    "    candidates <- lstf_find_latest_candidate_for_position(\n",
    "      position = position_now,\n",
    "      download_dir = download_dir_now,\n",
    "      hours_back = payload$hours_back,\n",
    "      status_fun = status_fun\n",
    "    )\n",
    "    result <- list(candidates = candidates, downloaded = FALSE, mode = mode_now)\n",
    "  } else {\n",
    "    date_mode_now <- if (identical(mode_now, 'range')) 'range' else 'single'\n",
    "    status_fun(paste('Listing candidates in external worker. Mode:', date_mode_now))\n",
    "    result <- lstf_list_candidates_online_local(\n",
    "      download_dir = download_dir_now,\n",
    "      position = position_now,\n",
    "      date_mode = date_mode_now,\n",
    "      single_date_utc = payload$single_date_utc,\n",
    "      date_range_utc = unlist(payload$date_range_utc),\n",
    "      hour_utc = payload$hour_utc,\n",
    "      status_fun = status_fun\n",
    "    )\n",
    "  }\n",
    "\n",
    "  saveRDS(result, result_path)\n",
    "  n <- if (is.list(result) && is.data.frame(result$candidates)) nrow(result$candidates) else if (is.data.frame(result)) nrow(result) else 0L\n",
    "  log_line(paste('Worker finished. Candidates:', n))\n",
    "  set_status('done', paste('File listing complete. Candidates:', n), 100)\n",
    "}, error = function(e) {\n",
    "  msg <- paste('ERROR:', conditionMessage(e))\n",
    "  log_line(msg)\n",
    "  set_status('error', msg, 100)\n",
    "  quit(save = 'no', status = 1)\n",
    "})\n"
  )

  dir.create(dirname(script_path), recursive = TRUE, showWarnings = FALSE)
  writeLines(script, script_path, useBytes = TRUE)
  invisible(script_path)
}

lstf_start_list_files_job <- function(
    jobs_root,
    payload
) {
  if (!requireNamespace("processx", quietly = TRUE)) {
    stop("The processx package is required for external worker jobs.")
  }

  dir.create(jobs_root, recursive = TRUE, showWarnings = FALSE)

  job_id <- lstf_safe_job_id(paste0("list_files_", lstf_job_timestamp_id()))
  job_dir <- file.path(jobs_root, job_id)
  dir.create(job_dir, recursive = TRUE, showWarnings = FALSE)

  request_path <- file.path(job_dir, "request.json")
  status_path <- file.path(job_dir, "status.json")
  log_path <- file.path(job_dir, "log.txt")
  result_path <- file.path(job_dir, "result.rds")
  stdout_path <- file.path(job_dir, "stdout.txt")
  stderr_path <- file.path(job_dir, "stderr.txt")
  script_path <- file.path(job_dir, "worker_list_files.R")

  request <- list(
    job_id = job_id,
    type = "list_files",
    payload = payload,
    paths = list(
      request_path = normalizePath(request_path, winslash = "/", mustWork = FALSE),
      status_path = normalizePath(status_path, winslash = "/", mustWork = FALSE),
      log_path = normalizePath(log_path, winslash = "/", mustWork = FALSE),
      result_path = normalizePath(result_path, winslash = "/", mustWork = FALSE)
    ),
    created = format(Sys.time(), "%Y-%m-%d %H:%M:%OS3")
  )

  lstf_job_write_json(
    list(
      job_id = job_id,
      type = "list_files",
      state = "queued",
      message = "Queued list-files worker.",
      progress = 0,
      updated = format(Sys.time(), "%Y-%m-%d %H:%M:%OS3")
    ),
    status_path
  )

  lstf_job_write_json(request, request_path)
  lstf_write_list_files_worker_script(script_path)

  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")

  proc <- processx::process$new(
    command = rscript,
    args = c("--vanilla", normalizePath(script_path, winslash = "/", mustWork = TRUE), normalizePath(request_path, winslash = "/", mustWork = TRUE)),
    stdout = stdout_path,
    stderr = stderr_path,
    cleanup = FALSE,
    supervise = TRUE
  )

  list(
    job_id = job_id,
    job_dir = normalizePath(job_dir, winslash = "/", mustWork = TRUE),
    request_path = request_path,
    status_path = status_path,
    log_path = log_path,
    result_path = result_path,
    stdout_path = stdout_path,
    stderr_path = stderr_path,
    process = proc
  )
}




lstf_write_process_full_worker_script <- function(script_path) {
  worker_functions <- c(
    "default_status_fun",
    "lstf_norm_path",
    "lstf_guess_python_runtime",
    "lstf_find_parent_named",
    "lstf_data_proc_from_data_raw",
    "lstf_data_proc_from_nc",
    "lstf_make_instance_key",
    "lstf_set_data_proc_resource_path",
    "lstf_write_pipeline_bridge",
    "lstf_run_python_pipeline",
    "lstf_get_output_path",
    "lstf_first_existing_output",
    "lstf_outputs_df_from_manifest",
    "lstf_outputs_df_all_from_manifest",
    "lstf_read_python_table_json",
    "lstf_png_dimensions",
    "get_online_file_size",
    "download_s3_object",
    "lstf_process_existing_nc"
  )

  fn_src <- paste(vapply(worker_functions, lstf_deparse_for_worker, character(1)), collapse = "\n\n")

  script <- paste0(
    "options(warn = 1)\n",
    "suppressPackageStartupMessages({\n",
    "  library(jsonlite)\n",
    "  library(lubridate)\n",
    "  library(httr)\n",
    "  library(xml2)\n",
    "  library(stringr)\n",
    "  library(processx)\n",
    "  library(png)\n",
    "})\n\n",
    "BUCKET <- \"", BUCKET, "\"\n",
    "PRODUCT <- \"", PRODUCT, "\"\n",
    "NC_DIR <- tempdir()\n",
    "DATA_PROC_RESOURCE_PATH <- \"", DATA_PROC_RESOURCE_PATH, "\"\n",
    "LSTF_LATEST_LOOKBACK_HOURS <- ", as.integer(LSTF_LATEST_LOOKBACK_HOURS), "L\n\n",
    "timestamp_ms <- function() format(Sys.time(), \"%Y-%m-%d %H:%M:%OS3\")\n\n",
    "lstf_worker_write_json <- function(x, path) {\n",
    "  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)\n",
    "  tmp <- paste0(path, '.tmp_', Sys.getpid(), '_', sample.int(999999, 1))\n",
    "  jsonlite::write_json(x, tmp, auto_unbox = TRUE, pretty = TRUE, null = 'null')\n",
    "  file.rename(tmp, path)\n",
    "  invisible(path)\n",
    "}\n\n",
    fn_src,
    "\n\n",
    "# In the worker there is no Shiny web session. Outputs are written to disk only.\n",
    "lstf_set_data_proc_resource_path <- function(data_proc_dir, resource_path = DATA_PROC_RESOURCE_PATH) {\n",
    "  invisible(lstf_make_instance_key(resource_path, fallback = DATA_PROC_RESOURCE_PATH))\n",
    "}\n\n",
    "args <- commandArgs(trailingOnly = TRUE)\n",
    "if (length(args) < 1) stop('Missing request path.')\n",
    "request_path <- normalizePath(args[[1]], winslash = '/', mustWork = TRUE)\n",
    "request <- jsonlite::read_json(request_path, simplifyVector = FALSE)\n",
    "paths <- request$paths\n",
    "payload <- request$payload\n",
    "status_path <- paths$status_path\n",
    "log_path <- paths$log_path\n",
    "result_path <- paths$result_path\n",
    "candidates_path <- paths$candidates_path\n",
    "\n",
    "log_line <- function(txt) {\n",
    "  txt <- paste0(timestamp_ms(), ' - ', as.character(txt))\n",
    "  cat(txt, '\\n', file = log_path, append = TRUE)\n",
    "  flush.console()\n",
    "  invisible(txt)\n",
    "}\n",
    "\n",
    "set_status <- function(state, message, progress = NA_real_) {\n",
    "  lstf_worker_write_json(list(\n",
    "    job_id = request$job_id,\n",
    "    type = request$type,\n",
    "    state = state,\n",
    "    message = as.character(message),\n",
    "    progress = progress,\n",
    "    updated = timestamp_ms()\n",
    "  ), status_path)\n",
    "}\n",
    "\n",
    "status_fun <- function(txt) {\n",
    "  log_line(txt)\n",
    "  set_status('running', txt, NA_real_)\n",
    "}\n",
    "\n",
    "download_candidate_worker <- function(candidates, idx, download_dir) {\n",
    "  idx <- as.integer(idx[[1]])\n",
    "  selected_file <- candidates$path[[idx]]\n",
    "  if (!is.null(selected_file) && !is.na(selected_file) && nzchar(selected_file) && file.exists(selected_file)) {\n",
    "    selected_file <- normalizePath(selected_file, winslash = '/', mustWork = TRUE)\n",
    "    candidates$path[[idx]] <- selected_file\n",
    "    candidates$size_mb[[idx]] <- round(file.info(selected_file)$size / 1024^2, 3)\n",
    "    return(list(path = selected_file, candidates = candidates))\n",
    "  }\n",
    "  key_now <- if ('key' %in% names(candidates)) candidates$key[[idx]] else NA_character_\n",
    "  bucket_now <- if ('bucket' %in% names(candidates)) candidates$bucket[[idx]] else NA_character_\n",
    "  if (is.na(key_now) || !nzchar(key_now) || is.na(bucket_now) || !nzchar(bucket_now)) {\n",
    "    stop(paste0('Candidate ', idx, ' is not local and has no online key/bucket available.'))\n",
    "  }\n",
    "  status_fun(paste0('Downloading candidate ', idx, ': ', basename(selected_file)))\n",
    "  downloaded_path <- download_s3_object(\n",
    "    bucket = bucket_now,\n",
    "    key = key_now,\n",
    "    dest_dir = download_dir,\n",
    "    status_fun = status_fun\n",
    "  )\n",
    "  if (is.na(downloaded_path) || !file.exists(downloaded_path)) {\n",
    "    stop(paste0('Candidate ', idx, ' could not be downloaded.'))\n",
    "  }\n",
    "  downloaded_path <- normalizePath(downloaded_path, winslash = '/', mustWork = TRUE)\n",
    "  candidates$path[[idx]] <- downloaded_path\n",
    "  candidates$size_mb[[idx]] <- round(file.info(downloaded_path)$size / 1024^2, 3)\n",
    "  list(path = downloaded_path, candidates = candidates)\n",
    "}\n",
    "\n",
    "set_status('running', 'Download/process worker started.', 0)\n",
    "log_line(paste('Download/process worker started:', request$job_id))\n",
    "\n",
    "tryCatch({\n",
    "  candidates <- readRDS(candidates_path)\n",
    "  if (!is.data.frame(candidates) || nrow(candidates) == 0) stop('Candidate table is empty.')\n",
    "  download_dir <- payload$download_dir\n",
    "  data_proc_resource_path <- payload$data_proc_resource_path\n",
    "  total <- nrow(candidates)\n",
    "  processed_ok <- 0L\n",
    "  processed_fail <- 0L\n",
    "  processed_paths <- character()\n",
    "  processed_infos <- list()\n",
    "  last_info <- NULL\n",
    "  errors <- character()\n",
    "\n",
    "  for (idx in seq_len(total)) {\n",
    "    progress <- round(((idx - 1) / total) * 100, 1)\n",
    "    set_status('running', paste0('Processing candidate ', idx, ' / ', total), progress)\n",
    "    log_line(paste0('[', idx, '/', total, '] Download/process candidate: ', candidates$file[[idx]]))\n",
    "    ok <- FALSE\n",
    "    tryCatch({\n",
    "      dl <- download_candidate_worker(candidates, idx, download_dir)\n",
    "      candidates <- dl$candidates\n",
    "      nc_file <- dl$path\n",
    "      source_label <- if ('file' %in% names(candidates)) candidates$file[[idx]] else basename(nc_file)\n",
    "      status_fun('Processing selected NetCDF file with Python pipeline.')\n",
    "      info <- lstf_process_existing_nc(\n",
    "        nc_file = nc_file,\n",
    "        source_label = source_label,\n",
    "        status_fun = status_fun,\n",
    "        data_proc_resource_path = data_proc_resource_path\n",
    "      )\n",
    "      info_path_norm <- normalizePath(info$path, winslash = '/', mustWork = FALSE)\n",
    "      processed_paths <- unique(c(processed_paths, info_path_norm))\n",
    "      processed_infos[[info_path_norm]] <- info\n",
    "      last_info <- info\n",
    "      processed_ok <- processed_ok + 1L\n",
    "      ok <- TRUE\n",
    "      log_line(paste0('[', idx, '/', total, '] Finished successfully.'))\n",
    "    }, error = function(e) {\n",
    "      processed_fail <<- processed_fail + 1L\n",
    "      errors <<- c(errors, paste0('Candidate ', idx, ': ', conditionMessage(e)))\n",
    "      log_line(paste0('[', idx, '/', total, '] Failed: ', conditionMessage(e)))\n",
    "    })\n",
    "  }\n",
    "\n",
    "  result <- list(\n",
    "    candidates = candidates,\n",
    "    processed_paths = processed_paths,\n",
    "    processed_infos = processed_infos,\n",
    "    last_info = last_info,\n",
    "    processed_ok = processed_ok,\n",
    "    processed_fail = processed_fail,\n",
    "    errors = errors\n",
    "  )\n",
    "  saveRDS(result, result_path)\n",
    "  log_line(paste0('Full listed set finished. Success: ', processed_ok, '; failed/skipped: ', processed_fail, '.'))\n",
    "  set_status('done', paste0('Download/process complete. Success: ', processed_ok, '; failed/skipped: ', processed_fail), 100)\n",
    "}, error = function(e) {\n",
    "  msg <- paste('ERROR:', conditionMessage(e))\n",
    "  log_line(msg)\n",
    "  set_status('error', msg, 100)\n",
    "  quit(save = 'no', status = 1)\n",
    "})\n"
  )

  dir.create(dirname(script_path), recursive = TRUE, showWarnings = FALSE)
  writeLines(script, script_path, useBytes = TRUE)
  invisible(script_path)
}

lstf_start_process_full_job <- function(
    jobs_root,
    candidates,
    payload
) {
  if (!requireNamespace("processx", quietly = TRUE)) {
    stop("The processx package is required for external worker jobs.")
  }

  if (is.null(candidates) || !is.data.frame(candidates) || nrow(candidates) == 0) {
    stop("No candidate table was provided to the process worker.")
  }

  dir.create(jobs_root, recursive = TRUE, showWarnings = FALSE)

  job_id <- lstf_safe_job_id(paste0("process_full_", lstf_job_timestamp_id()))
  job_dir <- file.path(jobs_root, job_id)
  dir.create(job_dir, recursive = TRUE, showWarnings = FALSE)

  request_path <- file.path(job_dir, "request.json")
  candidates_path <- file.path(job_dir, "candidates.rds")
  status_path <- file.path(job_dir, "status.json")
  log_path <- file.path(job_dir, "log.txt")
  result_path <- file.path(job_dir, "result.rds")
  stdout_path <- file.path(job_dir, "stdout.txt")
  stderr_path <- file.path(job_dir, "stderr.txt")
  script_path <- file.path(job_dir, "worker_process_full.R")

  saveRDS(candidates, candidates_path)

  request <- list(
    job_id = job_id,
    type = "process_full",
    payload = payload,
    paths = list(
      request_path = normalizePath(request_path, winslash = "/", mustWork = FALSE),
      candidates_path = normalizePath(candidates_path, winslash = "/", mustWork = FALSE),
      status_path = normalizePath(status_path, winslash = "/", mustWork = FALSE),
      log_path = normalizePath(log_path, winslash = "/", mustWork = FALSE),
      result_path = normalizePath(result_path, winslash = "/", mustWork = FALSE)
    ),
    created = format(Sys.time(), "%Y-%m-%d %H:%M:%OS3")
  )

  lstf_job_write_json(
    list(
      job_id = job_id,
      type = "process_full",
      state = "queued",
      message = "Queued download/process worker.",
      progress = 0,
      updated = format(Sys.time(), "%Y-%m-%d %H:%M:%OS3")
    ),
    status_path
  )

  lstf_job_write_json(request, request_path)
  lstf_write_process_full_worker_script(script_path)

  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")

  proc <- processx::process$new(
    command = rscript,
    args = c("--vanilla", normalizePath(script_path, winslash = "/", mustWork = TRUE), normalizePath(request_path, winslash = "/", mustWork = TRUE)),
    stdout = stdout_path,
    stderr = stderr_path,
    cleanup = FALSE,
    supervise = TRUE
  )

  list(
    job_id = job_id,
    job_dir = normalizePath(job_dir, winslash = "/", mustWork = TRUE),
    request_path = request_path,
    candidates_path = candidates_path,
    status_path = status_path,
    log_path = log_path,
    result_path = result_path,
    stdout_path = stdout_path,
    stderr_path = stderr_path,
    process = proc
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

lstf_candidate_row_from_expected <- function(
    path,
    position = "EAST",
    bucket = NA_character_,
    satellite = NA_character_,
    key = NA_character_,
    start_time_utc = NA
) {
  if (is.null(path) || length(path) == 0 || is.na(path[[1]]) || !nzchar(path[[1]])) {
    return(data.frame())
  }

  path <- normalizePath(path[[1]], winslash = "/", mustWork = FALSE)
  file_name <- basename(path)
  exists_local <- file.exists(path)
  size_mb <- if (exists_local) round(file.info(path)$size / 1024^2, 3) else NA_real_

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
    paste0(format(start_time_utc[[1]], "%Y-%m-%d %H:%M UTC", tz = "UTC"), " | ", ifelse(is.na(size_mb), "not local", paste0(size_mb, " MB")))
  } else {
    paste0(file_name, " | ", ifelse(is.na(size_mb), "not local", paste0(size_mb, " MB")))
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



# ============================================================
# 7) ESTADÍSTICAS
# ============================================================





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

mod_goes_lstf_06_python_ui <- function(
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
          position: relative;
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

        #", ns("goes_lstf_app"), " .lstf-series-capture-guard {
          display: none;
          position: absolute;
          inset: 0;
          z-index: 50000;
          background: rgba(0, 0, 0, 0.18);
          backdrop-filter: blur(1px);
          -webkit-backdrop-filter: blur(1px);
          pointer-events: auto;
          align-items: center;
          justify-content: center;
          padding: 18px;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-series-capture-guard.open {
          display: flex;
        }

        #", ns("goes_lstf_app"), " .lstf-series-capture-box {
          width: min(560px, calc(100vw - 42px));
          border-radius: 16px;
          border: 1px solid rgba(0, 229, 255, 0.72);
          background: rgba(2, 24, 30, 0.68);
          color: #efffff;
          box-shadow: 0 22px 60px rgba(0,0,0,0.58);
          padding: 18px 20px;
          text-align: center;
        }

        #", ns("goes_lstf_app"), " .lstf-series-capture-title {
          font-weight: 900;
          font-size: 16px;
          letter-spacing: 0.04em;
          text-transform: uppercase;
          margin-bottom: 8px;
        }

        #", ns("goes_lstf_app"), " .lstf-series-capture-message {
          font-size: 13px;
          line-height: 1.35;
          min-height: 36px;
          margin-bottom: 10px;
          color: rgba(235,255,255,0.92);
        }

        #", ns("goes_lstf_app"), " .lstf-series-capture-progress {
          font-size: 12px;
          font-weight: 800;
          color: #bdfaff;
          margin-bottom: 8px;
        }

        #", ns("goes_lstf_app"), " .lstf-series-capture-countdown {
          min-height: 66px;
          font-size: 46px;
          line-height: 1;
          font-weight: 900;
          color: #ffffff;
          text-shadow: 0 0 18px rgba(0,229,255,0.75);
          margin: 8px 0 10px 0;
        }

        #", ns("goes_lstf_app"), " .lstf-series-capture-submessage {
          font-size: 11px;
          color: rgba(235,255,255,0.70);
          line-height: 1.35;
          margin-bottom: 12px;
        }

        #", ns("goes_lstf_app"), " .lstf-series-capture-close {
          display: none;
          margin-top: 6px;
          border: 1px solid rgba(255,255,255,0.32);
          border-radius: 999px;
          background: rgba(0, 188, 212, 0.32);
          color: #ffffff;
          padding: 8px 16px;
          font-weight: 900;
          cursor: pointer;
        }

        #", ns("goes_lstf_app"), " .lstf-series-capture-close.visible {
          display: inline-block;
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

        #", ns("goes_lstf_app"), " #", ns("scene_header_info_ui"), " {
          position: absolute !important;
          left: 8px !important;
          right: 8px !important;
          top: 8px !important;
          width: auto !important;
          height: 58px !important;
          min-height: 58px !important;
          max-height: 58px !important;
          z-index: 12000;
          pointer-events: auto;
          overflow: hidden !important;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " #", ns("scene_footer_logos_ui"), " {
          position: absolute !important;
          left: 8px !important;
          right: 8px !important;
          bottom: 8px !important;
          width: auto !important;
          height: 66px !important;
          min-height: 66px !important;
          max-height: 66px !important;
          z-index: 12000;
          pointer-events: none;
          overflow: hidden !important;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-card,
        #", ns("goes_lstf_app"), " .lstf-scene-footer-card {
          position: relative !important;
          left: auto !important;
          right: auto !important;
          top: auto !important;
          bottom: auto !important;
          width: 100% !important;
          z-index: 12000;
          border-radius: 12px;
          border: 1px solid rgba(0, 225, 255, 0.55);
          background: rgba(2, 20, 26, 0.78);
          color: #efffff;
          box-shadow: 0 10px 26px rgba(0,0,0,0.46);
          box-sizing: border-box;
          pointer-events: none;
          overflow: hidden !important;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-card {
          pointer-events: auto;
          height: 58px !important;
          min-height: 58px !important;
          max-height: 58px !important;
          padding: 7px 12px;
          display: grid;
          grid-template-columns: minmax(350px, 2.55fr) minmax(138px, 0.70fr) minmax(64px, 0.28fr) minmax(64px, 0.28fr) minmax(78px, 0.32fr) 190px;
          gap: 8px;
          align-items: center;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-file-band {
          min-width: 0;
          display: grid;
          grid-template-rows: auto auto;
          gap: 2px;
          align-items: center;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-file-label {
          color: rgba(155, 244, 255, 0.86);
          font-size: 9px;
          font-weight: 950;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          line-height: 1.1;
          white-space: nowrap;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-file-value {
          color: #ffffff;
          font-family: Consolas, 'Courier New', monospace;
          font-size: 11px;
          font-weight: 950;
          line-height: 1.15;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
          min-width: 0;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-field-file {
          min-width: 0;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-field-file .lstf-scene-header-value {
          display: block;
          width: 100%;
          max-width: 100%;
          font-family: Consolas, 'Courier New', monospace;
          font-size: 11px;
          letter-spacing: -0.02em;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-nav {
          display: grid;
          grid-template-columns: 1fr 34px 34px 1fr;
          gap: 5px;
          align-items: center;
          justify-content: end;
          min-width: 0;
          pointer-events: auto;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-nav-btn {
          width: 100%;
          height: 32px;
          border-radius: 9px;
          border: 1px solid rgba(0, 225, 255, 0.62);
          background: rgba(0, 188, 212, 0.22);
          color: #efffff;
          font-size: 10px;
          font-weight: 950;
          cursor: pointer;
          padding: 2px 6px;
          white-space: nowrap;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-nav-btn:hover {
          background: rgba(0, 188, 212, 0.42);
          border-color: rgba(255,255,255,0.70);
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-field {
          min-width: 0;
          display: grid;
          gap: 2px;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-label {
          color: rgba(155, 244, 255, 0.78);
          font-size: 9px;
          font-weight: 900;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          line-height: 1.1;
          white-space: nowrap;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-value {
          color: #ffffff;
          font-size: 12px;
          font-weight: 850;
          line-height: 1.15;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
          min-width: 0;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-header-value.main {
          font-size: 13px;
          font-weight: 950;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-footer-card {
          height: 66px !important;
          min-height: 66px !important;
          max-height: 66px !important;
          padding: 8px 12px;
          display: flex;
          align-items: center;
          justify-content: center;
          gap: 18px;
          overflow: hidden !important;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-footer-logo {
          max-height: 46px;
          max-width: 150px;
          object-fit: contain;
          filter: drop-shadow(0 2px 5px rgba(0,0,0,0.55));
          background: rgba(255,255,255,0.04);
          border-radius: 8px;
          padding: 3px;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-scene-footer-empty {
          color: rgba(239,255,255,0.64);
          font-size: 12px;
          font-weight: 800;
        }

        #", ns("goes_lstf_app"), " .lstf-free-workspace-host .lstf-free-workspace-root {
          position: absolute;
          left: 6px;
          right: 6px;
          top: 74px;
          bottom: 82px;
          width: auto;
          height: auto;
          z-index: 1;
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

        #", ns("goes_lstf_app"), " .lstf-cell-card-header {
          position: absolute;
          /* Keep the in-instance control card away from Leaflet controls/title elements. */
          top: 7px;
          left: 57px;
          right: 7px;
          z-index: 780;
          display: grid;
          grid-template-columns: minmax(32px, 44px) minmax(78px, 112px) minmax(96px, 132px) minmax(112px, 1fr);
          align-items: center;
          gap: 5px;
          max-width: calc(100% - 14px);
          padding: 5px 6px;
          border-radius: 10px;
          color: #e9feff;
          background: rgba(0, 29, 36, 0.86);
          border: 1px solid rgba(0, 188, 212, 0.58);
          font-size: 10px;
          font-weight: 800;
          overflow: hidden;
          pointer-events: auto;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-card-header.lstf-cell-card-header-info {
          grid-template-columns: minmax(32px, 44px) minmax(78px, 112px) minmax(130px, 1fr);
        }

        #", ns("goes_lstf_app"), " .lstf-cell-card-header.lstf-cell-card-header-empty {
          grid-template-columns: minmax(32px, 44px) minmax(78px, 112px) minmax(0, 1fr);
        }

        #", ns("goes_lstf_app"), " .lstf-cell-card-header.lstf-cell-card-header-map {
          grid-template-columns: minmax(32px, 44px) minmax(78px, 106px) minmax(92px, 125px) minmax(118px, 1fr) minmax(104px, 132px) minmax(66px, 82px);
          align-items: start;
          overflow: visible;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-map-lstf .form-group,
        #", ns("goes_lstf_app"), " .lstf-cell-map-countries .form-group,
        #", ns("goes_lstf_app"), " .lstf-cell-map-layers .form-group {
          margin: 0 !important;
          padding: 0 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-card-header .lstf-cell-map-lstf label,
        #", ns("goes_lstf_app"), " .lstf-cell-card-header .lstf-cell-map-countries label,
        #", ns("goes_lstf_app"), " .lstf-cell-card-header .lstf-cell-map-layers .checkbox label {
          display: inline-flex !important;
          align-items: center !important;
          gap: 3px !important;
          color: #e9feff !important;
          font-size: 9px !important;
          line-height: 12px !important;
          margin: 0 !important;
          padding: 0 !important;
          white-space: nowrap !important;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-map-lstf input[type='checkbox'],
        #", ns("goes_lstf_app"), " .lstf-cell-map-countries input[type='checkbox'],
        #", ns("goes_lstf_app"), " .lstf-cell-map-layers input[type='checkbox'] {
          margin: 0 2px 0 0 !important;
          width: 12px !important;
          height: 12px !important;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-map-layers .control-label {
          display: none !important;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-map-layers .checkbox {
          display: block !important;
          margin: 3px 0 0 0 !important;
          padding: 0 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-map-more-wrap,
        #", ns("goes_lstf_app"), " .lstf-global-map-more-wrap {
          position: relative;
          min-width: 0;
          z-index: 2147483200;
        }

        #", ns("goes_lstf_app"), " .lstf-map-more-btn,
        #", ns("goes_lstf_app"), " .lstf-global-map-more-btn {
          width: 100%;
          height: 23px;
          min-height: 23px;
          padding: 2px 7px;
          border-radius: 6px;
          border: 1px solid rgba(0,188,212,0.58);
          background: rgba(0,188,212,0.22);
          color: #efffff;
          font-size: 10px;
          font-weight: 900;
          cursor: pointer;
          white-space: nowrap;
        }

        #", ns("goes_lstf_app"), " .lstf-map-more-btn:hover,
        #", ns("goes_lstf_app"), " .lstf-global-map-more-btn:hover {
          background: rgba(0,188,212,0.40);
          border-color: rgba(255,255,255,0.55);
        }

        #", ns("goes_lstf_app"), " .lstf-map-more-popover,
        #", ns("goes_lstf_app"), " .lstf-global-map-more-popover {
          display: none;
          position: absolute;
          top: calc(100% + 6px);
          right: 0;
          width: 220px;
          z-index: 2500;
          padding: 8px;
          border-radius: 10px;
          border: 1px solid rgba(0,225,255,0.72);
          background: rgba(3, 15, 19, 0.98);
          box-shadow: 0 14px 34px rgba(0,0,0,0.62);
          color: #efffff;
          pointer-events: auto;
        }

        #", ns("goes_lstf_app"), " .lstf-global-map-more-popover {
          position: fixed !important;
          top: 52px;
          left: 12px;
          right: auto !important;
          width: min(340px, calc(100vw - 24px));
          max-height: calc(100vh - 66px);
          overflow-y: auto;
          z-index: 2147483200 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-map-more-popover.open,
        #", ns("goes_lstf_app"), " .lstf-global-map-more-popover.open {
          display: block;
        }

        #", ns("goes_lstf_app"), " .lstf-map-more-popover label,
        #", ns("goes_lstf_app"), " .lstf-global-map-more-popover label {
          display: inline-flex !important;
          color: #efffff !important;
          font-size: 10px !important;
          font-weight: 700 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-map-more-popover .form-group,
        #", ns("goes_lstf_app"), " .lstf-global-map-more-popover .form-group,
        #", ns("goes_lstf_app"), " .lstf-global-map-more-popover .checkbox {
          margin-bottom: 6px !important;
        }

        #", ns("goes_lstf_app"), " .lstf-map-more-title,
        #", ns("goes_lstf_app"), " .lstf-global-map-more-title {
          color: #7eefff;
          font-size: 10px;
          font-weight: 900;
          text-transform: uppercase;
          letter-spacing: 0.05em;
          margin-bottom: 5px;
          padding-bottom: 4px;
          border-bottom: 1px solid rgba(0,188,212,0.24);
        }

        #", ns("goes_lstf_app"), " .lstf-map-card .leaflet-top.leaflet-left {
          top: 8px !important;
          left: 8px !important;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-card-header.lstf-cell-card-header-map {
          /* Extra breathing room for map instances; controls stay readable over Leaflet. */
          margin-top: 0;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-slot-label {
          color: #8fefff;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
          text-align: center;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-card-header .form-group {
          margin: 0 !important;
          padding: 0 !important;
          min-width: 0 !important;
          width: 100% !important;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-card-header label {
          display: none !important;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-card-header select {
          width: 100% !important;
          max-width: 100% !important;
          height: 23px !important;
          min-height: 23px !important;
          padding: 2px 22px 2px 5px !important;
          border-radius: 6px !important;
          border: 1px solid rgba(0,188,212,0.45) !important;
          background: rgba(255,255,255,0.97) !important;
          color: #111 !important;
          font-size: 10px !important;
          line-height: 17px !important;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-card-body {
          position: absolute;
          /* Must start below the shifted in-instance control card. */
          inset: 68px 8px 8px 8px;
          min-width: 0;
          min-height: 0;
          overflow: hidden;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-cell-card-body > .shiny-html-output {
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          overflow: hidden !important;
        }

        #", ns("goes_lstf_app"), " .lstf-empty-message {
          position: absolute;
          inset: 68px 8px 8px 8px;
          display: flex;
          align-items: center;
          justify-content: center;
          text-align: center;
          color: rgba(233,254,255,0.45);
          font-weight: 800;
          pointer-events: none;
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

        #", ns("goes_lstf_app"), " .lstf-free-workspace-host {
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          max-width: 100% !important;
          max-height: 100% !important;
          display: block !important;
          position: relative !important;
          padding: 0 !important;
          overflow: hidden !important;
          background:
            linear-gradient(rgba(0, 188, 212, 0.10) 1px, transparent 1px),
            linear-gradient(90deg, rgba(0, 188, 212, 0.10) 1px, transparent 1px),
            #050505;
          background-size: 32px 32px;
          box-sizing: border-box !important;
        }

        #", ns("goes_lstf_app"), " .lstf-free-workspace-root {
          position: relative;
          width: 100%;
          height: 100%;
          min-width: 0;
          min-height: 0;
          overflow: hidden;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-free-window {
          position: absolute;
          min-width: 240px;
          min-height: 170px;
          border: 1px solid rgba(0, 225, 255, 0.75);
          border-radius: 10px;
          background: rgba(3, 12, 16, 0.97);
          color: #efffff;
          box-shadow: 0 10px 28px rgba(0,0,0,0.55);
          overflow: hidden;
          box-sizing: border-box;
          z-index: 5;
          resize: both;
        }

        #", ns("goes_lstf_app"), " .lstf-free-window.active {
          border-color: #ffffff;
          box-shadow: 0 0 0 2px rgba(0,225,255,0.32), 0 14px 32px rgba(0,0,0,0.68);
          z-index: 800;
        }

        #", ns("goes_lstf_app"), " .lstf-free-window.lstf-window-maximized {
          left: 8px !important;
          top: 8px !important;
          width: calc(100% - 16px) !important;
          height: calc(100% - 16px) !important;
          z-index: 300 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-free-window.lstf-window-maximized.active {
          z-index: 1200 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-free-window-titlebar {
          position: relative;
          z-index: 10060;
          height: 30px;
          display: flex;
          align-items: center;
          justify-content: space-between;
          gap: 8px;
          padding: 4px 7px;
          color: #e9feff;
          background: linear-gradient(90deg, rgba(0,188,212,0.42), rgba(0,38,48,0.92));
          border-bottom: 1px solid rgba(0, 188, 212, 0.45);
          cursor: move;
          user-select: none;
          touch-action: none;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-free-window-title {
          font-size: 11px;
          font-weight: 900;
          letter-spacing: 0.03em;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }

        #", ns("goes_lstf_app"), " .lstf-free-window-actions {
          display: flex;
          align-items: center;
          gap: 4px;
          flex: 0 0 auto;
        }

        #", ns("goes_lstf_app"), " .lstf-free-window-btn {
          width: 22px;
          height: 20px;
          padding: 0;
          border-radius: 5px;
          border: 1px solid rgba(255,255,255,0.22);
          background: rgba(0,0,0,0.30);
          color: #ffffff;
          font-size: 12px;
          line-height: 18px;
          font-weight: 900;
          cursor: pointer;
        }

        #", ns("goes_lstf_app"), " .lstf-free-window-btn:hover {
          background: rgba(0,188,212,0.45);
          border-color: rgba(255,255,255,0.55);
        }

        #", ns("goes_lstf_app"), " .lstf-free-window-body {
          position: absolute;
          left: 0;
          right: 0;
          top: 30px;
          bottom: 0;
          min-width: 0;
          min-height: 0;
          overflow: hidden;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-free-window-body > .shiny-html-output {
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          overflow: hidden !important;
          display: block !important;
        }

        #", ns("goes_lstf_app"), " .lstf-free-window-resize {
          position: absolute;
          right: 0;
          bottom: 0;
          width: 34px;
          height: 34px;
          cursor: nwse-resize;
          z-index: 10050;
          pointer-events: auto;
          touch-action: none;
          background:
            linear-gradient(135deg, transparent 0%, transparent 50%, rgba(0,225,255,0.95) 51%, rgba(0,225,255,0.95) 58%, transparent 59%),
            linear-gradient(135deg, transparent 0%, transparent 66%, rgba(255,255,255,0.75) 67%, rgba(255,255,255,0.75) 72%, transparent 73%);
          border-bottom-right-radius: 9px;
        }

        #", ns("goes_lstf_app"), " .lstf-free-window-resize::after {
          content: '↘';
          position: absolute;
          right: 4px;
          bottom: 2px;
          color: rgba(255,255,255,0.95);
          font-size: 13px;
          font-weight: 900;
          line-height: 1;
          pointer-events: none;
        }



        #", ns("goes_lstf_app"), " .lstf-logo-card {
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          display: flex !important;
          flex-direction: column !important;
          overflow: hidden !important;
          background: rgba(3, 12, 16, 0.96);
        }

        #", ns("goes_lstf_app"), " .lstf-logo-menu {
          flex: 0 0 auto;
          display: grid;
          grid-template-columns: repeat(auto-fit, minmax(145px, 1fr));
          gap: 4px 8px;
          padding: 6px 8px;
          border-bottom: 1px solid rgba(0, 188, 212, 0.35);
          background: rgba(0, 188, 212, 0.08);
          max-height: 88px;
          overflow-y: auto;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-logo-menu .form-group {
          margin-bottom: 0 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-logo-menu label {
          font-size: 10px !important;
          line-height: 1.1 !important;
          color: #eaffff !important;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }

        #", ns("goes_lstf_app"), " .lstf-logo-canvas {
          position: relative;
          flex: 1 1 auto;
          min-width: 0;
          min-height: 0;
          overflow: hidden;
          background:
            radial-gradient(circle at 20% 20%, rgba(0,188,212,0.08), transparent 32%),
            rgba(0,0,0,0.18);
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-logo-object {
          position: absolute;
          min-width: 32px;
          min-height: 24px;
          border: 1px dashed rgba(0, 225, 255, 0.55);
          border-radius: 8px;
          background: rgba(255,255,255,0.02);
          box-sizing: border-box;
          cursor: move;
          user-select: none;
          touch-action: none;
          overflow: hidden;
          display: flex;
          align-items: center;
          justify-content: center;
          padding: 4px;
        }

        #", ns("goes_lstf_app"), " .lstf-logo-object.active {
          border-color: #ffffff;
          box-shadow: 0 0 0 2px rgba(0,225,255,0.25);
        }

        #", ns("goes_lstf_app"), " .lstf-logo-object img {
          width: 100%;
          height: 100%;
          object-fit: contain;
          display: block;
          pointer-events: none;
        }

        #", ns("goes_lstf_app"), " .lstf-logo-object-resize {
          position: absolute;
          right: 0;
          bottom: 0;
          width: 20px;
          height: 20px;
          cursor: nwse-resize;
          background: linear-gradient(135deg, transparent 0%, transparent 52%, rgba(0,225,255,0.85) 53%, rgba(0,225,255,0.85) 63%, transparent 64%);
          border-bottom-right-radius: 7px;
          pointer-events: auto;
          touch-action: none;
        }

        #", ns("goes_lstf_app"), " .lstf-logo-empty {
          padding: 10px;
          color: #bfefff;
          font-size: 12px;
        }

        #", ns("goes_lstf_app"), ".lstf-hide-instance-cards .lstf-cell-card-header {
          display: none !important;
        }

        #", ns("goes_lstf_app"), ".lstf-hide-instance-cards .lstf-cell-card-body {
          inset: 8px 8px 8px 8px !important;
        }

        #", ns("goes_lstf_app"), ".lstf-hide-instance-cards .lstf-empty-message {
          inset: 8px 8px 8px 8px !important;
        }

        #", ns("goes_lstf_app"), ".lstf-hide-instance-cards .lstf-map-more-popover {
          display: none !important;
        }

        #", ns("goes_lstf_app"), ".lstf-hide-instance-cards .lstf-logo-menu {
          display: none !important;
        }

        #", ns("goes_lstf_app"), ".lstf-hide-window-bars .lstf-free-window-titlebar {
          display: none !important;
        }

        #", ns("goes_lstf_app"), ".lstf-hide-window-bars .lstf-free-window-body {
          top: 0 !important;
        }



        #", ns("goes_lstf_app"), " .lstf-plotly-frame {
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          border: none !important;
          background: #ffffff !important;
          border-radius: 8px;
          display: block;
        }

        #", ns("goes_lstf_app"), " .lstf-plotly-host {
          position: relative;
          width: 100% !important;
          height: 100% !important;
          min-width: 0 !important;
          min-height: 0 !important;
          overflow: hidden !important;
          background: #ffffff !important;
          border-radius: 8px;
        }

        #", ns("goes_lstf_app"), " .lstf-plotly-capture-image {
          display: none;
          width: 100% !important;
          height: 100% !important;
          object-fit: contain;
          background: #ffffff !important;
          border-radius: 8px;
        }

        #", ns("goes_lstf_app"), " .lstf-plotly-capture-placeholder {
          display: none;
          width: 100% !important;
          height: 100% !important;
          align-items: center;
          justify-content: center;
          text-align: center;
          color: #123;
          background: #ffffff;
          padding: 12px;
          font-weight: 800;
          font-size: 12px;
        }

        #", ns("goes_lstf_app"), " .lstf-temporal-chart-host {
          width: 100%;
          height: 100%;
          min-height: 0;
          display: flex;
          flex-direction: column;
          gap: 6px;
          background: #ffffff;
          border-radius: 10px;
          overflow: hidden;
          border: 1px solid rgba(15, 23, 42, 0.14);
          box-shadow: inset 0 0 0 1px rgba(255,255,255,0.65);
        }

        #", ns("goes_lstf_app"), " .lstf-temporal-chart-body {
          flex: 1 1 auto;
          min-height: 0;
          width: 100%;
          height: 100%;
        }

        #", ns("goes_lstf_app"), " .lstf-temporal-chart-empty {
          color: #334155;
          background: #ffffff;
          padding: 14px;
          font-size: 12px;
          line-height: 1.35;
        }

        #", ns("goes_lstf_app"), " .lstf-screenshot-capturing .lstf-plotly-frame {
          display: none !important;
        }

        #", ns("goes_lstf_app"), " .lstf-screenshot-capturing .lstf-plotly-capture-image {
          display: block !important;
        }

        #", ns("goes_lstf_app"), " .lstf-screenshot-capturing .lstf-plotly-capture-placeholder {
          display: flex !important;
        }

        #", ns("goes_lstf_app"), " .leaflet-control-attribution {
          display: none !important;
        }

        #", ns("goes_lstf_app"), " .lstf-free-empty-state {
          position: absolute;
          inset: 0;
          display: flex;
          align-items: center;
          justify-content: center;
          text-align: center;
          color: rgba(232, 255, 255, 0.55);
          font-size: 15px;
          font-weight: 800;
          pointer-events: none;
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

        #", ns("goes_lstf_app"), " .lstf-chip-edit-locked .lstf-floating-info-item {
          cursor: default;
          touch-action: auto;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-edit-locked .lstf-chip-controls {
          display: none !important;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-edit-enabled .lstf-floating-info-item {
          padding-top: 25px;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-controls {
          position: absolute;
          top: 4px;
          right: 7px;
          z-index: 40;
          display: flex;
          align-items: center;
          gap: 8px;
          color: #dffcff;
          font-size: 10px;
          font-weight: 800;
          opacity: 0.96;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-controls .form-group,
        #", ns("goes_lstf_app"), " .lstf-chip-controls .checkbox {
          margin: 0 !important;
          padding: 0 !important;
          min-height: 0 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-controls label {
          margin: 0 !important;
          color: #dffcff !important;
          font-size: 10px !important;
          font-weight: 800 !important;
          line-height: 1 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-controls input[type='checkbox'] {
          margin: 0 4px 0 0 !important;
          transform: scale(0.85);
        }

        #", ns("goes_lstf_app"), " .lstf-chip-drag-hint {
          color: rgba(190, 255, 255, 0.78);
          font-size: 9px;
          text-transform: uppercase;
          letter-spacing: 0.04em;
          white-space: nowrap;
        }

        #", ns("goes_lstf_app"), " .lstf-matrix-top-info-row.lstf-chip-edit-enabled {
          height: 112px;
          min-height: 112px;
          max-height: 112px;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-edit-enabled .lstf-floating-info-item {
          height: 94px;
          min-height: 94px;
          padding: 32px 10px 8px 10px;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-edit-enabled .lstf-floating-info-item-wide {
          min-width: 430px;
          max-width: min(640px, 62vw);
          height: 98px;
          min-height: 98px;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-edit-enabled .lstf-chip-controls {
          top: 5px;
          left: 7px;
          right: 7px;
          justify-content: flex-start;
          flex-wrap: nowrap;
          gap: 6px;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-controls select {
          width: auto !important;
          max-width: 110px !important;
          height: 21px !important;
          min-height: 21px !important;
          padding: 1px 20px 1px 5px !important;
          border-radius: 5px !important;
          border: 1px solid rgba(0, 225, 255, 0.65) !important;
          background: rgba(246, 253, 255, 0.96) !important;
          color: #061519 !important;
          font-size: 10px !important;
          line-height: 16px !important;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-controls .selectize-control,
        #", ns("goes_lstf_app"), " .lstf-chip-controls .selectize-input,
        #", ns("goes_lstf_app"), " .lstf-chip-controls .selectize-dropdown {
          display: none !important;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-controls .shiny-input-container {
          width: auto !important;
          margin: 0 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-option-label {
          font-size: 9px;
          font-weight: 900;
          color: rgba(210, 255, 255, 0.85);
          text-transform: uppercase;
          letter-spacing: 0.03em;
          margin-left: 3px;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-size-small .lstf-floating-info-value {
          font-size: 11px;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-size-medium .lstf-floating-info-value {
          font-size: 12px;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-size-large .lstf-floating-info-value {
          font-size: 15px;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-size-large .lstf-floating-info-title {
          font-size: 11px;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-edit-enabled .lstf-floating-info-item {
          height: 52px;
          min-height: 52px;
          padding: 7px 10px;
        }

        #", ns("goes_lstf_app"), " .lstf-chip-edit-enabled .lstf-floating-info-item-wide {
          height: 58px;
          min-height: 58px;
          min-width: 310px;
          max-width: min(520px, 52vw);
        }

        #", ns("goes_lstf_app"), " .lstf-floating-info-item-muted {
          opacity: 0.52;
          border-style: dashed;
        }

        #", ns("goes_lstf_app"), " .lstf-floating-info-item-muted .lstf-floating-info-value {
          color: rgba(255,255,255,0.68);
          font-style: italic;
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
          display: block;
          color: rgba(233,254,255,0.45);
          background: rgba(255,255,255,0.025);
          border-style: dashed;
          padding: 0;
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
          position: relative;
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
          z-index: 2147483100;
          overflow-x: visible;
          overflow-y: visible;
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

        #", ns("goes_lstf_app"), " .lstf-toolbar-center {
          position: absolute;
          left: 50%;
          transform: translateX(-50%);
          display: flex;
          align-items: center;
          justify-content: center;
          gap: 7px;
          z-index: 10005;
          pointer-events: auto;
        }

        #", ns("goes_lstf_app"), " .lstf-toolbar-center .toolbar-btn {
          background: #00bcd4;
          color: #001f24;
          border: 1px solid rgba(255,255,255,0.24);
          box-shadow: 0 0 0 2px rgba(0,188,212,0.18), 0 4px 12px rgba(0,0,0,0.26);
        }

        #", ns("goes_lstf_app"), " .lstf-toolbar-center .toolbar-btn:hover {
          background: #25d6ea;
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
          z-index: 60000;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-side-panel.open {
          display: flex;
          z-index: 60000;
        }

        #", ns("goes_lstf_app"), " #", ns("panel_screenshot"), ",
        #", ns("goes_lstf_app"), " #", ns("panel_process"), ",
        #", ns("goes_lstf_app"), " #", ns("panel_downloads"), ",
        #", ns("goes_lstf_app"), " #", ns("panel_workspace"), " {
          z-index: 61000;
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


        #", ns("goes_lstf_app"), " .lstf-time-nav-card,
        #", ns("goes_lstf_app"), " .lstf-series-card {
          border: 1px solid rgba(0,188,212,0.28);
          border-radius: 10px;
          padding: 9px;
          margin: 8px 0;
          background: rgba(255,255,255,0.06);
        }

        #", ns("goes_lstf_app"), " .lstf-time-nav-grid,
        #", ns("goes_lstf_app"), " .lstf-series-grid {
          display: grid;
          grid-template-columns: repeat(3, minmax(0, 1fr));
          gap: 6px;
          align-items: center;
        }

        #", ns("goes_lstf_app"), " .lstf-video-grid {
          grid-template-columns: repeat(2, minmax(0, 1fr));
        }

        #", ns("goes_lstf_app"), " .lstf-time-nav-grid .btn,
        #", ns("goes_lstf_app"), " .lstf-time-nav-grid button,
        #", ns("goes_lstf_app"), " .lstf-series-grid .btn,
        #", ns("goes_lstf_app"), " .lstf-series-grid button,
        #", ns("goes_lstf_app"), " .lstf-series-card .btn,
        #", ns("goes_lstf_app"), " .lstf-series-card button,
        #", ns("goes_lstf_app"), " .lstf-series-card a {
          width: 100%;
          margin: 0;
          white-space: normal;
        }

        #", ns("goes_lstf_app"), " .lstf-time-nav-status,
        #", ns("goes_lstf_app"), " .lstf-series-status {
          margin-top: 6px;
          font-size: 11px;
          color: #d9feff;
          background: rgba(0,0,0,0.18);
          border-radius: 7px;
          padding: 6px 8px;
          overflow-wrap: anywhere;
        }

        #", ns("goes_lstf_app"), " .lstf-process-state-box {
          margin-top: 7px;
          border-radius: 9px;
          border: 1px solid rgba(255,255,255,0.16);
          background: rgba(0,0,0,0.20);
          padding: 8px 9px;
          display: grid;
          grid-template-columns: 22px minmax(0, 1fr);
          gap: 8px;
          align-items: center;
          min-height: 42px;
          color: #efffff;
        }

        #", ns("goes_lstf_app"), " .lstf-process-state-icon {
          width: 22px;
          height: 22px;
          border-radius: 999px;
          display: inline-flex;
          align-items: center;
          justify-content: center;
          font-size: 13px;
          font-weight: 900;
          background: rgba(255,255,255,0.12);
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-process-state-text {
          min-width: 0;
          line-height: 1.22;
        }

        #", ns("goes_lstf_app"), " .lstf-process-state-title {
          font-size: 11px;
          font-weight: 950;
          color: #ffffff;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }

        #", ns("goes_lstf_app"), " .lstf-process-state-detail {
          margin-top: 2px;
          font-size: 10px;
          color: rgba(239,255,255,0.74);
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }

        #", ns("goes_lstf_app"), " .lstf-process-state-box.waiting .lstf-process-state-icon {
          color: #d9feff;
          border: 1px solid rgba(217,254,255,0.25);
        }

        #", ns("goes_lstf_app"), " .lstf-process-state-box.running .lstf-process-state-icon {
          color: #ffffff;
          border: 2px solid rgba(0,225,255,0.35);
          border-top-color: #00e5ff;
          animation: lstfSpinner 0.85s linear infinite;
        }

        #", ns("goes_lstf_app"), " .lstf-process-state-box.done .lstf-process-state-icon {
          color: #002410;
          background: #33d17a;
        }

        #", ns("goes_lstf_app"), " .lstf-process-state-box.error .lstf-process-state-icon {
          color: #ffffff;
          background: #d64545;
        }

        #", ns("goes_lstf_app"), " .lstf-process-state-box.stopped .lstf-process-state-icon {
          color: #111111;
          background: #ffd166;
        }

        @keyframes lstfSpinner {
          from { transform: rotate(0deg); }
          to { transform: rotate(360deg); }
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-processing-card {
          min-height: 0;
          height: 224px;
          max-height: 224px;
          overflow: hidden;
          display: grid;
          grid-template-rows: 30px minmax(0, 1fr);
          gap: 0;
          padding: 6px 8px 8px 8px;
          background: linear-gradient(180deg, rgba(4, 28, 34, 0.98), rgba(2, 12, 16, 0.99));
          border-top: 1px solid rgba(0, 188, 212, 0.62);
          border-bottom: 1px solid rgba(0, 188, 212, 0.42);
          color: #efffff;
          box-shadow: 0 -8px 22px rgba(0,0,0,0.38);
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-processing-header {
          display: flex;
          align-items: center;
          justify-content: space-between;
          gap: 12px;
          min-width: 0;
          color: #dffcff;
          font-size: 12px;
          font-weight: 900;
          letter-spacing: 0.03em;
          text-transform: uppercase;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-processing-header .small-note {
          text-transform: none;
          letter-spacing: 0;
          font-size: 11px;
          font-weight: 600;
          color: rgba(230,255,255,0.70);
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-processing-grid {
          min-height: 0;
          display: grid;
          grid-template-columns: minmax(430px, 1.08fr) minmax(360px, 0.92fr) minmax(360px, 1fr);
          gap: 8px;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-card-section {
          min-width: 0;
          min-height: 0;
          overflow: hidden;
          padding: 7px 8px;
          border-radius: 10px;
          border: 1px solid rgba(0,188,212,0.30);
          background: rgba(255,255,255,0.055);
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-card-section-candidates {
          overflow: auto;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-card-section h4 {
          margin: 0 0 5px 0;
          color: #dffcff;
          font-size: 12px;
          font-weight: 900;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-compact-grid {
          display: grid;
          grid-template-rows: auto auto auto;
          gap: 5px;
          min-width: 0;
          min-height: 0;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-inline-row {
          display: grid;
          grid-template-columns: repeat(3, minmax(0, 1fr));
          gap: 7px;
          align-items: end;
          min-width: 0;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-inline-row-2 {
          grid-template-columns: minmax(0, 1.2fr) minmax(0, 0.8fr);
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-inline-row-search {
          grid-template-columns: minmax(0, 1.45fr) minmax(90px, 0.45fr) minmax(145px, 0.65fr);
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-inline-row-single {
          grid-template-columns: minmax(145px, 0.85fr) minmax(92px, 0.45fr) minmax(180px, 1fr);
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-inline-row-range {
          grid-template-columns: minmax(210px, 1.25fr) minmax(92px, 0.45fr) minmax(180px, 0.95fr);
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-inline-row-nav {
          grid-template-columns: repeat(3, minmax(0, 1fr));
          gap: 6px;
          align-items: center;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-note-line {
          min-height: 18px;
          max-height: 34px;
          overflow: hidden;
          color: rgba(230,255,255,0.76);
          font-size: 10.5px;
          line-height: 1.2;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-processing-card .form-group,
        #", ns("goes_lstf_app"), " .lstf-bottom-processing-card .checkbox {
          margin-bottom: 0 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-processing-card label {
          color: #efffff !important;
          font-size: 9.5px !important;
          font-weight: 700 !important;
          margin-bottom: 1px !important;
          line-height: 1.05 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-processing-card select,
        #", ns("goes_lstf_app"), " .lstf-bottom-processing-card input {
          color: #111 !important;
          font-size: 10.5px !important;
          min-height: 26px !important;
          height: 26px !important;
          padding-top: 2px !important;
          padding-bottom: 2px !important;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-processing-card .btn,
        #", ns("goes_lstf_app"), " .lstf-bottom-processing-card button {
          font-size: 10.5px !important;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-processing-card .dataTables_wrapper {
          color: #111 !important;
          background: rgba(255,255,255,0.96) !important;
          border-radius: 8px !important;
          padding: 5px !important;
          overflow-x: auto !important;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-processing-card .dataTables_wrapper table {
          font-size: 10px !important;
          white-space: nowrap !important;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-processing-card .lstf-main-action,
        #", ns("goes_lstf_app"), " .lstf-bottom-processing-card .lstf-process-action {
          margin-top: 4px !important;
          padding: 7px 10px !important;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel {
          display: none;
          position: absolute;
          top: 8px;
          left: 50%;
          transform: translateX(-50%);
          width: min(1520px, calc(100vw - 18px));
          height: min(820px, calc(100% - 16px));
          max-height: calc(100% - 16px);
          z-index: 30000;
          border: 1px solid rgba(0, 225, 255, 0.72);
          border-radius: 14px;
          background: linear-gradient(180deg, rgba(4, 28, 34, 0.98), rgba(2, 12, 16, 0.99));
          color: #efffff;
          box-shadow: 0 18px 42px rgba(0,0,0,0.70);
          overflow: hidden;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel.open {
          display: grid;
          grid-template-rows: 42px minmax(0, 1fr);
          z-index: 30000;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel.dragging,
        #", ns("goes_lstf_app"), " .lstf-file-action-panel.dragging,
        #", ns("goes_lstf_app"), " .lstf-file-action-panel.open {
          z-index: 31000;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel-header {
          display: flex;
          align-items: center;
          justify-content: space-between;
          gap: 12px;
          padding: 8px 12px;
          background: linear-gradient(90deg, rgba(0,188,212,0.30), rgba(0,38,48,0.92));
          border-bottom: 1px solid rgba(0, 188, 212, 0.45);
          color: #e9feff;
          box-sizing: border-box;
          cursor: move;
          user-select: none;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel.dragging {
          box-shadow: 0 22px 50px rgba(0,0,0,0.82), 0 0 0 2px rgba(0,225,255,0.32);
        }

        #", ns("goes_lstf_app"), " .lstf-visual-nav-row {
          display: grid;
          grid-template-columns: minmax(0, 1fr) minmax(0, 1fr);
          gap: 8px;
          align-items: center;
        }

        #", ns("goes_lstf_app"), " .lstf-visual-nav-row .btn,
        #", ns("goes_lstf_app"), " .lstf-visual-nav-row button {
          width: 100%;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel-title {
          font-size: 13px;
          font-weight: 900;
          letter-spacing: 0.04em;
          text-transform: uppercase;
          white-space: nowrap;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel-subtitle {
          min-width: 0;
          flex: 1 1 auto;
          color: rgba(230,255,255,0.75);
          font-size: 11px;
          font-weight: 600;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel-close {
          flex: 0 0 auto;
          border: 1px solid rgba(255,255,255,0.25);
          background: rgba(0,0,0,0.28);
          color: #ffffff;
          border-radius: 999px;
          width: 28px;
          height: 28px;
          line-height: 24px;
          text-align: center;
          cursor: pointer;
          font-weight: 900;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel-close:hover {
          background: rgba(0,188,212,0.45);
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel-body {
          min-width: 0;
          min-height: 0;
          overflow: hidden;
          padding: 10px;
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel .lstf-bottom-processing-grid {
          height: 100%;
          grid-template-columns: minmax(350px, 0.62fr) minmax(760px, 1.38fr);
          gap: 10px;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel .lstf-bottom-card-section {
          padding: 10px;
          background: rgba(255,255,255,0.065);
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel .lstf-bottom-card-section h4 {
          font-size: 13px;
          margin-bottom: 8px;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel label {
          color: #efffff !important;
          font-size: 10.5px !important;
          font-weight: 700 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel .lstf-bottom-card-section-candidates {
          overflow: auto;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel .dataTables_wrapper {
          max-height: 100%;
          height: 100%;
          overflow: auto !important;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel .dataTables_scrollBody {
          max-height: calc(100% - 80px) !important;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel .lstf-bottom-processing-grid {
          grid-template-columns: minmax(350px, 0.62fr) minmax(820px, 1.38fr);
          align-items: stretch;
        }

        #", ns("goes_lstf_app"), " .lstf-time-flow-column {
          min-width: 0;
          min-height: 0;
          height: 100%;
          display: grid;
          grid-template-rows: minmax(0, 1fr) auto auto;
          gap: 10px;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-time-output-column {
          min-width: 0;
          min-height: 0;
          height: 100%;
          display: grid;
          grid-template-rows: minmax(0, 1fr) minmax(0, 1fr);
          gap: 10px;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-time-choice-card {
          overflow: auto;
        }

        #", ns("goes_lstf_app"), " .lstf-flow-action-card {
          display: grid;
          grid-template-rows: auto auto auto;
          gap: 7px;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-file-status-card {
          display: grid;
          grid-template-rows: auto minmax(0, 1fr);
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-console-card {
          display: grid;
          grid-template-rows: auto minmax(0, 1fr);
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-download-process-card {
          display: grid;
          grid-template-rows: minmax(0, 1.25fr) auto minmax(0, 0.95fr);
          gap: 8px;
          min-height: 0;
          height: 100%;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-file-status-table-wrap {
          min-height: 0;
          height: 100%;
          overflow: auto;
          border-radius: 8px;
        }

        #", ns("goes_lstf_app"), " .lstf-visual-selection-card {
          display: grid;
          grid-template-rows: auto auto auto minmax(0, 1fr);
          gap: 9px;
          min-height: 0;
          height: 100%;
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-visual-file-details {
          min-height: 0;
          overflow: auto;
          border-radius: 8px;
          border: 1px solid rgba(0,188,212,0.24);
          background: rgba(0,0,0,0.24);
          padding: 8px;
          font-size: 11px;
          line-height: 1.35;
          overflow-wrap: anywhere;
        }

        #", ns("goes_lstf_app"), " .lstf-file-action-panel {
          width: min(720px, calc(100vw - 24px));
          height: min(560px, calc(100% - 20px));
          max-height: calc(100% - 20px);
          left: 50%;
          top: 10px;
        }

        #", ns("goes_lstf_app"), " .lstf-file-action-panel .lstf-time-file-panel-body {
          overflow: hidden;
        }

        #", ns("goes_lstf_app"), " .lstf-file-action-panel select {
          width: 100% !important;
          color: #111111 !important;
          background: #ffffff !important;
        }

        #", ns("goes_lstf_app"), " .lstf-file-action-panel .form-group {
          margin-bottom: 8px !important;
        }

        #", ns("goes_lstf_app"), " .lstf-file-short {
          display: inline-block;
          max-width: 360px;
          overflow: hidden;
          text-overflow: ellipsis;
          white-space: nowrap;
          vertical-align: bottom;
        }

        #", ns("goes_lstf_app"), " .lstf-download-process-log {
          min-height: 0;
          height: 100%;
          overflow: auto;
          border-radius: 8px;
          border: 1px solid rgba(0,188,212,0.25);
          background: rgba(0,0,0,0.28);
          padding: 7px;
          scroll-behavior: smooth;
        }

        #", ns("goes_lstf_app"), " .lstf-download-process-log pre {
          color: #efffff !important;
          background: transparent !important;
          border: none !important;
          margin: 0 !important;
          padding: 0 !important;
          white-space: pre-wrap !important;
          overflow-wrap: anywhere !important;
          font-size: 10.5px !important;
          line-height: 1.25 !important;
        }

        .lstf-time-file-focus-active .lstf-free-workspace-host,
        .lstf-time-file-focus-active .lstf-side-panel:not(.lstf-time-file-panel),
        .lstf-time-file-focus-active .lstf-map-host:not(.lstf-time-file-panel) {
          filter: blur(4px) brightness(0.58) saturate(0.72);
          transition: filter 160ms ease;
          pointer-events: none;
        }

        .lstf-time-file-focus-active .lstf-time-file-panel {
          filter: none !important;
        }

        .lstf-time-file-close-refresh-btn {
          width: 100%;
          min-height: 38px;
          border-radius: 12px;
          border: 1px solid rgba(0, 225, 255, 0.62);
          background: linear-gradient(135deg, rgba(0, 188, 212, 0.30), rgba(46, 125, 50, 0.36));
          color: #efffff;
          font-size: 12px;
          font-weight: 950;
          letter-spacing: 0.01em;
          box-shadow: 0 10px 24px rgba(0,0,0,0.34);
        }

        .lstf-time-file-close-refresh-btn:hover {
          background: linear-gradient(135deg, rgba(0, 188, 212, 0.46), rgba(46, 125, 50, 0.52));
          border-color: rgba(255,255,255,0.78);
        }

        .lstf-time-file-close-refresh-btn.lstf-action-disabled,
        .lstf-time-file-close-refresh-btn:disabled {
          background: #475569 !important;
          border-color: #64748b !important;
          color: rgba(255,255,255,0.68) !important;
          opacity: 0.70 !important;
          cursor: not-allowed !important;
          box-shadow: none !important;
        }

        #", ns("goes_lstf_app"), " .lstf-file-list-actions {
          display: grid;
          grid-template-columns: minmax(118px, 0.55fr) minmax(145px, 0.65fr);
          gap: 8px;
          align-items: end;
          margin-top: 8px;
        }

        #", ns("goes_lstf_app"), " .lstf-list-files-status {
          display: flex;
          align-items: center;
          gap: 8px;
          min-height: 26px;
          margin-top: 7px;
          padding: 6px 8px;
          border-radius: 8px;
          border: 1px solid rgba(0,188,212,0.20);
          background: rgba(0,0,0,0.22);
          color: rgba(235,255,255,0.84);
          font-size: 11px;
          font-weight: 700;
          line-height: 1.2;
        }

        #", ns("goes_lstf_app"), " .lstf-list-files-status .status-dot {
          width: 14px;
          height: 14px;
          min-width: 14px;
          border-radius: 999px;
          border: 2px solid rgba(235,255,255,0.58);
          box-sizing: border-box;
        }

        #", ns("goes_lstf_app"), " .lstf-list-files-status.waiting .status-dot {
          border-color: rgba(235,255,255,0.46);
          background: rgba(255,255,255,0.08);
        }

        #", ns("goes_lstf_app"), " .lstf-list-files-status.listing .status-dot,
        #", ns("goes_lstf_app"), " .lstf-list-files-status.processing .status-dot {
          border-color: rgba(0,188,212,0.32);
          border-top-color: #00e5ff;
          animation: lstfSpin 0.8s linear infinite;
        }

        #", ns("goes_lstf_app"), " .lstf-list-files-status.done {
          border-color: rgba(34,197,94,0.42);
          background: rgba(34,197,94,0.12);
          color: #dcffe8;
        }

        #", ns("goes_lstf_app"), " .lstf-list-files-status.done .status-dot {
          border-color: #22c55e;
          background: #22c55e;
          position: relative;
        }

        #", ns("goes_lstf_app"), " .lstf-list-files-status.done .status-dot::after {
          content: '';
          position: absolute;
          left: 3px;
          top: 1px;
          width: 4px;
          height: 7px;
          border: solid #ffffff;
          border-width: 0 2px 2px 0;
          transform: rotate(45deg);
        }

        #", ns("goes_lstf_app"), " .lstf-list-files-status.error {
          border-color: rgba(239,68,68,0.45);
          background: rgba(239,68,68,0.12);
          color: #ffe0e0;
        }

        #", ns("goes_lstf_app"), " .lstf-list-files-status.error .status-dot {
          border-color: #ef4444;
          background: #ef4444;
        }

        #", ns("goes_lstf_app"), " .lstf-process-full-status {
          margin-top: 0;
        }

        @keyframes lstfSpin {
          from { transform: rotate(0deg); }
          to { transform: rotate(360deg); }
        }

        #", ns("goes_lstf_app"), " .lstf-candidate-summary {
          display: grid;
          grid-template-columns: repeat(3, minmax(0, 1fr));
          gap: 6px;
          margin-bottom: 8px;
        }

        #", ns("goes_lstf_app"), " .lstf-candidate-summary-card {
          border-radius: 8px;
          border: 1px solid rgba(0,188,212,0.22);
          background: rgba(0,0,0,0.22);
          padding: 6px 7px;
          min-width: 0;
        }

        #", ns("goes_lstf_app"), " .lstf-candidate-summary-title {
          display: block;
          font-size: 9px;
          color: rgba(230,255,255,0.72);
          text-transform: uppercase;
          letter-spacing: 0.05em;
          margin-bottom: 3px;
        }

        #", ns("goes_lstf_app"), " .lstf-candidate-summary-value {
          display: block;
          font-size: 11px;
          color: #ffffff;
          font-weight: 800;
          overflow: hidden;
          text-overflow: ellipsis;
          white-space: nowrap;
        }

        #", ns("goes_lstf_app"), " .lstf-bottom-card-section-candidates .lstf-main-action {
          margin-bottom: 8px !important;
          width: 100%;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch {
          width: 172px !important;
          max-width: 172px !important;
          height: 38px;
          min-height: 38px;
          border-radius: 999px !important;
          border: 1px solid rgba(255,255,255,0.34) !important;
          color: #ffffff !important;
          padding: 0 !important;
          font-size: 11px !important;
          font-weight: 950 !important;
          display: block !important;
          position: relative !important;
          overflow: hidden !important;
          box-shadow: inset 0 1px 8px rgba(0,0,0,0.36), 0 8px 18px rgba(0,0,0,0.26);
          transition: background 180ms ease, border-color 180ms ease, box-shadow 180ms ease;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch.unlocked {
          background: linear-gradient(135deg, #0284c7, #06b6d4) !important;
          border-color: rgba(125, 246, 255, 0.92) !important;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch.locked {
          background: linear-gradient(135deg, #15803d, #22c55e) !important;
          border-color: rgba(187, 247, 208, 0.95) !important;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch .lstf-lock-label {
          position: absolute;
          top: 50%;
          transform: translateY(-50%);
          z-index: 1;
          line-height: 1;
          letter-spacing: 0.06em;
          text-transform: uppercase;
          transition: opacity 160ms ease;
          pointer-events: none;
          text-shadow: 0 1px 2px rgba(0,0,0,0.38);
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch .open-label {
          left: 42px;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch .closed-label {
          right: 42px;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch.unlocked .open-label {
          opacity: 1;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch.unlocked .closed-label {
          opacity: 0.34;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch.locked .open-label {
          opacity: 0.34;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch.locked .closed-label {
          opacity: 1;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch .lstf-lock-knob {
          position: absolute;
          top: 4px;
          left: 5px;
          width: 28px;
          height: 28px;
          border-radius: 999px;
          z-index: 2;
          display: inline-flex;
          align-items: center;
          justify-content: center;
          background: #ffffff;
          color: #0284c7;
          font-size: 15px;
          box-shadow: 0 3px 10px rgba(0,0,0,0.34);
          transform: translateX(0);
          transition: transform 190ms ease, color 190ms ease;
          pointer-events: none;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch.locked .lstf-lock-knob {
          color: #15803d;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-switch:hover {
          box-shadow: inset 0 1px 8px rgba(0,0,0,0.30), 0 0 0 2px rgba(255,255,255,0.16), 0 9px 20px rgba(0,0,0,0.30);
        }


        #", ns("goes_lstf_app"), " .lstf-lock-switch.locked .lstf-lock-knob {
          left: auto;
          right: 5px;
          transform: none;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel select:disabled,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel input:disabled,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel .form-control:disabled,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel .selectize-input.disabled {
          background: #1f2933 !important;
          color: #ffffff !important;
          -webkit-text-fill-color: #ffffff !important;
          border-color: #5f6b76 !important;
          opacity: 0.92 !important;
          filter: none !important;
          cursor: not-allowed !important;
          text-shadow: 0 1px 2px rgba(0,0,0,0.65);
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel select:disabled option,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel input:disabled::placeholder {
          color: #ffffff !important;
          -webkit-text-fill-color: #ffffff !important;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel label:has(+ select:disabled),
        #", ns("goes_lstf_app"), " .lstf-time-file-panel label:has(+ input:disabled) {
          color: #ffffff !important;
          opacity: 0.95 !important;
          text-shadow: 0 1px 2px rgba(0,0,0,0.65);
        }

        #", ns("goes_lstf_app"), " .lstf-action-blue,
        #", ns("goes_lstf_app"), " .lstf-action-blue.btn,
        #", ns("goes_lstf_app"), " .lstf-action-blue button {
          background: #0d6efd !important;
          border-color: #0d6efd !important;
          color: #ffffff !important;
          font-weight: 800 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-action-blue:hover {
          background: #0b5ed7 !important;
          border-color: #0a58ca !important;
          color: #ffffff !important;
        }
        #", ns("goes_lstf_app"), " .lstf-main-action.lstf-action-blue:hover,
        #", ns("goes_lstf_app"), " .lstf-process-action.lstf-action-blue:hover,
        #", ns("goes_lstf_app"), " .lstf-action-blue.btn:hover,
        #", ns("goes_lstf_app"), " .lstf-action-blue:focus,
        #", ns("goes_lstf_app"), " .lstf-action-blue:active {
          background: #0b5ed7 !important;
          border-color: #0a58ca !important;
          color: #ffffff !important;
        }


        #", ns("goes_lstf_app"), " .lstf-action-green,
        #", ns("goes_lstf_app"), " .lstf-action-green.btn,
        #", ns("goes_lstf_app"), " .lstf-action-green button {
          background: #198754 !important;
          border-color: #198754 !important;
          color: #ffffff !important;
          font-weight: 900 !important;
          opacity: 0.94 !important;
          cursor: not-allowed !important;
        }

        #", ns("goes_lstf_app"), " .lstf-action-disabled,
        #", ns("goes_lstf_app"), " .lstf-action-disabled.btn,
        #", ns("goes_lstf_app"), " .lstf-action-disabled button {
          background: #475569 !important;
          border-color: #64748b !important;
          color: rgba(255,255,255,0.68) !important;
          opacity: 0.70 !important;
          cursor: not-allowed !important;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-label {
          font-size: 9px;
          opacity: 0.72;
          letter-spacing: 0.05em;
        }

        #", ns("goes_lstf_app"), " .lstf-lock-knob {
          display: inline-flex;
          align-items: center;
          justify-content: center;
          width: 22px;
          height: 22px;
          border-radius: 999px;
          background: rgba(255,255,255,0.92);
          color: #001f24;
          box-shadow: 0 2px 8px rgba(0,0,0,0.35);
          font-size: 13px;
        }

        #", ns("goes_lstf_app"), " .lstf-candidate-status-table .dt-center {
          text-align: center;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel .dataTables_wrapper,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel .dataTables_wrapper * {
          color: #ffffff !important;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel .dataTables_wrapper {
          background: rgba(0,0,0,0.24) !important;
          border: 1px solid rgba(0,188,212,0.24) !important;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel table.dataTable,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel table.dataTable tbody,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel table.dataTable tbody tr,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel table.dataTable tbody td {
          background-color: transparent !important;
          color: #ffffff !important;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel table.dataTable thead th {
          background-color: rgba(0,188,212,0.22) !important;
          color: #ffffff !important;
          border-bottom: 1px solid rgba(0,188,212,0.45) !important;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel table.dataTable.stripe tbody tr.odd,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel table.dataTable.display tbody tr.odd {
          background-color: rgba(255,255,255,0.045) !important;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel table.dataTable.hover tbody tr:hover,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel table.dataTable.display tbody tr:hover {
          background-color: rgba(0,188,212,0.20) !important;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel .dataTables_info,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel .dataTables_filter label,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel .dataTables_length label,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel .paginate_button {
          color: #ffffff !important;
        }

        #", ns("goes_lstf_app"), " .lstf-time-file-panel .dataTables_filter input,
        #", ns("goes_lstf_app"), " .lstf-time-file-panel .dataTables_length select {
          color: #111111 !important;
          background: #ffffff !important;
        }

        @media (max-width: 1100px) {
          #", ns("goes_lstf_app"), " .lstf-time-file-panel {
            width: min(960px, calc(100vw - 30px));
          }
          #", ns("goes_lstf_app"), " .lstf-time-file-panel .lstf-bottom-processing-grid {
            grid-template-columns: minmax(330px, 0.75fr) minmax(520px, 1.25fr);
            grid-template-rows: minmax(0, 1fr);
          }
        }

        @media (max-width: 780px) {
          #", ns("goes_lstf_app"), " .lstf-time-file-panel {
            top: 8px;
            width: calc(100vw - 16px);
            height: calc(100% - 16px);
            max-height: calc(100% - 16px);
          }
          #", ns("goes_lstf_app"), " .lstf-file-action-panel {
            width: calc(100vw - 16px);
            height: calc(100% - 16px);
            max-height: calc(100% - 16px);
          }
          #", ns("goes_lstf_app"), " .lstf-time-file-panel .lstf-bottom-processing-grid {
            grid-template-columns: 1fr;
            grid-template-rows: auto minmax(0, 1fr);
            overflow: auto;
          }
        }

        @media (max-width: 1100px) {
          #", ns("goes_lstf_app"), " .lstf-bottom-processing-grid {
            grid-template-columns: 1fr 1fr;
          }
        }

        @media (max-width: 780px) {
          #", ns("goes_lstf_app"), " .lstf-bottom-processing-card {
            height: 260px;
            max-height: 260px;
          }
          #", ns("goes_lstf_app"), " .lstf-bottom-processing-grid {
            grid-template-columns: 1fr;
          }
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

        #", ns("goes_lstf_app"), " .lstf-main-action:hover:not(.lstf-action-blue):not(.lstf-action-green):not(.lstf-action-disabled) {
          background: #007c54 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-process-action {
          background: #2f9e44 !important;
        }

        #", ns("goes_lstf_app"), " .lstf-process-action:hover:not(.lstf-action-blue):not(.lstf-action-green):not(.lstf-action-disabled) {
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

        #", ns("panel_screenshot"), " .lstf-screenshot-debug-box {
          border: 1px solid rgba(0,188,212,0.28);
          background: rgba(0,0,0,0.22);
          border-radius: 8px;
          padding: 8px;
          margin-top: 8px;
          margin-bottom: 10px;
          max-height: 220px;
          overflow: auto;
        }

        #", ns("panel_screenshot"), " .lstf-screenshot-debug-box pre {
          color: #efffff !important;
          background: transparent !important;
          border: none !important;
          padding: 0 !important;
          margin: 0 !important;
          font-size: 10.5px !important;
          line-height: 1.25 !important;
          white-space: pre-wrap !important;
          overflow-wrap: anywhere !important;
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


        function lstf_toggleFloatingMenu_", js_id, "(id) {
          var el = lstf_getEl_", js_id, "(id);
          if (!el) return;

          var app = lstf_getEl_", js_id, "('", ns("goes_lstf_app"), "');
          if (app) {
            app.querySelectorAll('.lstf-map-more-popover.open, .lstf-global-map-more-popover.open').forEach(function(menu) {
              if (menu !== el) menu.classList.remove('open');
            });
          }

          var willOpen = !el.classList.contains('open');
          el.classList.toggle('open');

          if (willOpen && el.classList.contains('lstf-global-map-more-popover')) {
            var btn = el.parentElement ? el.parentElement.querySelector('.lstf-global-map-more-btn') : null;
            if (btn) {
              var rect = btn.getBoundingClientRect();
              var menuWidth = Math.min(340, Math.max(260, window.innerWidth - 24));
              var left = Math.max(12, Math.min(rect.left, window.innerWidth - menuWidth - 12));
              var top = Math.max(48, Math.min(rect.bottom + 6, window.innerHeight - 80));
              el.style.position = 'fixed';
              el.style.left = left + 'px';
              el.style.top = top + 'px';
              el.style.right = 'auto';
              el.style.zIndex = '2147483000';
            }
          }
        }

        function lstf_captureWorkspaceCanvas_", js_id, "(options) {
          options = options || {};

          // Capture the complete visual scene, including the fixed upper/lower cards.
          // The free workspace root alone would exclude institutional logos and scene metadata.
          var captureEl = lstf_getEl_", js_id, "('", ns("map_workspace_capture"), "');

          if (!captureEl) {
            alert('The visual workspace could not be found for capture.');
            return;
          }

          if (typeof html2canvas === 'undefined') {
            alert('html2canvas is not loaded.');
            return;
          }

          var rect = captureEl.getBoundingClientRect();
          var captureWidth = Math.ceil(Math.max(captureEl.scrollWidth, captureEl.offsetWidth, rect.width));
          var captureHeight = Math.ceil(Math.max(captureEl.scrollHeight, captureEl.offsetHeight, rect.height));

          if (!captureWidth || !captureHeight) {
            alert('The visual workspace has no measurable size.');
            return;
          }

          var hostEl = captureEl.parentElement;
          var previousOverflow = captureEl.style.overflow;
          var previousHostOverflow = hostEl ? hostEl.style.overflow : null;

          captureEl.classList.add('lstf-screenshot-capturing');
          captureEl.style.overflow = 'visible';
          if (hostEl) hostEl.style.overflow = 'visible';

          function finishCapture() {
            captureEl.classList.remove('lstf-screenshot-capturing');
            captureEl.style.overflow = previousOverflow;
            if (hostEl) hostEl.style.overflow = previousHostOverflow;
          }

          function downloadBlob(blob, name) {
            var url = URL.createObjectURL(blob);
            var a = document.createElement('a');
            a.href = url;
            a.download = name;
            document.body.appendChild(a);
            a.click();
            document.body.removeChild(a);
            window.setTimeout(function() { URL.revokeObjectURL(url); }, 1200);
          }

          var fileName = options.fileName || ('lstf_workspace_screenshot_' +
            new Date().toISOString().replace(/[-:]/g, '').replace(/[.].*$/, '').replace('T', '_') +
            '.png');

          if (window.LSTF_SERIES_CAPTURE_ACTIVE_", js_id, ") {
            lstf_restoreFrozenMapViews_", js_id, "();
          }

          window.setTimeout(function() {
            if (window.LSTF_SERIES_CAPTURE_ACTIVE_", js_id, ") {
              lstf_restoreFrozenMapViews_", js_id, "();
            }

            html2canvas(captureEl, {
              useCORS: true,
              allowTaint: false,
              backgroundColor: '#000000',
              scale: (function() {
                var requestedScale = Number(options.scale || 0);

                if (!isFinite(requestedScale) || requestedScale <= 0) {
                  requestedScale = Math.min(2, window.devicePixelRatio || 1);
                }

                requestedScale = Math.max(1, Math.min(4, requestedScale));
                return requestedScale;
              })(),
              width: captureWidth,
              height: captureHeight,
              windowWidth: Math.max(document.documentElement.clientWidth, captureWidth),
              windowHeight: Math.max(document.documentElement.clientHeight, captureHeight),
              scrollX: 0,
              scrollY: 0
            }).then(function(canvas) {
              finishCapture();

              var dataUrl = canvas.toDataURL('image/png');

              if (options.download !== false) {
                if (canvas.toBlob) {
                  canvas.toBlob(function(blob) {
                    if (!blob) {
                      var aFallback = document.createElement('a');
                      aFallback.href = dataUrl;
                      aFallback.download = fileName;
                      document.body.appendChild(aFallback);
                      aFallback.click();
                      document.body.removeChild(aFallback);
                      return;
                    }
                    downloadBlob(blob, fileName);
                  }, 'image/png');
                } else {
                  var a = document.createElement('a');
                  a.href = dataUrl;
                  a.download = fileName;
                  document.body.appendChild(a);
                  a.click();
                  document.body.removeChild(a);
                }
              }

              if (typeof Shiny !== 'undefined' && Shiny.setInputValue) {
                try {
                  var inputId = options.shinyInput || '", ns("map_screenshot_data"), "';
                  var payload = options.payload || {};
                  payload.data = dataUrl;
                  payload.nonce = Math.random();
                  Shiny.setInputValue(inputId, payload, { priority: 'event' });
                } catch(e) {}
              }
            }).catch(function(error) {
              finishCapture();
              console.error('Error capturing visual workspace:', error);
              if (options.errorInput && typeof Shiny !== 'undefined' && Shiny.setInputValue) {
                Shiny.setInputValue(options.errorInput, {
                  error: String(error),
                  nonce: Math.random(),
                  payload: options.payload || {}
                }, { priority: 'event' });
              } else {
                alert('The visual workspace could not be captured. If external maps are enabled, try a local/no-background view and capture again.');
              }
            });
          }, (typeof options.delay === 'number') ? options.delay : 260);
        }

        function lstf_captureMapScreenshot_", js_id, "() {
          var scaleInput = document.getElementById('", ns("png_capture_scale"), "');
          var scaleValue = scaleInput ? Number(scaleInput.value) : null;

          lstf_captureWorkspaceCanvas_", js_id, "({
            download: true,
            shinyInput: '", ns("map_screenshot_data"), "',
            scale: scaleValue
          });
        }

        Shiny.addCustomMessageHandler('", ns("capture-series-frame"), "', function(message) {
          message = message || {};
          var fileName = message.fileName || ('lstf_workspace_frame_' + String(message.index || '000') + '.png');
          lstf_captureWorkspaceCanvas_", js_id, "({
            download: false,
            fileName: fileName,
            shinyInput: '", ns("series_frame_data"), "',
            errorInput: '", ns("series_frame_error"), "',
            payload: message,
            scale: (typeof message.scale === 'number') ? message.scale : null,
            delay: (typeof message.delay === 'number') ? message.delay : 700
          });
        });

        Shiny.addCustomMessageHandler('", ns("series-capture-guard"), "', function(message) {
          message = message || {};

          var guard = lstf_getEl_", js_id, "('", ns("series_capture_guard"), "');
          if (!guard) return;

          var title = lstf_getEl_", js_id, "('", ns("series_capture_guard_title"), "');
          var msg = lstf_getEl_", js_id, "('", ns("series_capture_guard_message"), "');
          var progress = lstf_getEl_", js_id, "('", ns("series_capture_guard_progress"), "');
          var countdown = lstf_getEl_", js_id, "('", ns("series_capture_guard_countdown"), "');
          var submsg = lstf_getEl_", js_id, "('", ns("series_capture_guard_submessage"), "');
          var closeBtn = lstf_getEl_", js_id, "('", ns("series_capture_guard_close"), "');
          var stopBtn = lstf_getEl_", js_id, "('", ns("series_capture_guard_stop"), "');

          if (message.show === false) {
            guard.classList.remove('open');
            return;
          }

          guard.classList.add('open');

          if (title) title.textContent = message.title || 'Generating PNG series';
          if (msg) msg.textContent = message.message || '';
          if (progress) progress.textContent = message.progress || '';
          if (countdown) countdown.textContent = message.countdown || '';
          if (submsg) submsg.textContent = message.submessage || 'The workspace remains visible behind this transparent protection layer. Please do not interact until the process finishes.';

          if (closeBtn) {
            if (message.canClose === true) {
              closeBtn.classList.add('visible');
            } else {
              closeBtn.classList.remove('visible');
            }
          }

          if (stopBtn) {
            if (message.canStop === false || message.canClose === true) {
              stopBtn.classList.remove('visible');
            } else {
              stopBtn.classList.add('visible');
            }
          }
        });

        function lstf_asBounds_", js_id, "(b) {
          if (!b || !b[0] || !b[1]) return null;

          try {
            return L.latLngBounds(
              L.latLng(Number(b[0][0]), Number(b[0][1])),
              L.latLng(Number(b[1][0]), Number(b[1][1]))
            );
          } catch(e) {
            return null;
          }
        }

        function lstf_defaultBoundsForProjection_", js_id, "(projection, message) {
          if (projection === 'goes') {
            var ncol = message.ncol || 5424;
            var nrow = message.nrow || 5424;
            return [[0, 0], [nrow, ncol]];
          }

          if (projection === 'wgs84') {
            return [[-90, -180], [90, 180]];
          }

          return [[-85.05112878, -180], [85.05112878, 180]];
        }

        function lstf_urlForProjection_", js_id, "(projection, message) {
          if (message.urls && message.urls[projection]) {
            return message.urls[projection];
          }

          if (message.projection === projection && message.url) {
            return message.url;
          }

          return message.url || null;
        }

        function lstf_boundsForProjection_", js_id, "(projection, message) {
          if (message.boundsByProjection && message.boundsByProjection[projection]) {
            return message.boundsByProjection[projection];
          }

          if (message.projection === projection && message.bounds) {
            return message.bounds;
          }

          return lstf_defaultBoundsForProjection_", js_id, "(projection, message);
        }

        function lstf_registerLeafletMap_", js_id, "(map, el, data) {
          if (!map || !el) return;

          window.LSTF_LEAFLET_REGISTRY_", js_id, " = window.LSTF_LEAFLET_REGISTRY_", js_id, " || {};

          var id = el.id || ('lstf_map_' + Object.keys(window.LSTF_LEAFLET_REGISTRY_", js_id, ").length);
          var projection = data && data.projection ? data.projection : (map.lstfProjection || 'wgs84');

          // Immutable identity of this Leaflet map instance.
          // This must not be overwritten by later PNG overlay changes.
          map.lstfMapProjection = projection;
          map.lstfProjection = projection;
          map.lstfViewIndex = data && data.viewIndex ? data.viewIndex : null;
          map.lstfShowLstf = !(data && data.visible === false);

          window.LSTF_LEAFLET_REGISTRY_", js_id, "[id] = {
            id: id,
            map: map,
            el: el,
            projection: projection,
            viewIndex: map.lstfViewIndex,
            rootId: data && data.rootId ? data.rootId : null
          };

          if (!map.lstfKeepViewHandlersAttached) {
            map.on('moveend zoomend', function() {
              try {
                if (window.LSTF_SERIES_CAPTURE_ACTIVE_", js_id, " || map.lstfProgrammaticViewChange) {
                  return;
                }

                var c = map.getCenter();
                var z = map.getZoom();

                if (c && isFinite(c.lat) && isFinite(c.lng) && isFinite(z)) {
                  map.lstfLastUserView = {
                    center: [c.lat, c.lng],
                    zoom: z,
                    projection: map.lstfMapProjection || map.lstfProjection
                  };
                }
              } catch(e) {}
            });

            map.lstfKeepViewHandlersAttached = true;
          }
        }

        function lstf_mapStableKey_", js_id, "(item, projection) {
          if (!item) return null;

          var root = item.rootId || 'root';
          var viewIndex = item.viewIndex || 'x';
          var proj = projection || item.projection || 'unknown';

          return 'lstf-map-view-v11:' + root + ':view_' + viewIndex + ':' + proj;
        }

        function lstf_readMapViewState_", js_id, "(key) {
          if (!key) return null;

          try {
            window.LSTF_MAP_VIEW_STATE = window.LSTF_MAP_VIEW_STATE || {};
            if (window.LSTF_MAP_VIEW_STATE[key]) return window.LSTF_MAP_VIEW_STATE[key];
          } catch(e) {}

          try {
            return JSON.parse(window.localStorage.getItem(key) || 'null');
          } catch(e) {
            return null;
          }
        }

        function lstf_writeMapViewState_", js_id, "(key, payload) {
          if (!key || !payload) return;

          try {
            window.LSTF_MAP_VIEW_STATE = window.LSTF_MAP_VIEW_STATE || {};
            window.LSTF_MAP_VIEW_STATE[key] = payload;
          } catch(e) {}

          try {
            window.localStorage.setItem(key, JSON.stringify(payload));
          } catch(e) {}
        }

        function lstf_captureCurrentMapView_", js_id, "(map, projection) {
          if (!map) return null;

          try {
            var c = map.getCenter();
            var z = map.getZoom();

            if (c && isFinite(c.lat) && isFinite(c.lng) && isFinite(z)) {
              return {
                projection: projection || map.lstfProjection || 'unknown',
                center: [c.lat, c.lng],
                zoom: z
              };
            }
          } catch(e) {}

          return null;
        }

        function lstf_applyMapView_", js_id, "(map, view) {
          if (!map || !view || !view.center || view.center.length !== 2) return false;

          try {
            map.lstfProgrammaticViewChange = true;
            map.setView(
              L.latLng(Number(view.center[0]), Number(view.center[1])),
              Number(view.zoom),
              {animate: false, pan: false, reset: false}
            );
            try { map.invalidateSize({pan: false}); } catch(e) {}

            window.setTimeout(function() {
              if (map) map.lstfProgrammaticViewChange = false;
            }, 500);

            return true;
          } catch(e) {
            try { map.lstfProgrammaticViewChange = false; } catch(ee) {}
            return false;
          }
        }

        function lstf_freezeAllMapViews_", js_id, "() {
          window.LSTF_LEAFLET_REGISTRY_", js_id, " = window.LSTF_LEAFLET_REGISTRY_", js_id, " || {};
          window.LSTF_SERIES_CAPTURE_ACTIVE_", js_id, " = true;

          var registry = window.LSTF_LEAFLET_REGISTRY_", js_id, ";

          Object.keys(registry).forEach(function(id) {
            var item = registry[id];
            if (!item || !item.map) return;

            var map = item.map;
            var projection = item.projection || map.lstfMapProjection || map.lstfProjection || 'unknown';
            var key = lstf_mapStableKey_", js_id, "(item, projection);
            var view = lstf_captureCurrentMapView_", js_id, "(map, projection);

            if (view) {
              item.frozenView = view;
              map.lstfFrozenView = view;
              map.lstfFreezeViewKey = key;
              lstf_writeMapViewState_", js_id, "(key, view);
            }
          });
        }

        function lstf_restoreFrozenMapViews_", js_id, "() {
          window.LSTF_LEAFLET_REGISTRY_", js_id, " = window.LSTF_LEAFLET_REGISTRY_", js_id, " || {};
          var registry = window.LSTF_LEAFLET_REGISTRY_", js_id, ";

          Object.keys(registry).forEach(function(id) {
            var item = registry[id];
            if (!item || !item.map) return;

            var map = item.map;
            var projection = item.projection || map.lstfMapProjection || map.lstfProjection || 'unknown';
            var key = map.lstfFreezeViewKey || lstf_mapStableKey_", js_id, "(item, projection);
            var view = map.lstfFrozenView || item.frozenView || lstf_readMapViewState_", js_id, "(key);

            if (view) {
              lstf_applyMapView_", js_id, "(map, view);
            }
          });
        }

        function lstf_unfreezeAllMapViews_", js_id, "() {
          lstf_restoreFrozenMapViews_", js_id, "();

          window.setTimeout(function() {
            window.LSTF_SERIES_CAPTURE_ACTIVE_", js_id, " = false;

            try {
              window.LSTF_LEAFLET_REGISTRY_", js_id, " = window.LSTF_LEAFLET_REGISTRY_", js_id, " || {};
              var registry = window.LSTF_LEAFLET_REGISTRY_", js_id, ";

              Object.keys(registry).forEach(function(id) {
                var item = registry[id];
                if (!item || !item.map) return;

                item.map.lstfProgrammaticViewChange = false;
              });
            } catch(e) {}
          }, 700);
        }

        Shiny.addCustomMessageHandler('", ns("freeze-map-views"), "', function(message) {
          lstf_freezeAllMapViews_", js_id, "();
        });

        Shiny.addCustomMessageHandler('", ns("restore-frozen-map-views"), "', function(message) {
          message = message || {};
          var delay = typeof message.delay === 'number' ? message.delay : 0;

          window.setTimeout(function() {
            lstf_restoreFrozenMapViews_", js_id, "();
          }, delay);
        });

        Shiny.addCustomMessageHandler('", ns("unfreeze-map-views"), "', function(message) {
          lstf_unfreezeAllMapViews_", js_id, "();
        });


        function lstf_boundsKey_", js_id, "(bounds) {
          if (!bounds || !bounds[0] || !bounds[1]) return '';

          return [
            Number(bounds[0][0]).toFixed(8),
            Number(bounds[0][1]).toFixed(8),
            Number(bounds[1][0]).toFixed(8),
            Number(bounds[1][1]).toFixed(8)
          ].join('|');
        }

        function lstf_restoreViewNoPan_", js_id, "(map, center, zoom) {
          try {
            if (center && typeof zoom === 'number' && isFinite(zoom)) {
              map.setView(center, zoom, {
                animate: false,
                pan: false,
                reset: false
              });
            }
          } catch(e) {}
        }

        function lstf_leafletContainerReady_", js_id, "(map) {
          try {
            if (!map || !map.getContainer) return false;

            var el = map.getContainer();
            var rect = el.getBoundingClientRect();
            var size = map.getSize();

            return !!(
              map._loaded &&
              rect &&
              rect.width > 20 &&
              rect.height > 20 &&
              size &&
              size.x > 20 &&
              size.y > 20
            );
          } catch(e) {
            return false;
          }
        }

        function lstf_forceOverlayReset_", js_id, "(map, overlay, bounds, center, zoom) {
          try { map.invalidateSize({pan: false}); } catch(e) {}

          try {
            if (overlay && bounds && typeof overlay.setBounds === 'function') {
              overlay.setBounds(bounds);
            }
          } catch(e) {}

          try {
            if (overlay && typeof overlay._reset === 'function') {
              overlay._reset();
            }
          } catch(e) {}

          lstf_restoreViewNoPan_", js_id, "(map, center, zoom);
        }

        function lstf_stabilizeOverlay_", js_id, "(map, overlay, bounds, center, zoom, projection) {
          var delays = projection === 'mercator' ? [0, 120, 360] : [0, 120, 360, 760, 1250];

          delays.forEach(function(delay) {
            window.setTimeout(function() {
              lstf_forceOverlayReset_", js_id, "(map, overlay, bounds, center, zoom);
            }, delay);
          });
        }

        function lstf_whenMapReadyForOverlay_", js_id, "(map, callback, tries) {
          tries = typeof tries === 'number' ? tries : 0;

          try {
            map.invalidateSize({pan: false});
          } catch(e) {}

          if (lstf_leafletContainerReady_", js_id, "(map) || tries >= 100) {
            window.setTimeout(callback, 120);
            return;
          }

          window.setTimeout(function() {
            lstf_whenMapReadyForOverlay_", js_id, "(map, callback, tries + 1);
          }, 80);
        }

        function lstf_addOrUpdateOverlay_", js_id, "(map, message) {
          message = message || {};

          if (!map) {
            return false;
          }

          var projection = message.targetProjection || map.lstfMapProjection || map.lstfProjection || message.projection || 'wgs84';

          // IMPORTANT:
          // Prefer the URL/bounds already selected for this concrete map instance by
          // lstf_updateAllRegisteredMaps(). Do not infer from global message state
          // unless no per-map values were provided.
          var url = message.url || lstf_urlForProjection_", js_id, "(projection, message);
          var visible = message.visible !== false;
          var rawBounds = message.bounds || lstf_boundsForProjection_", js_id, "(projection, message);

          // Absolute safety: WGS84 overlays must never receive GOES/native square
          // bounds. If WGS84 becomes square after Next/Previous, this is the most
          // important guardrail.
          if (projection === 'wgs84') {
            rawBounds = [[-90, -180], [90, 180]];
          }

          var imageBounds = lstf_asBounds_", js_id, "(rawBounds);
          var nextBoundsKey = lstf_boundsKey_", js_id, "(rawBounds);

          if (projection === 'wgs84') {
            try {
              console.log(
                'LSTF WGS84 overlay bounds/projection:',
                {
                  projection: projection,
                  mapProjection: map.lstfMapProjection,
                  rawBounds: rawBounds,
                  boundsKey: nextBoundsKey,
                  url: url
                }
              );

              if (url && String(url).toLowerCase().indexOf('wgs84') < 0) {
                console.warn('LSTF WGS84 map received a URL that does not look like a WGS84 PNG:', url);
              }
            } catch(e) {}
          }

          if (!imageBounds) {
            return false;
          }

          if (!map.getPane('pngPane')) {
            map.createPane('pngPane');
            map.getPane('pngPane').style.zIndex = 450;
          }

          if (!map.getPane('refPane')) {
            map.createPane('refPane');
            map.getPane('refPane').style.zIndex = 650;
          }

          enforceWgs84SingleWorld();

          var keepCenter = null;
          var keepZoom = null;
          var frozenView = map.lstfFrozenView || null;

          try {
            keepCenter = map.getCenter();
            keepZoom = map.getZoom();
          } catch(e) {}

          function enforceWgs84SingleWorld() {
            if (projection !== 'wgs84' && projection !== 'mercator') {
              return;
            }

            try {
              var singleWorldBounds = projection === 'mercator'
                ? L.latLngBounds(L.latLng(-85.05112878, -180), L.latLng(85.05112878, 180))
                : L.latLngBounds(L.latLng(-90, -180), L.latLng(90, 180));

              map.options.worldCopyJump = false;
              map.options.continuousWorld = false;
              map.options.maxBoundsViscosity = 1.0;
              map.setMaxBounds(singleWorldBounds);

              if (map.options && map.options.crs) {
                try { map.options.crs.wrapLng = undefined; } catch(e) {}
                try { map.options.crs.wrapLat = undefined; } catch(e) {}
              }

              map.eachLayer(function(layer) {
                try {
                  if (layer && layer.options) {
                    layer.options.noWrap = true;
                    layer.options.continuousWorld = false;
                    layer.options.worldCopyJump = false;
                  }
                } catch(e) {}
              });
            } catch(e) {}
          }

          function beginProgrammatic() {
            try {
              map.lstfProgrammaticViewChange = true;
            } catch(e) {}
          }

          function endProgrammatic(delay) {
            delay = typeof delay === 'number' ? delay : 350;

            window.setTimeout(function() {
              if (!window.LSTF_SERIES_CAPTURE_ACTIVE_", js_id, ") {
                try {
                  map.lstfProgrammaticViewChange = false;
                } catch(e) {}
              }
            }, delay);
          }

          function restoreViewSoft() {
            try {
              beginProgrammatic();

              if (frozenView && frozenView.center && frozenView.center.length === 2) {
                map.setView(
                  L.latLng(Number(frozenView.center[0]), Number(frozenView.center[1])),
                  Number(frozenView.zoom),
                  {animate: false, pan: false, reset: false}
                );
              } else if (keepCenter && typeof keepZoom === 'number' && isFinite(keepZoom)) {
                map.setView(keepCenter, keepZoom, {
                  animate: false,
                  pan: false,
                  reset: false
                });
              }
            } catch(e) {}
          }

          function clearLstfOverlayState() {
            // Clear all custom state used by previous overlay-update experiments.
            // WGS84 and GOES original must behave as if each frame were a first
            // clean imageOverlay added to an already-existing Leaflet map.
            try { map.lstfOverlayProjection = null; } catch(e) {}
            try { map.lstfOverlayBoundsKey = null; } catch(e) {}
            try { map.lstfStableOverlayGeometry = null; } catch(e) {}
            try { map.lstfStableOverlayGeometryReason = null; } catch(e) {}
            try { map.lstfStableOverlayGeometrySavedAt = null; } catch(e) {}
            try { map.lstfCurrentImageUrl = null; } catch(e) {}
            try { map.lstfSwapSeq = (map.lstfSwapSeq || 0) + 1; } catch(e) {}
          }

          // Keep map.lstfProjection/map.lstfMapProjection as the immutable map CRS identity.
          // Store the current PNG overlay projection separately.
          map.lstfOverlayActiveProjection = projection;
          map.lstfUrl = url;
          map.lstfBounds = rawBounds;
          map.lstfBoundsKey = nextBoundsKey;
          map.lstfNrow = message.nrow;
          map.lstfNcol = message.ncol;

          if (!visible || !url) {
            if (map.lstfOverlay) {
              try { map.removeLayer(map.lstfOverlay); } catch(e) {}
              map.lstfOverlay = null;
            }

            clearLstfOverlayState();
            endProgrammatic(100);
            return true;
          }

          var sameOverlayGeometry = !!(
            map.lstfOverlay &&
            map.lstfOverlayProjection === projection &&
            map.lstfOverlayBoundsKey === nextBoundsKey
          );

          function updateMercatorFast() {
            if (projection !== 'mercator') {
              return false;
            }

            if (!sameOverlayGeometry || !map.lstfOverlay || typeof map.lstfOverlay.setUrl !== 'function') {
              return false;
            }

            try {
              beginProgrammatic();

              var overlay = map.lstfOverlay;

              if (typeof overlay.once === 'function') {
                overlay.once('load', function() {
                  try { overlay.setOpacity(1); } catch(e) {}
                  restoreViewSoft();
                  endProgrammatic(250);
                });
              }

              overlay.setUrl(url);
              map.lstfCurrentImageUrl = url;
              map.lstfUrl = url;

              restoreViewSoft();
              endProgrammatic(300);

              try {
                console.log('LSTF Mercator fast setUrl overlay update:', url);
              } catch(e) {}

              return true;
            } catch(e) {
              try { map.lstfProgrammaticViewChange = false; } catch(ee) {}
              console.warn('Mercator fast overlay update failed. Falling back to hard overlay refresh.', e);
              return false;
            }
          }

          function hardRefreshOnlyImageOverlay() {
            // Main path for WGS84 and GOES original.
            //
            // Important:
            // - The Leaflet map is NOT rebuilt.
            // - The base map is NOT rebuilt.
            // - The previous LSTF overlay custom state is fully cleared.
            // - A fresh L.imageOverlay is created for this frame.
            // - No DOM geometry cache is reused.
            // - No direct <img src> swap is used.
            // - No setBounds() is called after creation.
            //
            // This intentionally mimics the behavior that works when the user changes
            // projection and comes back: a clean first overlay on a map that already
            // has the correct CRS, panes, center and zoom.
            beginProgrammatic();

            var oldOverlay = map.lstfOverlay || null;
            clearLstfOverlayState();

            // For WGS84 and GOES original, behave as much as possible like the first
            // successful overlay: remove the old LSTF overlay before creating the new one.
            // This avoids Leaflet retaining any old image-layer transform/state.
            if (oldOverlay && projection !== 'mercator') {
              try { map.removeLayer(oldOverlay); } catch(e) {}
              oldOverlay = null;
            }

            map.lstfOverlay = null;

            var overlay = null;

            try {
              overlay = L.imageOverlay(
                url,
                imageBounds,
                {
                  opacity: 0,
                  interactive: false,
                  pane: 'pngPane'
                }
              );
            } catch(e) {
              console.error('Could not create fresh LSTF imageOverlay:', projection, url, e);
              if (oldOverlay) {
                map.lstfOverlay = oldOverlay;
              }
              endProgrammatic(150);
              return false;
            }

            overlay.on('load', function() {
              try {
                window.requestAnimationFrame(function() {
                  window.requestAnimationFrame(function() {
                    try {
                      // Only restore the map view. Do not touch overlay geometry.
                      restoreViewSoft();

                      overlay.setOpacity(1);

                      map.lstfOverlay = overlay;
                      map.lstfOverlayProjection = projection;
                      map.lstfOverlayBoundsKey = nextBoundsKey;
                      map.lstfCurrentImageUrl = url;
                      map.lstfUrl = url;

                      if (oldOverlay && oldOverlay !== overlay) {
                        window.setTimeout(function() {
                          try { map.removeLayer(oldOverlay); } catch(e) {}
                        }, 80);
                      }

                      try {
                        console.log('LSTF hard-refreshed only imageOverlay:', projection, url);
                      } catch(e) {}

                      endProgrammatic(projection === 'mercator' ? 250 : 450);
                    } catch(e) {
                      console.error('Error while revealing fresh LSTF imageOverlay:', projection, url, e);
                      endProgrammatic(150);
                    }
                  });
                });
              } catch(e) {
                endProgrammatic(150);
              }
            });

            overlay.on('error', function(e) {
              console.error('Error loading fresh LSTF imageOverlay:', projection, url, e);

              try {
                if (overlay) {
                  map.removeLayer(overlay);
                }
              } catch(ee) {}

              if (oldOverlay) {
                try {
                  map.lstfOverlay = oldOverlay;
                  map.lstfOverlayProjection = projection;
                  map.lstfOverlayBoundsKey = nextBoundsKey;
                } catch(ee) {}
              }

              endProgrammatic(150);
            });

            try {
              // Add the new overlay without removing the old one yet.
              // Leaflet computes the overlay placement from the same clean path as
              // the first successful overlay.
              overlay.addTo(map);
              restoreViewSoft();
            } catch(e) {
              console.error('Could not add fresh LSTF imageOverlay:', projection, url, e);

              try {
                if (overlay) {
                  map.removeLayer(overlay);
                }
              } catch(ee) {}

              if (oldOverlay) {
                map.lstfOverlay = oldOverlay;
              }

              endProgrammatic(150);
              return false;
            }

            return true;
          }

          if (updateMercatorFast()) {
            return true;
          }

          // WGS84 and GOES original, plus Mercator fallback.
          return hardRefreshOnlyImageOverlay();
        }



        function lstf_updateAllRegisteredMaps_", js_id, "(message) {
          window.LSTF_LEAFLET_REGISTRY_", js_id, " = window.LSTF_LEAFLET_REGISTRY_", js_id, " || {};
          var registry = window.LSTF_LEAFLET_REGISTRY_", js_id, ";

          Object.keys(registry).forEach(function(id) {
            var item = registry[id];

            if (!item || !item.map) return;

            var map = item.map;
            var projection = item.projection || map.lstfMapProjection || map.lstfProjection || message.projection || 'wgs84';

            // Re-lock the map identity before each overlay update.
            // If any previous path accidentally changed map.lstfProjection, this brings
            // WGS84 back to the real WGS84 map mode before choosing bounds/URL.
            try {
              map.lstfMapProjection = projection;
              map.lstfProjection = projection;
            } catch(e) {}
            if (message.forceLeafletRebuild === true) {
              // Explicit fallback only. Normal image changes must update the overlay
              // without reconstructing the Leaflet widget.
              return;
            }

            var forcedUrl = null;
            var forcedBounds = null;

            try {
              forcedUrl = (message.urls && message.urls[projection]) ? message.urls[projection] : null;
            } catch(e) {
              forcedUrl = null;
            }

            if (!forcedUrl && message.projection === projection && message.url) {
              forcedUrl = message.url;
            }

            try {
              forcedBounds = (message.boundsByProjection && message.boundsByProjection[projection]) ? message.boundsByProjection[projection] : null;
            } catch(e) {
              forcedBounds = null;
            }

            if (!forcedBounds && message.projection === projection && message.bounds) {
              forcedBounds = message.bounds;
            }

            // Hard projection-specific fallbacks. WGS84 is intentionally fixed to
            // a 2:1 world extent; GOES uses native rows/cols; Mercator uses WebMercator extent.
            if (projection === 'wgs84') {
              forcedBounds = [[-90, -180], [90, 180]];
            } else if (projection === 'goes') {
              forcedBounds = [[0, 0], [message.nrow || 5424, message.ncol || 5424]];
            } else if (projection === 'mercator') {
              forcedBounds = [[-85.05112878, -180], [85.05112878, 180]];
            }

            var msg = Object.assign({}, message, {
              targetProjection: projection,
              projection: projection,
              url: forcedUrl,
              bounds: forcedBounds,
              visible: message.visible !== false && map.lstfShowLstf !== false
            });

            try {
              if (projection === 'wgs84') {
                console.log('LSTF WGS84 explicit update:', {
                  id: id,
                  projection: projection,
                  url: forcedUrl,
                  bounds: forcedBounds
                });
              }
              lstf_addOrUpdateOverlay_", js_id, "(map, msg);
            } catch(e) {
              console.error('Could not update registered LSTF map:', id, e);
            }
          });
        }

        window.addEventListener('resize', function() {
          window.setTimeout(lstf_invalidateMapSize_", js_id, ", 120);
        });

        document.addEventListener('DOMContentLoaded', function() {
          window.setTimeout(lstf_invalidateMapSize_", js_id, ", 400);
        });

        Shiny.addCustomMessageHandler('", ns("invalidate-all-maps"), "', function(message) {
          message = message || {};
          var delay = typeof message.delay === 'number' ? message.delay : 80;

          window.setTimeout(function() {
            try {
              window.LSTF_LEAFLET_REGISTRY_", js_id, " = window.LSTF_LEAFLET_REGISTRY_", js_id, " || {};
              var registry = window.LSTF_LEAFLET_REGISTRY_", js_id, ";

              Object.keys(registry).forEach(function(id) {
                var item = registry[id];
                if (item && item.map) {
                  try { item.map.invalidateSize({pan: false}); } catch(e) {}
                }
              });
            } catch(e) {}
          }, delay);
        });

        Shiny.addCustomMessageHandler('", ns("clear-map-view-state"), "', function(message) {
          try {
            window.LSTF_MAP_VIEW_STATE = {};
          } catch(e) {}
        });

        Shiny.addCustomMessageHandler('", ns("workspace-reset-fix"), "', function(message) {
          message = message || {};
          var root = document.getElementById(message.rootId || '", ns("lstf_free_workspace_root"), "');

          if (!root) {
            return;
          }

          var win = root.querySelector(\".lstf-free-window[data-instance='1']\");

          if (win) {
            win.classList.add('lstf-window-maximized');
            win.classList.add('active');

            var maxBtn = win.querySelector('.lstf-free-maximize');
            if (maxBtn) {
              maxBtn.textContent = '▣';
            }

            // Force clean geometry. This is intentionally repeated because Leaflet
            // may need one or two animation frames after Shiny reinserts the widget.
            [40, 120, 260, 520, 900, 1400].forEach(function(delay) {
              window.setTimeout(function() {
                try {
                  win.classList.add('lstf-window-maximized');
                  win.style.left = '';
                  win.style.top = '';
                  win.style.width = '';
                  win.style.height = '';
                } catch(e) {}

                try {
                  if (typeof HTMLWidgets !== 'undefined') {
                    win.querySelectorAll('.leaflet.html-widget-output, .html-widget-output').forEach(function(node) {
                      if (!node.id) return;
                      var widget = HTMLWidgets.find('#' + node.id);
                      if (widget && widget.getMap) {
                        var map = widget.getMap();

                        if (map) {
                          try { map.invalidateSize({pan: false}); } catch(e) {}

                          if (map.lstfMapProjection === 'wgs84' || map.lstfProjection === 'wgs84') {
                            try {
                              map.setMaxBounds(L.latLngBounds(L.latLng(-90, -180), L.latLng(90, 180)));
                              map.setView(L.latLng(0, 0), 1, {animate: false, pan: false, reset: false});
                            } catch(e) {}
                          }
                        }
                      }
                    });
                  }
                } catch(e) {}
              }, delay);
            });
          }

          try {
            window.setTimeout(function() {
              var refresh = new Event('resize');
              window.dispatchEvent(refresh);
            }, 160);
          } catch(e) {}
        });

        Shiny.addCustomMessageHandler('", ns("reload-lstf"), "', function(message) {
          message = message || {};

          // Update all free-workspace Leaflet maps by replacing only the PNG overlay.
          // This intentionally does NOT rebuild Leaflet widgets and does NOT reset center/zoom.
          lstf_updateAllRegisteredMaps_", js_id, "(message);

          // Backward compatibility for the old single-map widget, if present.
          var widget = HTMLWidgets.find('#", ns("map"), "');

          if (widget) {
            var map = widget.getMap();

            if (map && message.forceLeafletRebuild !== true) {
              lstf_addOrUpdateOverlay_", js_id, "(map, message);
            }
          }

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

        Shiny.addCustomMessageHandler('", ns("set-capture-classes"), "', function(message) {
          var app = document.getElementById(message.appId);
          if (!app) {
            return;
          }

          app.classList.toggle('lstf-hide-instance-cards', !!message.hideCards);
          app.classList.toggle('lstf-hide-window-bars', !!message.hideTitlebars);

          window.setTimeout(function() {
            try { lstf_invalidateMapSize_", js_id, "(); } catch(e) {}
          }, 120);
        });

        function lstf_scrollConsoleToBottom_", js_id, "(node) {
          if (!node) return;

          try {
            node.scrollTop = node.scrollHeight;
          } catch(e) {}

          try {
            if (node.parentElement) {
              node.parentElement.scrollTop = node.parentElement.scrollHeight;
            }
          } catch(e) {}
        }

        function lstf_attachConsoleAutoScroll_", js_id, "(id) {
          var el = lstf_getEl_", js_id, "(id);
          if (!el || el.dataset.lstfAutoScrollAttached === '1') return;

          el.dataset.lstfAutoScrollAttached = '1';

          var target = el;
          var scroller = el.parentElement || el;

          try {
            var observer = new MutationObserver(function() {
              window.setTimeout(function() {
                lstf_scrollConsoleToBottom_", js_id, "(target);
                lstf_scrollConsoleToBottom_", js_id, "(scroller);
              }, 0);
            });

            observer.observe(target, {
              childList: true,
              characterData: true,
              subtree: true
            });
          } catch(e) {}

          window.setTimeout(function() {
            lstf_scrollConsoleToBottom_", js_id, "(target);
            lstf_scrollConsoleToBottom_", js_id, "(scroller);
          }, 120);
        }

        function lstf_clamp_", js_id, "(value, min, max) {
          return Math.max(min, Math.min(max, value));
        }

        function lstf_makePanelDraggable_", js_id, "(panelId) {
          var panel = lstf_getEl_", js_id, "(panelId);
          if (!panel || panel.dataset.lstfPanelDraggable === '1') return;

          var header = panel.querySelector('.lstf-time-file-panel-header');
          if (!header) return;

          panel.dataset.lstfPanelDraggable = '1';

          header.addEventListener('mousedown', function(ev) {
            if (ev.button !== 0) return;
            if (ev.target && ev.target.closest && ev.target.closest('button, input, select, textarea, a')) return;

            ev.preventDefault();

            var rect = panel.getBoundingClientRect();
            var parent = panel.parentElement || document.body;
            var parentRect = parent.getBoundingClientRect();

            panel.classList.add('dragging');
            panel.style.left = (rect.left - parentRect.left) + 'px';
            panel.style.top = (rect.top - parentRect.top) + 'px';
            panel.style.transform = 'none';
            panel.style.right = 'auto';
            panel.style.bottom = 'auto';

            var startX = ev.clientX;
            var startY = ev.clientY;
            var startLeft = rect.left - parentRect.left;
            var startTop = rect.top - parentRect.top;

            function onMove(moveEv) {
              var width = panel.offsetWidth;
              var height = panel.offsetHeight;
              var maxLeft = Math.max(0, parent.clientWidth - width);
              var maxTop = Math.max(0, parent.clientHeight - height);

              var nextLeft = lstf_clamp_", js_id, "(startLeft + moveEv.clientX - startX, 0, maxLeft);
              var nextTop = lstf_clamp_", js_id, "(startTop + moveEv.clientY - startY, 0, maxTop);

              panel.style.left = nextLeft + 'px';
              panel.style.top = nextTop + 'px';
            }

            function onUp() {
              panel.classList.remove('dragging');
              document.removeEventListener('mousemove', onMove);
              document.removeEventListener('mouseup', onUp);
            }

            document.addEventListener('mousemove', onMove);
            document.addEventListener('mouseup', onUp);
          });
        }

        function lstf_updateTimeFileFocus_", js_id, "() {
          var app = lstf_getEl_", js_id, "('", ns("goes_lstf_app"), "');
          var panel = lstf_getEl_", js_id, "('", ns("time_file_selection_panel"), "');

          if (!app || !panel) {
            return;
          }

          app.classList.toggle('lstf-time-file-focus-active', panel.classList.contains('open'));
        }

        function lstf_installTimeFileFocusObserver_", js_id, "() {
          var panel = lstf_getEl_", js_id, "('", ns("time_file_selection_panel"), "');

          if (!panel || panel.dataset.lstfFocusObserverAttached === '1') {
            lstf_updateTimeFileFocus_", js_id, "();
            return;
          }

          panel.dataset.lstfFocusObserverAttached = '1';

          try {
            var observer = new MutationObserver(function() {
              lstf_updateTimeFileFocus_", js_id, "();
            });

            observer.observe(panel, {
              attributes: true,
              attributeFilter: ['class']
            });
          } catch(e) {}

          lstf_updateTimeFileFocus_", js_id, "();
        }

        function lstf_attachMovablePanels_", js_id, "() {
          lstf_makePanelDraggable_", js_id, "('", ns("time_file_selection_panel"), "');
          lstf_makePanelDraggable_", js_id, "('", ns("file_actions_panel"), "');
          lstf_installTimeFileFocusObserver_", js_id, "();
        }

        window.setInterval(function() {
          lstf_attachMovablePanels_", js_id, "();
        }, 750);

        window.setTimeout(function() {
          lstf_attachMovablePanels_", js_id, "();
        }, 250);

        window.setInterval(function() {
          lstf_attachConsoleAutoScroll_", js_id, "('", ns("lstf_status"), "');
          lstf_attachConsoleAutoScroll_", js_id, "('", ns("lstf_status_inline"), "');
        }, 750);

        Shiny.addCustomMessageHandler('", ns("close-time-file-panel"), "', function(message) {
          var panel = lstf_getEl_", js_id, "('", ns("time_file_selection_panel"), "');

          if (panel) {
            panel.classList.remove('open');
          }

          lstf_updateTimeFileFocus_", js_id, "();

          window.setTimeout(function() {
            try { lstf_invalidateMapSize_", js_id, "(); } catch(e) {}
          }, 120);

          window.setTimeout(function() {
            try { lstf_invalidateMapSize_", js_id, "(); } catch(e) {}
          }, 320);
        });


        Shiny.addCustomMessageHandler('", ns("update-status-live"), "', function(message) {
          var ids = ['", ns("lstf_status"), "', '", ns("lstf_status_inline"), "'];

          ids.forEach(function(id) {
            var el = lstf_getEl_", js_id, "(id);

            if (el) {
              el.textContent = message.text;
              lstf_scrollConsoleToBottom_", js_id, "(el);
            }
          });

          var inlineScroller = lstf_getEl_", js_id, "('", ns("lstf_status_inline_scroll"), "');

          if (inlineScroller) {
            lstf_scrollConsoleToBottom_", js_id, "(inlineScroller);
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
                "Workspace"
              ),
              div(
                class = "lstf-global-map-more-wrap",
                tags$button(
                  class = "toolbar-btn left-panel-btn lstf-global-map-more-btn",
                  type = "button",
                  onclick = paste0("lstf_toggleFloatingMenu_", js_id, "('", ns("global_map_options_menu"), "')"),
                  "Global map options"
                ),
                div(
                  id = ns("global_map_options_menu"),
                  class = "lstf-global-map-more-popover",
                  div(class = "lstf-global-map-more-title", "Global map options"),
                  checkboxInput(
                    inputId = ns("hide_instance_cards"),
                    label = "Hide instance option cards",
                    value = FALSE
                  ),
                  checkboxInput(
                    inputId = ns("hide_instance_titlebars"),
                    label = "Hide instance title bars and buttons",
                    value = FALSE
                  ),
                  tags$hr(),
                  checkboxInput(
                    inputId = ns("coordinate_maps"),
                    label = "Coordinate maps",
                    value = FALSE
                  ),
                  div(
                    class = "small-note",
                    "When enabled, these global options control all map instances. When disabled, each map uses its own controls."
                  ),
                  tags$hr(),
                  checkboxInput(
                    inputId = ns("show_lstf"),
                    label = "Show LSTF overlay",
                    value = TRUE
                  ),
                  selectInput(
                    inputId = ns("global_wgs84_base_map"),
                    label = "WGS84 base map",
                    choices = BASE_MAPS_BY_PROJECTION[["wgs84"]],
                    selected = default_base_for_projection("wgs84"),
                    width = "100%",
                    selectize = FALSE
                  ),
                  selectInput(
                    inputId = ns("global_mercator_base_map"),
                    label = "Mercator base map",
                    choices = BASE_MAPS_BY_PROJECTION[["mercator"]],
                    selected = default_base_for_projection("mercator"),
                    width = "100%",
                    selectize = FALSE
                  ),
                  checkboxInput(
                    inputId = ns("global_show_countries"),
                    label = "International borders",
                    value = FALSE
                  ),
                  checkboxGroupInput(
                    inputId = ns("reference_layers"),
                    label = "More layers",
                    choices = c(
                      "Administrative borders" = "admin1",
                      "Capitals" = "capitals"
                    ),
                    selected = character()
                  )
                )
              )
            ),
            div(
              class = "lstf-toolbar-center",
              tags$button(
                class = "toolbar-btn",
                type = "button",
                onclick = paste0("document.getElementById('", ns("time_file_selection_panel"), "').classList.toggle('open');"),
                "Time / files"
              ),
              tags$button(
                class = "toolbar-btn",
                type = "button",
                onclick = paste0("document.getElementById('", ns("file_actions_panel"), "').classList.toggle('open');"),
                "File actions"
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
                span("Free workspace"),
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
                  "Free workspace mode: add independent visual instances, move them, resize them, close them, or maximize one temporarily. Processing remains global and is reused by all instances."
                ),
                tags$hr(),
                div(
                  class = "lstf-layout-size-grid",
                  actionButton(
                    inputId = ns("workspace_add_map"),
                    label = "Add map",
                    class = "toolbar-btn left-panel-btn"
                  ),
                  actionButton(
                    inputId = ns("workspace_add_info"),
                    label = "Add info",
                    class = "toolbar-btn left-panel-btn"
                  ),
                  actionButton(
                    inputId = ns("workspace_add_selection_info"),
                    label = "Add selection info",
                    class = "toolbar-btn left-panel-btn"
                  ),
                  actionButton(
                    inputId = ns("workspace_add_logos"),
                    label = "Add logos",
                    class = "toolbar-btn left-panel-btn"
                  ),
                  actionButton(
                    inputId = ns("workspace_add_plotly"),
                    label = "Add plotly",
                    class = "toolbar-btn left-panel-btn"
                  ),
                  actionButton(
                    inputId = ns("workspace_add_temperature_series"),
                    label = "Add temperature series",
                    class = "toolbar-btn left-panel-btn"
                  )
                ),
                tags$hr(),
                actionButton(
                  inputId = ns("workspace_clear"),
                  label = "Reset workspace",
                  class = "toolbar-btn right-panel-btn"
                ),
                tags$hr(),
                div(
                  class = "small-note",
                  "Each instance has its own controls inside the window. Changing one instance should not rebuild the others. Use the window title bar to move it, the bottom-right corner to resize it, □ to maximize/restore, and × to close."
                ),
                tags$hr(),
                div(
                  class = "small-note",
                  "Future option: save/load this workspace as YAML, including position, size, type, projection, base map, opacity, and information card options."
                ),
                uiOutput(ns("layout_cells_config_ui"))
              )
            ),

            div(id = ns("panel_base"), style = "display:none;"),
            div(id = ns("panel_layers"), style = "display:none;"),

            div(
              id = ns("map_workspace_capture"),
              class = "lstf-map-host lstf-free-workspace-host",
              uiOutput(ns("scene_header_info_ui")),
              div(
                id = ns("lstf_free_workspace_root"),
                class = "lstf-free-workspace-root",
                div(
                  id = ns("lstf_free_empty_state"),
                  class = "lstf-free-empty-state",
                  "No instances yet. Open Workspace and use Add map, Add selection info, Add info, Add logos, Add plotly, or Add temperature series."
                )
              ),
              uiOutput(ns("scene_footer_logos_ui")),
              tags$script(HTML(
                gsub(
                  "__CLOSE_INPUT_ID__",
                  ns("workspace_close_instance"),
                  gsub(
                    "__ROOT_ID__",
                    ns("lstf_free_workspace_root"),
                    "
              (function() {
                var rootId = '__ROOT_ID__';
                var closeInputId = '__CLOSE_INPUT_ID__';

                function clamp(v, min, max) {
                  return Math.max(min, Math.min(max, v));
                }

                function getRoot() {
                  return document.getElementById(rootId);
                }

                function storageKey(root, el) {
                  return 'lstf-free-window-v7:' + root.id + ':' + (el.getAttribute('data-instance') || 'x');
                }

                function defaultNumber(el, name, fallback) {
                  var x = parseFloat(el.getAttribute(name));
                  return isFinite(x) ? x : fallback;
                }

                function nextZ(root) {
                  var z = parseInt(root.getAttribute('data-lstf-top-z') || '800', 10);
                  if (!isFinite(z) || z < 800) z = 800;
                  z = z + 1;
                  root.setAttribute('data-lstf-top-z', String(z));
                  return z;
                }

                function saveLayout(root, el) {
                  if (!root || !el || el.classList.contains('lstf-window-maximized')) return;
                  try {
                    window.localStorage.setItem(storageKey(root, el), JSON.stringify({
                      left: parseFloat(el.style.left) || el.offsetLeft || defaultNumber(el, 'data-default-left', 18),
                      top: parseFloat(el.style.top) || el.offsetTop || defaultNumber(el, 'data-default-top', 18),
                      width: parseFloat(el.style.width) || el.offsetWidth || defaultNumber(el, 'data-default-width', 500),
                      height: parseFloat(el.style.height) || el.offsetHeight || defaultNumber(el, 'data-default-height', 340)
                    }));
                  } catch(e) {}
                }

                function loadLayout(root, el) {
                  var d = {
                    left: defaultNumber(el, 'data-default-left', 18),
                    top: defaultNumber(el, 'data-default-top', 18),
                    width: defaultNumber(el, 'data-default-width', 500),
                    height: defaultNumber(el, 'data-default-height', 340)
                  };

                  var instanceId = el.getAttribute('data-instance') || '';

                  // Instance 001 is the default main WGS84 map and should always
                  // start maximized, regardless of any older saved size.
                  if (instanceId !== '1') {
                    try {
                      var saved = JSON.parse(window.localStorage.getItem(storageKey(root, el)) || 'null');
                      if (saved && isFinite(saved.left) && isFinite(saved.top) && isFinite(saved.width) && isFinite(saved.height)) {
                        d = saved;
                      }
                    } catch(e) {}
                  }

                  el.style.left = Math.max(0, d.left) + 'px';
                  el.style.top = Math.max(0, d.top) + 'px';
                  el.style.width = Math.max(240, d.width) + 'px';
                  el.style.height = Math.max(170, d.height) + 'px';
                }

                function bringToFront(root, el) {
                  if (!root || !el) return;
                  root.querySelectorAll('.lstf-free-window').forEach(function(w) {
                    if (w !== el) {
                      w.classList.remove('active');
                      if (!w.classList.contains('lstf-window-maximized')) {
                        w.style.zIndex = w.getAttribute('data-z-index') || 10;
                      }
                    }
                  });
                  el.classList.add('active');
                  el.style.zIndex = String(nextZ(root));
                }

                function invalidateMaps(el) {
                  [50, 180, 420].forEach(function(delay) {
                    window.setTimeout(function() {
                      if (typeof HTMLWidgets === 'undefined') return;
                      el.querySelectorAll('.leaflet.html-widget-output, .html-widget-output').forEach(function(node) {
                        if (!node.id) return;
                        var widget = HTMLWidgets.find('#' + node.id);
                        if (widget && widget.getMap) {
                          try { widget.getMap().invalidateSize({pan:false}); } catch(e) {}
                        }
                      });
                    }, delay);
                  });
                }


                function logoStorageKey(root, logo) {
                  var win = logo.closest('.lstf-free-window');
                  var instanceId = win ? (win.getAttribute('data-instance') || 'x') : 'x';
                  return 'lstf-logo-object-v1:' + root.id + ':' + instanceId + ':' + (logo.getAttribute('data-logo-id') || 'logo');
                }

                function saveLogoLayout(root, logo) {
                  if (!root || !logo) return;
                  try {
                    window.localStorage.setItem(logoStorageKey(root, logo), JSON.stringify({
                      left: parseFloat(logo.style.left) || logo.offsetLeft || defaultNumber(logo, 'data-default-left', 12),
                      top: parseFloat(logo.style.top) || logo.offsetTop || defaultNumber(logo, 'data-default-top', 12),
                      width: parseFloat(logo.style.width) || logo.offsetWidth || defaultNumber(logo, 'data-default-width', 120),
                      height: parseFloat(logo.style.height) || logo.offsetHeight || defaultNumber(logo, 'data-default-height', 70)
                    }));
                  } catch(e) {}
                }

                function loadLogoLayout(root, logo) {
                  var d = {
                    left: defaultNumber(logo, 'data-default-left', 12),
                    top: defaultNumber(logo, 'data-default-top', 12),
                    width: defaultNumber(logo, 'data-default-width', 120),
                    height: defaultNumber(logo, 'data-default-height', 70)
                  };

                  try {
                    var saved = JSON.parse(window.localStorage.getItem(logoStorageKey(root, logo)) || 'null');
                    if (saved && isFinite(saved.left) && isFinite(saved.top) && isFinite(saved.width) && isFinite(saved.height)) {
                      d = saved;
                    }
                  } catch(e) {}

                  logo.style.left = Math.max(0, d.left) + 'px';
                  logo.style.top = Math.max(0, d.top) + 'px';
                  logo.style.width = Math.max(32, d.width) + 'px';
                  logo.style.height = Math.max(24, d.height) + 'px';
                }

                function initLogoObject(root, logo) {
                  if (!root || !logo || logo.dataset.lstfLogoReadyV1 === '1') return;
                  logo.dataset.lstfLogoReadyV1 = '1';
                  loadLogoLayout(root, logo);

                  var handle = logo.querySelector('.lstf-logo-object-resize');
                  var resizeTimer = null;

                  logo.addEventListener('pointerdown', function(ev) {
                    var canvas = logo.closest('.lstf-logo-canvas');
                    if (canvas) {
                      canvas.querySelectorAll('.lstf-logo-object').forEach(function(x) { x.classList.remove('active'); });
                    }
                    logo.classList.add('active');
                  });

                  if (typeof ResizeObserver !== 'undefined') {
                    var ro = new ResizeObserver(function() {
                      window.clearTimeout(resizeTimer);
                      resizeTimer = window.setTimeout(function() { saveLogoLayout(root, logo); }, 120);
                    });
                    try { ro.observe(logo); } catch(e) {}
                  }

                  logo.addEventListener('pointerdown', function(ev) {
                    if (ev.button !== undefined && ev.button !== 0) return;
                    if (ev.target && ev.target.closest && ev.target.closest('.lstf-logo-object-resize')) return;
                    ev.preventDefault();
                    ev.stopPropagation();

                    var canvas = logo.closest('.lstf-logo-canvas');
                    if (!canvas) return;
                    var canvasRect = canvas.getBoundingClientRect();
                    var logoRect = logo.getBoundingClientRect();
                    var offsetX = ev.clientX - logoRect.left;
                    var offsetY = ev.clientY - logoRect.top;

                    function move(moveEv) {
                      var maxLeft = Math.max(0, canvas.clientWidth - logo.offsetWidth);
                      var maxTop = Math.max(0, canvas.clientHeight - logo.offsetHeight);
                      logo.style.left = clamp(moveEv.clientX - canvasRect.left - offsetX, 0, maxLeft) + 'px';
                      logo.style.top = clamp(moveEv.clientY - canvasRect.top - offsetY, 0, maxTop) + 'px';
                    }

                    function up() {
                      document.removeEventListener('pointermove', move);
                      document.removeEventListener('pointerup', up);
                      saveLogoLayout(root, logo);
                    }

                    document.addEventListener('pointermove', move);
                    document.addEventListener('pointerup', up, {once: true});
                  });

                  if (handle) {
                    handle.addEventListener('pointerdown', function(ev) {
                      if (ev.button !== undefined && ev.button !== 0) return;
                      ev.preventDefault();
                      ev.stopPropagation();
                      logo.classList.add('active');

                      var canvas = logo.closest('.lstf-logo-canvas');
                      if (!canvas) return;
                      var startX = ev.clientX;
                      var startY = ev.clientY;
                      var startW = logo.offsetWidth;
                      var startH = logo.offsetHeight;

                      function move(moveEv) {
                        var maxW = Math.max(32, canvas.clientWidth - logo.offsetLeft);
                        var maxH = Math.max(24, canvas.clientHeight - logo.offsetTop);
                        logo.style.width = clamp(startW + moveEv.clientX - startX, 32, maxW) + 'px';
                        logo.style.height = clamp(startH + moveEv.clientY - startY, 24, maxH) + 'px';
                      }

                      function up() {
                        document.removeEventListener('pointermove', move);
                        document.removeEventListener('pointerup', up);
                        saveLogoLayout(root, logo);
                      }

                      document.addEventListener('pointermove', move);
                      document.addEventListener('pointerup', up, {once: true});
                    });
                  }
                }

                function initLogoObjects(root) {
                  if (!root) return;
                  root.querySelectorAll('.lstf-logo-object').forEach(function(logo) {
                    initLogoObject(root, logo);
                  });
                }

                function updateEmptyState(root) {
                  if (!root) return;
                  var empty = root.querySelector('.lstf-free-empty-state');
                  if (!empty) return;
                  var hasWindows = root.querySelectorAll('.lstf-free-window').length > 0;
                  empty.style.display = hasWindows ? 'none' : 'flex';
                }

                function initWindow(root, el) {
                  if (!root || !el || el.dataset.lstfFreeReadyV7 === '1') return;
                  el.dataset.lstfFreeReadyV7 = '1';
                  loadLayout(root, el);

                  var initialMaxBtn = el.querySelector('.lstf-free-maximize');
                  if (initialMaxBtn && el.classList.contains('lstf-window-maximized')) {
                    initialMaxBtn.textContent = '▣';
                  }

                  // Newly inserted instances must always appear above existing windows,
                  // even if another instance is currently maximized.
                  bringToFront(root, el);

                  var bar = el.querySelector('.lstf-free-window-titlebar');
                  var handle = el.querySelector('.lstf-free-window-resize');
                  var closeBtn = el.querySelector('.lstf-free-close');
                  var maxBtn = el.querySelector('.lstf-free-maximize');
                  var resizeTimer = null;

                  el.addEventListener('pointerdown', function() {
                    bringToFront(root, el);
                  });

                  if (typeof ResizeObserver !== 'undefined') {
                    var ro = new ResizeObserver(function() {
                      if (el.classList.contains('lstf-window-maximized')) return;
                      window.clearTimeout(resizeTimer);
                      resizeTimer = window.setTimeout(function() {
                        saveLayout(root, el);
                        invalidateMaps(el);
                      }, 140);
                    });
                    try { ro.observe(el); } catch(e) {}
                  }

                  if (closeBtn) {
                    closeBtn.addEventListener('click', function(ev) {
                      ev.preventDefault();
                      ev.stopPropagation();
                      saveLayout(root, el);
                      if (window.Shiny) {
                        Shiny.setInputValue(closeInputId, {id: el.getAttribute('data-instance'), nonce: Math.random()}, {priority: 'event'});
                      }
                    });
                  }

                  if (maxBtn) {
                    maxBtn.addEventListener('click', function(ev) {
                      ev.preventDefault();
                      ev.stopPropagation();
                      bringToFront(root, el);
                      if (!el.classList.contains('lstf-window-maximized')) {
                        saveLayout(root, el);
                      }
                      el.classList.toggle('lstf-window-maximized');
                      maxBtn.textContent = el.classList.contains('lstf-window-maximized') ? '▣' : '□';
                      invalidateMaps(el);
                    });
                  }

                  if (bar) {
                    bar.addEventListener('pointerdown', function(ev) {
                      if (ev.button !== undefined && ev.button !== 0) return;
                      if (ev.target && ev.target.closest && ev.target.closest('.lstf-free-window-btn')) return;
                      if (el.classList.contains('lstf-window-maximized')) return;
                      ev.preventDefault();
                      ev.stopPropagation();
                      bringToFront(root, el);

                      var rootRect = root.getBoundingClientRect();
                      var elRect = el.getBoundingClientRect();
                      var offsetX = ev.clientX - elRect.left;
                      var offsetY = ev.clientY - elRect.top;

                      function move(moveEv) {
                        var maxLeft = Math.max(0, root.clientWidth - el.offsetWidth);
                        var maxTop = Math.max(0, root.clientHeight - el.offsetHeight);
                        el.style.left = clamp(moveEv.clientX - rootRect.left - offsetX, 0, maxLeft) + 'px';
                        el.style.top = clamp(moveEv.clientY - rootRect.top - offsetY, 0, maxTop) + 'px';
                      }

                      function up() {
                        document.removeEventListener('pointermove', move);
                        document.removeEventListener('pointerup', up);
                        saveLayout(root, el);
                        invalidateMaps(el);
                      }

                      document.addEventListener('pointermove', move);
                      document.addEventListener('pointerup', up, {once: true});
                    });
                  }

                  if (handle) {
                    handle.addEventListener('pointerdown', function(ev) {
                      if (ev.button !== undefined && ev.button !== 0) return;
                      if (el.classList.contains('lstf-window-maximized')) return;
                      ev.preventDefault();
                      ev.stopPropagation();
                      bringToFront(root, el);

                      var startX = ev.clientX;
                      var startY = ev.clientY;
                      var startW = el.offsetWidth;
                      var startH = el.offsetHeight;

                      function move(moveEv) {
                        var maxW = Math.max(240, root.clientWidth - el.offsetLeft);
                        var maxH = Math.max(170, root.clientHeight - el.offsetTop);
                        el.style.width = clamp(startW + moveEv.clientX - startX, 240, maxW) + 'px';
                        el.style.height = clamp(startH + moveEv.clientY - startY, 170, maxH) + 'px';
                        window.clearTimeout(resizeTimer);
                        resizeTimer = window.setTimeout(function() { invalidateMaps(el); }, 40);
                      }

                      function up() {
                        document.removeEventListener('pointermove', move);
                        document.removeEventListener('pointerup', up);
                        saveLayout(root, el);
                        invalidateMaps(el);
                      }

                      document.addEventListener('pointermove', move);
                      document.addEventListener('pointerup', up, {once: true});
                    });
                  }

                  invalidateMaps(el);
                }

                function initAll() {
                  var root = getRoot();
                  if (!root) return;
                  root.querySelectorAll('.lstf-free-window').forEach(function(el) {
                    initWindow(root, el);
                  });
                  initLogoObjects(root);
                  updateEmptyState(root);
                }

                if (!window.__lstfFreeWorkspaceV7) {
                  window.__lstfFreeWorkspaceV7 = {};
                }

                if (!window.__lstfFreeWorkspaceV7[rootId]) {
                  window.__lstfFreeWorkspaceV7[rootId] = true;

                  var tryInstall = function() {
                    var root = getRoot();
                    if (!root) {
                      window.setTimeout(tryInstall, 120);
                      return;
                    }

                    var observer = new MutationObserver(function() {
                      initAll();
                    });
                    try { observer.observe(root, {childList: true, subtree: true}); } catch(e) {}
                    initAll();
                  };

                  tryInstall();

                  if (window.Shiny && Shiny.addCustomMessageHandler) {
                    Shiny.addCustomMessageHandler('lstf-free-workspace-refresh', function(message) {
                      if (message && message.rootId && message.rootId !== rootId) return;
                      initAll();
                    });
                  }
                } else {
                  initAll();
                }
              })();
            ",
                    fixed = TRUE
                  ),
                  fixed = TRUE
                )
              ))          ),

            div(
              id = ns("panel_process"),
              class = "lstf-side-panel lstf-right-panel",
              div(
                class = "panel-header",
                span("Processing log"),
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
                  "This panel now shows only the processing step-by-step log. File/time selection and candidate navigation are always visible in the bottom selection card."
                ),
                tags$hr(),
                strong("Status:"),
                verbatimTextOutput(ns("lstf_status"))
              )
            ),
            div(
              id = ns("panel_stats"),
              class = "lstf-side-panel lstf-right-panel",
              div(
                class = "panel-header",
                span("LST statistics"),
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
                strong("Workspace screenshot"),
                div(
                  class = "small-note",
                  "This captures only the visual workspace where map, information, logo and Plotly instances are placed. It does not include the top toolbar or the side panels."
                ),
                br(),
                tags$button(
                  id = ns("take_screenshot"),
                  type = "button",
                  onclick = paste0("lstf_captureMapScreenshot_", js_id, "();"),
                  "Capture workspace and download PNG"
                ),
                div(
                  style = "display:none;",
                  downloadButton(
                    outputId = ns("download_map_screenshot"),
                    label = "Download screenshot"
                  )
                ),
                tags$hr(),
                div(
                  class = "lstf-series-card",
                  strong("PNG export - temporal series"),
                  div(
                    class = "small-note",
                    "This uses the already processed candidate files, updates the current visual selection, waits 5 seconds, captures one PNG frame per file, and stores the frames in a temporary folder. The upper metadata card and lower institutional logos card are included in each PNG."
                  ),
                  selectInput(
                    inputId = ns("png_capture_scale"),
                    label = "PNG quality / scale",
                    choices = c(
                      "1x - Normal" = "1",
                      "2x - High" = "2",
                      "3x - Very high" = "3",
                      "4x - Ultra" = "4"
                    ),
                    selected = "2",
                    width = "100%"
                  ),
                  div(
                    class = "small-note",
                    "Scale increases PNG resolution without changing the visual layout. Higher values generate larger files and use more memory."
                  ),
                  div(
                    class = "lstf-series-grid",
                    actionButton(
                      inputId = ns("capture_series_frames"),
                      label = "Capture all candidates"
                    ),
                    actionButton(
                      inputId = ns("stop_capture_series"),
                      label = "Stop"
                    ),
                    downloadButton(
                      outputId = ns("download_series_frames_zip"),
                      label = "Download frames ZIP"
                    )
                  ),
                  uiOutput(ns("png_generation_state_ui")),
                  div(class = "lstf-series-status", textOutput(ns("capture_series_status"), inline = TRUE))
                ),
                div(
                  class = "lstf-series-card",
                  strong("MP4 export - video from generated PNGs"),
                  div(
                    class = "small-note",
                    "This creates an MP4 using the PNG frames already generated above. Since the PNGs include the upper and lower cards, the MP4 includes them too."
                  ),
                  numericInput(
                    inputId = ns("mp4_frame_duration_sec"),
                    label = "Frame duration in MP4 (seconds per PNG)",
                    value = 0.50,
                    min = 0.05,
                    max = 10,
                    step = 0.05,
                    width = "100%"
                  ),
                  uiOutput(ns("mp4_timing_preview_ui")),
                  div(
                    class = "lstf-series-grid lstf-video-grid",
                    actionButton(
                      inputId = ns("create_series_mp4"),
                      label = "Create MP4 from PNGs"
                    ),
                    downloadButton(
                      outputId = ns("download_series_mp4"),
                      label = "Download MP4"
                    )
                  ),
                  uiOutput(ns("mp4_generation_state_ui"))
                ),
                div(
                  class = "lstf-series-card",
                  strong("Screenshot storage diagnostics"),
                  div(
                    class = "small-note",
                    "This shows where screenshots, PNG frames, ZIP files and MP4 videos are being saved."
                  ),
                  div(
                    class = "lstf-screenshot-debug-box",
                    verbatimTextOutput(ns("screenshot_storage_info"))
                  )
                ),
                tags$small(
                  "Plotly HTML iframes cannot be captured directly by the browser. When a Plotly PNG companion exists, the screenshot temporarily uses that PNG so the exported image is not blank."
                )
              )
            ),
            div(
              id = ns("time_file_selection_panel"),
              class = "lstf-time-file-panel open",
              div(
                class = "lstf-time-file-panel-header",
                span(class = "lstf-time-file-panel-title", "Time and file selection"),
                span(
                  class = "lstf-time-file-panel-subtitle",
                  "Choose the time criteria, list files, then download/process while watching the file status table and log."
                ),
                tags$button(
                  class = "lstf-time-file-panel-close",
                  type = "button",
                  onclick = paste0("document.getElementById('", ns("time_file_selection_panel"), "').classList.remove('open');"),
                  "×"
                )
              ),
              div(
                class = "lstf-time-file-panel-body",
                div(
                  class = "lstf-bottom-processing-grid",
                  div(
                    class = "lstf-time-flow-column",
                    div(
                      class = "lstf-bottom-card-section lstf-bottom-card-section-search lstf-time-choice-card",
                      tags$h4("1. Choose time"),
                      div(
                        class = "lstf-bottom-compact-grid",
                        div(
                          class = "lstf-bottom-inline-row lstf-bottom-inline-row-search",
                          selectInput(
                            inputId = ns("lstf_selection_mode"),
                            label = "Mode",
                            choices = c(
                              "Latest available" = "latest",
                              "Specific UTC file" = "single",
                              "UTC range" = "range"
                            ),
                            selected = "latest",
                            selectize = FALSE
                          ),
                          selectInput(
                            inputId = ns("lstf_position"),
                            label = "Position",
                            choices = c("EAST", "WEST"),
                            selected = "EAST",
                            selectize = FALSE
                          ),
                          div(class = "lstf-bottom-note-line", "Use the lock to prevent accidental changes after listing files.")
                        ),
                        conditionalPanel(
                          condition = sprintf("input['%s'] == 'latest'", ns("lstf_selection_mode")),
                          div(
                            class = "lstf-bottom-note-line",
                            "Latest mode searches the newest available LSTF file and leaves it selected for processing."
                          )
                        ),
                        conditionalPanel(
                          condition = sprintf("input['%s'] == 'single'", ns("lstf_selection_mode")),
                          div(
                            class = "lstf-bottom-inline-row lstf-bottom-inline-row-2",
                            dateInput(
                              inputId = ns("lstf_single_date_utc"),
                              label = "UTC date",
                              value = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))
                            ),
                            div(class = "lstf-bottom-note-line", "Choose one UTC day and one UTC hour below.")
                          )
                        ),
                        conditionalPanel(
                          condition = sprintf("input['%s'] == 'range'", ns("lstf_selection_mode")),
                          dateRangeInput(
                            inputId = ns("lstf_date_range_utc"),
                            label = "UTC range",
                            start = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC")),
                            end = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))
                          )
                        ),
                        conditionalPanel(
                          condition = sprintf("input['%s'] && input['%s'] != 'latest'", ns("lstf_selection_mode"), ns("lstf_selection_mode")),
                          div(
                            class = "lstf-bottom-inline-row lstf-bottom-inline-row-2",
                            selectInput(
                              inputId = ns("lstf_hour_utc"),
                              label = "UTC hour",
                              choices = c("ALL", sprintf("%02d", 0:23)),
                              selected = "ALL",
                              selectize = FALSE
                            ),
                            selectInput(
                              inputId = ns("lstf_search_action"),
                              label = "Source",
                              choices = c(
                                "Local only" = "local_only",
                                "Local + download missing" = "local_download"
                              ),
                              selected = "local_download",
                              selectize = FALSE
                            )
                          )
                        ),
                        uiOutput(ns("lstf_file_lock_ui"))
                      )
                    ),
                    div(
                      class = "lstf-bottom-card-section lstf-flow-action-card",
                      tags$h4("2. List files"),
                      uiOutput(ns("list_files_button_ui")),
                      uiOutput(ns("list_files_status_ui"))
                    ),
                    div(
                      class = "lstf-bottom-card-section lstf-flow-action-card",
                      tags$h4("3. Download and processing"),
                      uiOutput(ns("process_lstf_ui")),
                      uiOutput(ns("process_full_status_ui"))
                    )
                  ),
                  div(
                    class = "lstf-time-output-column",
                    div(
                      class = "lstf-bottom-card-section lstf-bottom-card-section-candidates lstf-file-status-card",
                      tags$h4("4. File status"),
                      div(
                        class = "lstf-file-status-table-wrap",
                        uiOutput(ns("lstf_candidate_summary")),
                        DT::DTOutput(ns("lstf_candidate_table"))
                      )
                    ),
                    div(
                      class = "lstf-bottom-card-section lstf-console-card",
                      tags$h4("5. Console"),
                      div(
                        id = ns("lstf_status_inline_scroll"),
                        class = "lstf-download-process-log",
                        verbatimTextOutput(ns("lstf_status_inline"))
                      )
                    ),
                    div(
                      class = "lstf-bottom-card-section",
                      uiOutput(ns("time_file_close_refresh_ui"))
                    )
                  )
                )
              )
            ),
            div(
              id = ns("file_actions_panel"),
              class = "lstf-time-file-panel lstf-file-action-panel",
              div(
                class = "lstf-time-file-panel-header",
                span(class = "lstf-time-file-panel-title", "File actions"),
                span(
                  class = "lstf-time-file-panel-subtitle",
                  "Choose which listed or processed file should be loaded into the maps."
                ),
                tags$button(
                  class = "lstf-time-file-panel-close",
                  type = "button",
                  onclick = paste0("document.getElementById('", ns("file_actions_panel"), "').classList.remove('open');"),
                  "×"
                )
              ),
              div(
                class = "lstf-time-file-panel-body",
                div(
                  class = "lstf-visual-selection-card",
                  div(
                    class = "small-note",
                    "Choose a file from the selector: it will be loaded into the maps automatically. Use Previous/Next to move through the listed files."
                  ),
                  uiOutput(ns("visual_file_selector_ui")),
                  div(
                    class = "lstf-visual-nav-row",
                    actionButton(
                      inputId = ns("visual_file_prev"),
                      label = "◀ Previous",
                      class = "lstf-main-action"
                    ),
                    actionButton(
                      inputId = ns("visual_file_next"),
                      label = "Next ▶",
                      class = "lstf-main-action"
                    )
                  ),
                  uiOutput(ns("visual_file_details_ui"))
                )
              )
            )

          ),
          div(
            id = ns("series_capture_guard"),
            class = "lstf-series-capture-guard",
            div(
              class = "lstf-series-capture-box",
              div(id = ns("series_capture_guard_title"), class = "lstf-series-capture-title", "Generating PNG series"),
              div(id = ns("series_capture_guard_message"), class = "lstf-series-capture-message", ""),
              div(id = ns("series_capture_guard_progress"), class = "lstf-series-capture-progress", ""),
              div(id = ns("series_capture_guard_countdown"), class = "lstf-series-capture-countdown", ""),
              div(
                id = ns("series_capture_guard_submessage"),
                class = "lstf-series-capture-submessage",
                "The workspace remains visible behind this transparent protection layer."
              ),
              tags$button(
                id = ns("series_capture_guard_stop"),
                class = "lstf-series-capture-close visible",
                type = "button",
                onclick = paste0(
                  "if (window.Shiny) { Shiny.setInputValue('",
                  ns("stop_capture_series"),
                  "', Date.now(), {priority: 'event'}); }"
                ),
                "Stop process"
              ),
              tags$button(
                id = ns("series_capture_guard_close"),
                class = "lstf-series-capture-close",
                type = "button",
                onclick = paste0("document.getElementById('", ns("series_capture_guard"), "').classList.remove('open');"),
                "Close"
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
# 10B) LOGO HELPERS
# ============================================================

LSTF_FALLBACK_LOGO_FILES <- c(
  "img01_conae.png",
  "img02_UNC.png",
  "img03_fcefyn.png",
  "img04_famaf.png",
  "img05_gulich.png",
  "img06_legion.png"
)

lstf_find_logos_dir <- function() {
  env_dir <- Sys.getenv("LEGION_GOES_LOGOS_DIR", unset = "")
  candidates <- character()

  if (nzchar(env_dir)) {
    candidates <- c(candidates, env_dir)
  }

  pkg_dir <- tryCatch(
    system.file("www", "logos", package = "legionGOES.LSTF"),
    error = function(e) ""
  )

  if (nzchar(pkg_dir)) {
    candidates <- c(candidates, pkg_dir)
  }

  candidates <- c(
    candidates,
    file.path(getwd(), "inst", "www", "logos"),
    file.path(getwd(), "www", "logos"),
    file.path(dirname(getwd()), "inst", "www", "logos")
  )

  candidates <- unique(candidates[nzchar(candidates)])

  for (x in candidates) {
    if (dir.exists(x)) {
      return(lstf_norm_path(x, mustWork = TRUE))
    }
  }

  NA_character_
}

lstf_logo_label_from_file <- function(x) {
  x <- basename(x)
  x <- tools::file_path_sans_ext(x)
  x <- sub("^img[0-9]+[_-]*", "", x, ignore.case = TRUE)
  x <- gsub("[_-]+", " ", x)
  x <- trimws(x)
  if (!nzchar(x)) {
    x <- basename(x)
  }
  x
}

lstf_available_logos <- function(logos_dir, resource_path) {
  files <- character()

  if (!is.na(logos_dir) && dir.exists(logos_dir)) {
    files <- list.files(
      logos_dir,
      pattern = "\\.(png|jpg|jpeg|gif|svg|webp)$",
      ignore.case = TRUE,
      full.names = FALSE
    )
  }

  if (length(files) == 0) {
    files <- LSTF_FALLBACK_LOGO_FILES
  }

  files <- unique(files)
  safe_ids <- gsub("[^A-Za-z0-9_]", "_", tools::file_path_sans_ext(files))

  data.frame(
    id = safe_ids,
    file = files,
    label = vapply(files, lstf_logo_label_from_file, character(1)),
    url = paste0(resource_path, "/", utils::URLencode(files, reserved = TRUE)),
    stringsAsFactors = FALSE
  )
}

# ============================================================
# 11) MÓDULO SERVER LSTF
# ============================================================

mod_goes_lstf_06_python_server <- function(id, str_folder_path_data_raw) {
  download_dir <- lstf_normalize_download_dir(str_folder_path_data_raw)
  data_proc_dir <- lstf_data_proc_from_data_raw(download_dir)

  moduleServer(id, function(input, output, session) {

    # Same JavaScript-safe module key used in the UI function.
    # Server-generated UI fragments need it for onclick handlers such as
    # lstf_toggleFloatingMenu_<js_id>(...).
    js_id <- gsub("[^A-Za-z0-9_]", "_", id)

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

    logos_dir <- lstf_find_logos_dir()
    logos_resource_path <- lstf_make_instance_key(
      paste0("lstf_logos_", instance_key),
      fallback = "lstf_logos"
    )

    if (!is.na(logos_dir) && dir.exists(logos_dir)) {
      try(shiny::removeResourcePath(logos_resource_path), silent = TRUE)
      shiny::addResourcePath(
        prefix = logos_resource_path,
        directoryPath = logos_dir
      )
    }

    available_logos <- lstf_available_logos(
      logos_dir = logos_dir,
      resource_path = logos_resource_path
    )

    current_key <- reactiveVal(NULL)
    current_path <- reactiveVal(NULL)
    last_update <- reactiveVal(NULL)
    last_processed <- reactiveVal(NULL)
    stats_source_file <- reactiveVal(NULL)

    status_text <- reactiveVal(
      "App started.\nMap ready.\nChoose a file selection mode, prepare candidates, then process the selected file. Processing runs through Python and outputs are saved in data_proc."
    )

    # Fast overlay mode is used for image changes: Leaflet widgets remain alive and only the LSTF imageOverlay URL is replaced.
    non_mercator_map_rebuild_version <- reactiveVal(0L)

    lstf_safe_show_notification <- function(ui, type = "default", duration = 5, closeButton = TRUE) {
      tryCatch({
        if (!is.null(session) && is.function(session$sendNotification)) {
          shiny::showNotification(
            ui = ui,
            type = type,
            duration = duration,
            closeButton = closeButton,
            session = session
          )
        }
      }, error = function(e) {
        # Notifications must never crash long-running callbacks.
        invisible(NULL)
      })

      invisible(NULL)
    }

    general_info_data <- reactiveVal(NULL)
    pixel_info_data <- reactiveVal(NULL)
    position_stats_data <- reactiveVal(NULL)
    dispersion_stats_data <- reactiveVal(NULL)
    lstf_candidates <- reactiveVal(NULL)
    lstf_processed_paths <- reactiveVal(character())
    lstf_processed_info_by_path <- reactiveVal(list())

    series_capture <- reactiveValues(
      active = FALSE,
      candidates = NULL,
      index = 0L,
      total = 0L,
      frames_dir = NULL,
      files = character(),
      last_zip = NULL,
      last_mp4 = NULL,
      png_state = "waiting",
      png_status = "Waiting for user action.",
      mp4_state = "waiting",
      mp4_status = "Waiting for generated PNGs.",
      pending_file_name = NULL,
      updating_visual = FALSE,
      status = "No temporal capture has been started."
    )
    lstf_file_locked <- reactiveVal(FALSE)
    lstf_locked_file <- reactiveVal(NULL)
    lstf_list_files_done <- reactiveVal(FALSE)
    lstf_process_full_done <- reactiveVal(FALSE)
    lstf_list_files_state <- reactiveVal("waiting")
    lstf_process_full_state <- reactiveVal("waiting")
    lstf_ignore_visual_selector <- reactiveVal(FALSE)
    lstf_auto_visual_index <- reactiveVal(NULL)
    lstf_list_job <- reactiveValues(
      active = FALSE,
      consumed = TRUE,
      job_id = NULL,
      job_dir = NULL,
      process = NULL,
      status_path = NULL,
      log_path = NULL,
      result_path = NULL,
      stderr_path = NULL
    )
    lstf_process_job <- reactiveValues(
      active = FALSE,
      consumed = TRUE,
      job_id = NULL,
      job_dir = NULL,
      process = NULL,
      status_path = NULL,
      log_path = NULL,
      result_path = NULL,
      stderr_path = NULL
    )

    local_nc_refresh_counter <- reactiveVal(0L)

    local_lstf_files <- reactive({
      local_nc_refresh_counter()
      lstf_list_local_nc_files_in_download_dir(download_dir)
    })

    lstf_cancel_active_list_job <- function() {
      if (!is.null(lstf_list_job$process)) {
        try({
          if (isTRUE(lstf_list_job$process$is_alive())) {
            lstf_list_job$process$kill_tree()
          }
        }, silent = TRUE)
      }

      lstf_list_job$active <- FALSE
      lstf_list_job$consumed <- TRUE
      lstf_list_job$job_id <- NULL
      lstf_list_job$job_dir <- NULL
      lstf_list_job$process <- NULL
      lstf_list_job$status_path <- NULL
      lstf_list_job$log_path <- NULL
      lstf_list_job$result_path <- NULL
      lstf_list_job$stderr_path <- NULL

      invisible(TRUE)
    }

    lstf_cancel_active_process_job <- function() {
      if (!is.null(lstf_process_job$process)) {
        try({
          if (isTRUE(lstf_process_job$process$is_alive())) {
            lstf_process_job$process$kill_tree()
          }
        }, silent = TRUE)
      }

      lstf_process_job$active <- FALSE
      lstf_process_job$consumed <- TRUE
      lstf_process_job$job_id <- NULL
      lstf_process_job$job_dir <- NULL
      lstf_process_job$process <- NULL
      lstf_process_job$status_path <- NULL
      lstf_process_job$log_path <- NULL
      lstf_process_job$result_path <- NULL
      lstf_process_job$stderr_path <- NULL

      invisible(TRUE)
    }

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

    lstf_current_scene_row <- reactive({
      candidates <- lstf_candidates()
      idx <- suppressWarnings(as.integer(input$lstf_visual_file_index))

      if (
        is.null(candidates) ||
        !is.data.frame(candidates) ||
        nrow(candidates) == 0 ||
        length(idx) == 0 ||
        is.na(idx[[1]]) ||
        idx < 1 ||
        idx > nrow(candidates)
      ) {
        return(NULL)
      }

      candidates[idx, , drop = FALSE]
    })

    lstf_extract_goes_code <- function(x) {
      x <- basename(as.character(x[[1]] %||% ""))

      if (!nzchar(x)) {
        return("NA")
      }

      m <- regmatches(x, regexpr("G[0-9]{2}", x, ignore.case = TRUE))

      if (length(m) == 0 || is.na(m[[1]]) || !nzchar(m[[1]])) {
        return("NA")
      }

      toupper(m[[1]])
    }

    output$scene_header_info_ui <- renderUI({
      key_now <- current_key()
      path_now <- current_path()
      scene_row <- lstf_current_scene_row()
      candidates <- lstf_candidates()

      # The upper card must report the file currently selected for visualization,
      # not merely the last processed object. Prioritize the visual selector row.
      lstf_pick_first_text <- function(values) {
        for (v in values) {
          if (is.null(v) || length(v) == 0) {
            next
          }

          v <- as.character(v[[1]])

          if (!is.na(v) && nzchar(v)) {
            return(v)
          }
        }

        NA_character_
      }

      visual_file_raw <- NA_character_

      if (!is.null(scene_row) && is.data.frame(scene_row) && nrow(scene_row) > 0) {
        candidate_values <- list()

        for (nm in c("file", "path", "key", "name", "label", "short_label")) {
          if (nm %in% names(scene_row)) {
            candidate_values[[length(candidate_values) + 1L]] <- scene_row[[nm]][[1]]
          }
        }

        visual_file_raw <- lstf_pick_first_text(candidate_values)
      }

      processed_file_raw <- lstf_pick_first_text(list(key_now, path_now))

      file_name <- if (!is.na(visual_file_raw) && nzchar(visual_file_raw)) {
        basename(visual_file_raw)
      } else if (!is.na(processed_file_raw) && nzchar(processed_file_raw)) {
        basename(processed_file_raw)
      } else {
        "No image loaded"
      }

      if (is.na(file_name) || !nzchar(file_name)) {
        file_name <- "No image loaded"
      }

      utc_time <- current_file_start_time_utc()

      if ((is.na(utc_time) || length(utc_time) == 0) && !is.null(scene_row) && "start_time_utc" %in% names(scene_row)) {
        utc_time <- scene_row$start_time_utc[[1]]
      }

      utc_label <- if (is.na(utc_time) || length(utc_time) == 0) {
        "NA"
      } else {
        format(utc_time, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
      }

      position_label <- if (!is.null(scene_row) && "position" %in% names(scene_row) && !is.na(scene_row$position[[1]]) && nzchar(scene_row$position[[1]])) {
        as.character(scene_row$position[[1]])
      } else {
        lstf_value_or_na(input$lstf_position, "EAST")
      }

      goes_label <- if (!is.null(scene_row) && "satellite" %in% names(scene_row) && !is.na(scene_row$satellite[[1]]) && nzchar(scene_row$satellite[[1]])) {
        as.character(scene_row$satellite[[1]])
      } else {
        lstf_extract_goes_code(file_name)
      }

      idx <- suppressWarnings(as.integer(input$lstf_visual_file_index))
      total <- if (is.null(candidates) || !is.data.frame(candidates)) 0L else nrow(candidates)

      frame_label <- if (length(idx) == 0 || is.na(idx[[1]]) || total <= 0) {
        "NA"
      } else {
        paste0(sprintf("%03d", idx), " of ", sprintf("%03d", total))
      }

      local_tz <- lstf_system_timezone()
      local_label <- if (is.na(utc_time) || length(utc_time) == 0) {
        "NA"
      } else {
        paste0(format(lubridate::with_tz(utc_time, local_tz), "%Y-%m-%d %H:%M:%S %Z", tz = local_tz), " | ", local_tz)
      }

      div(
        class = "lstf-scene-header-card",
        div(
          class = "lstf-scene-header-file-band",
          span(class = "lstf-scene-header-file-label", "Selected visual file"),
          span(class = "lstf-scene-header-file-value", title = file_name, paste0(file_name))
        ),
        div(
          class = "lstf-scene-header-field",
          span(class = "lstf-scene-header-label", "UTC time"),
          span(class = "lstf-scene-header-value", utc_label)
        ),
        div(
          class = "lstf-scene-header-field",
          span(class = "lstf-scene-header-label", "Position"),
          span(class = "lstf-scene-header-value", position_label)
        ),
        div(
          class = "lstf-scene-header-field",
          span(class = "lstf-scene-header-label", "GOES"),
          span(class = "lstf-scene-header-value", goes_label)
        ),
        div(
          class = "lstf-scene-header-field",
          span(class = "lstf-scene-header-label", "Frame"),
          span(class = "lstf-scene-header-value", frame_label)
        ),
        div(
          class = "lstf-scene-header-nav",
          tags$button(
            type = "button",
            class = "lstf-scene-header-nav-btn",
            title = "Go to first listed file",
            onclick = paste0(
              "if (window.Shiny) { Shiny.setInputValue('",
              session$ns("visual_file_first"),
              "', Date.now(), {priority: 'event'}); }"
            ),
            "First"
          ),
          tags$button(
            type = "button",
            class = "lstf-scene-header-nav-btn",
            title = "Previous file",
            onclick = paste0(
              "if (window.Shiny) { Shiny.setInputValue('",
              session$ns("visual_file_prev"),
              "', Date.now(), {priority: 'event'}); }"
            ),
            "◀"
          ),
          tags$button(
            type = "button",
            class = "lstf-scene-header-nav-btn",
            title = "Next file",
            onclick = paste0(
              "if (window.Shiny) { Shiny.setInputValue('",
              session$ns("visual_file_next"),
              "', Date.now(), {priority: 'event'}); }"
            ),
            "▶"
          ),
          tags$button(
            type = "button",
            class = "lstf-scene-header-nav-btn",
            title = "Go to last listed file",
            onclick = paste0(
              "if (window.Shiny) { Shiny.setInputValue('",
              session$ns("visual_file_last"),
              "', Date.now(), {priority: 'event'}); }"
            ),
            "Last"
          )
        )
      )
    })

    output$scene_footer_logos_ui <- renderUI({
      logos <- available_logos

      if (is.null(logos) || !is.data.frame(logos) || nrow(logos) == 0) {
        return(div(
          class = "lstf-scene-footer-card",
          div(class = "lstf-scene-footer-empty", "Institutional logos not found")
        ))
      }

      div(
        class = "lstf-scene-footer-card",
        lapply(seq_len(nrow(logos)), function(j) {
          tags$img(
            class = "lstf-scene-footer-logo",
            src = logos$url[[j]],
            alt = logos$label[[j]],
            title = logos$label[[j]]
          )
        })
      )
    })

    outputOptions(output, "scene_header_info_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "scene_footer_logos_ui", suspendWhenHidden = FALSE)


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

    lstf_extract_numeric_stat <- function(df, labels, value_cols = c("Value", "Valor", "value", "valor")) {
      x <- lstf_stat_lookup(df, labels, value_cols = value_cols)

      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
        return(NA_real_)
      }

      x <- as.character(x[[1]])
      x <- gsub(",", ".", x, fixed = TRUE)
      x <- gsub("[^0-9eE+.-]", "", x)
      suppressWarnings(as.numeric(x))
    }

    lstf_temporal_temperature_data <- reactive({
      candidates <- lstf_candidates()
      info_map <- lstf_processed_info_by_path()

      if (is.null(candidates) || !is.data.frame(candidates) || nrow(candidates) == 0) {
        return(data.frame())
      }

      if (is.null(info_map) || !is.list(info_map) || length(info_map) == 0) {
        return(data.frame())
      }

      rows <- vector("list", nrow(candidates))

      for (idx in seq_len(nrow(candidates))) {
        path_now <- if ("path" %in% names(candidates) && !is.na(candidates$path[[idx]]) && nzchar(candidates$path[[idx]])) {
          normalizePath(candidates$path[[idx]], winslash = "/", mustWork = FALSE)
        } else {
          ""
        }

        info <- NULL

        if (nzchar(path_now) && !is.null(info_map[[path_now]])) {
          info <- info_map[[path_now]]
        } else if ("file" %in% names(candidates)) {
          file_now <- basename(candidates$file[[idx]])
          match_idx <- which(vapply(names(info_map), function(nm) identical(basename(nm), file_now), logical(1)))
          if (length(match_idx) > 0) {
            info <- info_map[[match_idx[[1]]]]
          }
        }

        if (is.null(info) || !is.list(info) || is.null(info$processed)) {
          next
        }

        pos_stats <- info$processed$position_stats
        mean_c <- lstf_extract_numeric_stat(pos_stats, c("^Mean$", "Media", "Promedio", "Average"))

        if (is.na(mean_c)) {
          next
        }

        tt <- if ("start_time_utc" %in% names(candidates) && !is.na(candidates$start_time_utc[[idx]])) {
          candidates$start_time_utc[[idx]]
        } else {
          x <- if (!is.null(info$key) && nzchar(info$key)) info$key else if (!is.null(info$path) && nzchar(info$path)) info$path else path_now
          lstf_parse_goes_start_time_from_file(basename(x))
        }

        file_label <- if ("file" %in% names(candidates) && !is.na(candidates$file[[idx]]) && nzchar(candidates$file[[idx]])) {
          basename(candidates$file[[idx]])
        } else if (nzchar(path_now)) {
          basename(path_now)
        } else if (!is.null(info$key)) {
          basename(info$key)
        } else {
          paste0("Candidate ", idx)
        }

        rows[[idx]] <- data.frame(
          index = idx,
          time_utc = as.POSIXct(tt, tz = "UTC"),
          mean_c = mean_c,
          file = file_label,
          stringsAsFactors = FALSE
        )
      }

      valid_rows <- rows[!vapply(rows, is.null, logical(1))]

      if (length(valid_rows) == 0) {
        return(data.frame())
      }

      out <- do.call(rbind, valid_rows)

      if (is.null(out) || !is.data.frame(out) || nrow(out) == 0) {
        return(data.frame())
      }

      out <- out[!is.na(out$time_utc) & !is.na(out$mean_c), , drop = FALSE]
      out <- out[order(out$time_utc, out$index), , drop = FALSE]
      rownames(out) <- NULL
      out
    })

    temperature_series_mode <- function(i) {
      x <- input[[paste0("cell_", i, "_temperature_series_mode")]]

      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
        return("complete")
      }

      if (!x[[1]] %in% c("complete", "to_current")) {
        return("complete")
      }

      x[[1]]
    }

    build_temperature_series_cell <- function(i) {
      df <- lstf_temporal_temperature_data()

      if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
        return(div(
          class = "lstf-temporal-chart-host",
          div(
            class = "lstf-temporal-chart-empty",
            "No temporal temperature series is available yet. Process the listed files first; the chart uses the mean temperature from each processed candidate."
          )
        ))
      }

      if (!requireNamespace("plotly", quietly = TRUE)) {
        return(div(
          class = "lstf-temporal-chart-host",
          div(
            class = "lstf-temporal-chart-empty",
            "The R package 'plotly' is required for the interactive temporal series instance."
          )
        ))
      }

      div(
        class = "lstf-temporal-chart-host",
        div(
          class = "lstf-temporal-chart-body",
          plotly::plotlyOutput(session$ns(paste0("temperature_series_plot_", i)), height = "100%")
        )
      )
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
      candidates <- isolate(lstf_candidates())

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


    output$lstf_candidate_summary <- renderUI({
      candidates <- lstf_candidates()

      if (!isTRUE(lstf_file_locked())) {
        return(div(
          class = "small-note",
          "Lock the time/file options first. The file list will appear after you press List files."
        ))
      }

      if (is.null(candidates) || nrow(candidates) == 0) {
        return(div(
          class = "small-note",
          "No files listed yet. Press List files while the lock is closed."
        ))
      }

      first_file <- candidates$file[[1]]
      last_file <- candidates$file[[nrow(candidates)]]

      div(
        class = "lstf-candidate-summary",
        div(
          class = "lstf-candidate-summary-card",
          span(class = "lstf-candidate-summary-title", "Files"),
          span(class = "lstf-candidate-summary-value", nrow(candidates))
        ),
        div(
          class = "lstf-candidate-summary-card",
          span(class = "lstf-candidate-summary-title", "First"),
          span(class = "lstf-candidate-summary-value", first_file, title = first_file)
        ),
        div(
          class = "lstf-candidate-summary-card",
          span(class = "lstf-candidate-summary-title", "Last"),
          span(class = "lstf-candidate-summary-value", last_file, title = last_file)
        )
      )
    })


    output$visual_file_selector_ui <- renderUI({
      candidates <- lstf_candidates()

      if (!isTRUE(lstf_file_locked())) {
        return(div(class = "small-note", "Lock the time/file options first. File actions are hidden while options are editable."))
      }

      if (is.null(candidates) || nrow(candidates) == 0) {
        return(div(class = "small-note", "No listed files yet. Press List files while the lock is closed."))
      }

      shorten_file <- function(x, n = 58) {
        x <- as.character(x)
        ifelse(
          nchar(x) > n,
          paste0(substr(x, 1, max(1, n - 14)), "…", substr(x, nchar(x) - 10, nchar(x))),
          x
        )
      }

      labels <- paste0(
        sprintf("%03d", seq_len(nrow(candidates))),
        " | ",
        shorten_file(candidates$file),
        " | ",
        format(candidates$start_time_utc, "%Y-%m-%d %H:%M UTC", tz = "UTC")
      )

      selected <- input$lstf_visual_file_index

      if (is.null(selected) || length(selected) == 0 || is.na(selected[[1]]) || !selected[[1]] %in% as.character(seq_len(nrow(candidates)))) {
        selected <- as.character(seq_len(nrow(candidates))[1])
      }

      selectInput(
        inputId = session$ns("lstf_visual_file_index"),
        label = "File to visualize in maps",
        choices = stats::setNames(as.character(seq_len(nrow(candidates))), labels),
        selected = selected,
        width = "100%",
        selectize = FALSE
      )
    })

    output$visual_file_details_ui <- renderUI({
      candidates <- lstf_candidates()
      idx <- suppressWarnings(as.integer(input$lstf_visual_file_index))

      if (
        is.null(candidates) ||
        nrow(candidates) == 0 ||
        length(idx) == 0 ||
        is.na(idx[[1]]) ||
        idx < 1 ||
        idx > nrow(candidates)
      ) {
        return(div(class = "lstf-visual-file-details", "No file selected."))
      }

      row <- candidates[idx, , drop = FALSE]
      path_now <- if ("path" %in% names(row) && length(row$path) > 0 && !is.na(row$path[[1]])) {
        as.character(row$path[[1]])
      } else {
        ""
      }

      local_now <- nzchar(path_now) && file.exists(path_now)
      processed_paths <- normalizePath(lstf_processed_paths(), winslash = "/", mustWork = FALSE)
      path_norm <- if (nzchar(path_now)) normalizePath(path_now, winslash = "/", mustWork = FALSE) else ""

      info_map <- lstf_processed_info_by_path()
      processed_now <- nzchar(path_norm) && (
        path_norm %in% processed_paths ||
          (!is.null(info_map) && is.list(info_map) && !is.null(info_map[[path_norm]]))
      )

      div(
        class = "lstf-visual-file-details",
        tags$div(tags$b("Index: "), sprintf("%03d", idx), " / ", nrow(candidates)),
        tags$div(tags$b("File: "), row$file[[1]]),
        tags$div(tags$b("UTC time: "), format(row$start_time_utc[[1]], "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")),
        tags$div(tags$b("Local: "), if (local_now) "yes" else "no"),
        tags$div(tags$b("Processed: "), if (processed_now) "yes" else "not yet / not in current session"),
        tags$div(tags$b("Path: "), path_now)
      )
    })


    current_candidate_index <- reactive({
      candidates <- lstf_candidates()
      selected_file <- input$lstf_candidate_file

      if (is.null(candidates) || nrow(candidates) == 0 || is.null(selected_file) || !nzchar(selected_file)) {
        return(NA_integer_)
      }

      idx <- which(candidates$path == selected_file)

      if (length(idx) == 0) {
        return(NA_integer_)
      }

      idx[[1]]
    })

    set_candidate_by_index <- function(idx) {
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        return(invisible(FALSE))
      }

      idx <- as.integer(idx[[1]])
      idx <- max(1L, min(nrow(candidates), idx))

      label_col <- if ("short_label" %in% names(candidates)) {
        candidates$short_label
      } else {
        candidates$label
      }

      # IMPORTANT:
      # Do not rebuild the candidate selector choices here.
      # This function is used only to move the current candidate selection.
      # Re-sending all choices can trigger extra reactive invalidations and may
      # indirectly cause map/UI redraws after the fast PNG overlay update.
      updateSelectInput(
        session = session,
        inputId = "lstf_candidate_file",
        selected = candidates$path[[idx]]
      )

      invisible(TRUE)
    }

    output$time_nav_status <- renderText({
      candidates <- lstf_candidates()
      idx <- current_candidate_index()

      if (is.null(candidates) || nrow(candidates) == 0 || is.na(idx)) {
        return("No prepared candidate list yet.")
      }

      tt <- candidates$start_time_utc[[idx]]
      tt_txt <- if (!is.null(tt) && !is.na(tt)) {
        format(tt, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
      } else {
        "UTC time unavailable"
      }

      paste0("Candidate ", idx, " / ", nrow(candidates), " | ", tt_txt, " | ", basename(candidates$path[[idx]]))
    })

    observeEvent(input$time_nav_prev, {
      idx <- current_candidate_index()
      if (is.na(idx)) return()
      set_candidate_by_index(idx - 1L)
    }, ignoreInit = TRUE)

    observeEvent(input$time_nav_next, {
      idx <- current_candidate_index()
      candidates <- lstf_candidates()
      if (is.na(idx) || is.null(candidates)) return()
      set_candidate_by_index(idx + 1L)
    }, ignoreInit = TRUE)

    observeEvent(input$time_nav_process, {
      candidates <- lstf_candidates()
      idx <- current_candidate_index()

      if (is.null(candidates) || nrow(candidates) == 0 || is.na(idx)) {
        lstf_safe_show_notification("Search for or download an LSTF file first.", type = "warning", duration = 6)
        return()
      }

      selected_file <- if (isTRUE(lstf_file_locked()) && !is.null(lstf_locked_file()) && nzchar(lstf_locked_file())) {
        lstf_locked_file()
      } else {
        candidates$path[[idx]]
      }

      if (is.null(selected_file) || !nzchar(selected_file) || !file.exists(selected_file)) {
        lstf_safe_show_notification("The selected candidate file no longer exists.", type = "error", duration = 6)
        return()
      }

      lstf_process_and_load(
        nc_file = selected_file,
        source_label = basename(selected_file),
        progress_title = paste0("Processing candidate ", idx, " / ", nrow(candidates))
      )
    }, ignoreInit = TRUE)

    output$lstf_candidate_table <- DT::renderDT({
      candidates <- lstf_candidates()

      if (!isTRUE(lstf_file_locked())) {
        return(DT::datatable(
          data.frame(Message = "Lock the time/file options first. The file list is hidden while options are editable."),
          rownames = FALSE,
          options = list(dom = "t")
        ))
      }

      if (is.null(candidates) || nrow(candidates) == 0) {
        return(DT::datatable(
          data.frame(Message = "No candidate files yet. Press List files while the lock is closed."),
          rownames = FALSE,
          options = list(dom = "t")
        ))
      }

      processed_paths <- lstf_processed_paths()
      processed_paths <- normalizePath(processed_paths, winslash = "/", mustWork = FALSE)

      candidate_paths <- normalizePath(candidates$path, winslash = "/", mustWork = FALSE)
      is_local <- !is.na(candidate_paths) & nzchar(candidate_paths) & file.exists(candidate_paths)

      is_processed <- candidate_paths %in% processed_paths

      if (!is.null(current_path()) && nzchar(current_path())) {
        current_path_norm <- normalizePath(current_path(), winslash = "/", mustWork = FALSE)
        is_processed <- is_processed | candidate_paths == current_path_norm
      }

      has_online_hint <- rep(FALSE, nrow(candidates))

      if ("key" %in% names(candidates)) {
        has_online_hint <- has_online_hint | (!is.na(candidates$key) & nzchar(candidates$key))
      }

      if ("bucket" %in% names(candidates)) {
        has_online_hint <- has_online_hint | (!is.na(candidates$bucket) & nzchar(candidates$bucket))
      }

      status_icon <- function(x) {
        x <- as.logical(x)
        x[is.na(x)] <- FALSE
        ifelse(
          x,
          "<span style='color:#22c55e;font-weight:900;'>✓</span>",
          "<span style='color:#94a3b8;'>—</span>"
        )
      }

      shorten_file <- function(x, n = 42) {
        x <- as.character(x)
        ifelse(
          nchar(x) > n,
          paste0(substr(x, 1, max(1, n - 12)), "…", substr(x, nchar(x) - 8, nchar(x))),
          x
        )
      }

      file_html <- paste0(
        "<span class='lstf-file-short' title='",
        htmltools::htmlEscape(candidates$file),
        "'>",
        htmltools::htmlEscape(shorten_file(candidates$file)),
        "</span>"
      )

      tab <- data.frame(
        idx = seq_len(nrow(candidates)),
        file = file_html,
        online = status_icon(has_online_hint),
        local = status_icon(is_local),
        processed = status_icon(is_processed),
        utc_time = format(candidates$start_time_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"),
        size_mb = candidates$size_mb,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        tab,
        rownames = FALSE,
        escape = FALSE,
        class = "compact stripe hover lstf-candidate-status-table",
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          autoWidth = TRUE,
          columnDefs = list(
            list(className = "dt-center", targets = c(0, 2, 3, 4)),
            list(width = "42%", targets = 1)
          )
        )
      )
    })

    output$lstf_file_lock_ui <- renderUI({
      locked <- isTRUE(lstf_file_locked())
      switch_class <- if (locked) "lstf-lock-switch locked" else "lstf-lock-switch unlocked"
      knob_icon <- if (locked) "🔒" else "🔓"

      tagList(
        actionButton(
          inputId = session$ns("toggle_lstf_file_lock"),
          label = tagList(
            tags$span(class = "lstf-lock-label open-label", "OPEN"),
            tags$span(class = "lstf-lock-label closed-label", "LOCKED"),
            tags$span(class = "lstf-lock-knob", knob_icon)
          ),
          class = switch_class
        ),
        div(
          class = "small-note",
          if (locked) {
            "Locked: time options are frozen. You can now list, download/process and visualize files."
          } else {
            "Unlocked: edit time options. File list, processing controls and file actions are reset/hidden."
          }
        )
      )
    })

    observeEvent(input$toggle_lstf_file_lock, {
      locked_now <- !isTRUE(lstf_file_locked())
      lstf_file_locked(locked_now)

      if (isTRUE(locked_now)) {
        lstf_cancel_active_list_job()
        lstf_cancel_active_process_job()
        lstf_list_files_done(FALSE)
        lstf_process_full_done(FALSE)
        lstf_list_files_state("waiting")
        lstf_process_full_state("waiting")
        lstf_set_selection_inputs_enabled(FALSE)
        status_text(paste0(
          timestamp_ms(),
          " - Time/file options locked. You can now list files, download/process and choose a file to visualize."
        ))
      } else {
        lstf_cancel_active_list_job()
        lstf_cancel_active_process_job()
        lstf_set_selection_inputs_enabled(TRUE)

        # Opening the lock means the selection criteria can change.
        # Therefore downstream state must disappear/reset so old files are not used accidentally.
        lstf_candidates(NULL)
        lstf_processed_paths(character())
        lstf_processed_info_by_path(list())
        lstf_locked_file(NULL)
        lstf_list_files_done(FALSE)
        lstf_process_full_done(FALSE)
        lstf_list_files_state("waiting")
        lstf_process_full_state("waiting")
        series_capture$active <- FALSE
        series_capture$candidates <- NULL
        series_capture$index <- 0L
        series_capture$total <- 0L
        series_capture$files <- character()
        series_capture$last_zip <- NULL
        series_capture$last_mp4 <- NULL
        series_capture$png_state <- "waiting"
        series_capture$png_status <- "Waiting for user action."
        series_capture$mp4_state <- "waiting"
        series_capture$mp4_status <- "Waiting for generated PNGs."
        series_capture$status <- "Time options unlocked. Candidate list and processing state were reset."

        status_text(paste0(
          timestamp_ms(),
          " - Time/file options unlocked. Candidate list, file actions and processing state were reset."
        ))
      }
    }, ignoreInit = TRUE)

    output$list_files_status_ui <- renderUI({
      state <- lstf_list_files_state()

      if (is.null(state) || length(state) == 0 || is.na(state[[1]]) || !nzchar(state[[1]])) {
        state <- "waiting"
      }

      state <- state[[1]]

      label <- switch(
        state,
        listing = "Listing files...",
        done = "Done.",
        error = "Listing failed. Check the log.",
        "Waiting for user parameters."
      )

      div(
        class = paste("lstf-list-files-status", state),
        span(class = "status-dot"),
        span(label)
      )
    })

    output$process_full_status_ui <- renderUI({
      state <- lstf_process_full_state()

      if (is.null(state) || length(state) == 0 || is.na(state[[1]]) || !nzchar(state[[1]])) {
        state <- "waiting"
      }

      state <- state[[1]]

      label <- switch(
        state,
        processing = "Downloading and processing...",
        done = "Done.",
        error = "Processing failed. Check the log.",
        "Waiting for user."
      )

      div(
        class = paste("lstf-list-files-status lstf-process-full-status", state),
        span(class = "status-dot"),
        span(label)
      )
    })

    output$list_files_button_ui <- renderUI({
      if (!isTRUE(lstf_file_locked())) {
        return(actionButton(
          inputId = session$ns("refresh_lstf"),
          label = "List files",
          class = "lstf-main-action lstf-action-disabled",
          disabled = "disabled"
        ))
      }

      if (isTRUE(lstf_list_files_done())) {
        return(actionButton(
          inputId = session$ns("refresh_lstf"),
          label = "Files listed ✓",
          class = "lstf-main-action lstf-action-green",
          disabled = "disabled"
        ))
      }

      actionButton(
        inputId = session$ns("refresh_lstf"),
        label = "List files",
        class = "lstf-main-action lstf-action-blue"
      )
    })

    output$process_lstf_ui <- renderUI({
      candidates <- lstf_candidates()

      if (!isTRUE(lstf_file_locked()) || is.null(candidates) || nrow(candidates) == 0) {
        return(actionButton(
          inputId = session$ns("process_lstf"),
          label = "Download / process full list",
          class = "lstf-process-action lstf-action-disabled",
          disabled = "disabled"
        ))
      }

      if (identical(lstf_process_full_state(), "processing")) {
        return(actionButton(
          inputId = session$ns("process_lstf"),
          label = "Processing...",
          class = "lstf-process-action lstf-action-disabled",
          disabled = "disabled"
        ))
      }

      if (isTRUE(lstf_process_full_done())) {
        return(actionButton(
          inputId = session$ns("process_lstf"),
          label = "Processing complete ✓",
          class = "lstf-process-action lstf-action-green",
          disabled = "disabled"
        ))
      }

      actionButton(
        inputId = session$ns("process_lstf"),
        label = "Download / process full list",
        class = "lstf-process-action lstf-action-blue"
      )
    })


    output$time_file_close_refresh_ui <- renderUI({
      if (!isTRUE(lstf_process_full_done())) {
        return(actionButton(
          inputId = session$ns("time_file_close_refresh"),
          label = "Close Time/File and refresh open instances",
          class = "lstf-time-file-close-refresh-btn lstf-action-disabled",
          disabled = "disabled"
        ))
      }

      actionButton(
        inputId = session$ns("time_file_close_refresh"),
        label = "Close Time/File and refresh open instances",
        class = "lstf-time-file-close-refresh-btn lstf-action-blue"
      )
    })

    lstf_schedule_non_mercator_map_rebuild <- function(delay = 1.15) {
      later::later(
        function() {
          try({
            non_mercator_map_rebuild_version(
              isolate(non_mercator_map_rebuild_version()) + 1L
            )
          }, silent = TRUE)

          try({
            session$sendCustomMessage(
              type = session$ns("invalidate-all-maps"),
              message = list(delay = 80)
            )
          }, silent = TRUE)
        },
        delay = delay
      )

      invisible(TRUE)
    }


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
        "lstf_hour_utc"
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


    workspace <- reactiveValues(
      ids = integer(0),
      next_id = 1L,
      type_defaults = list(),
      reset_token = 0L
    )

    observe({
      session$sendCustomMessage(
        type = session$ns("set-capture-classes"),
        message = list(
          appId = session$ns("goes_lstf_app"),
          hideCards = isTRUE(input$hide_instance_cards),
          hideTitlebars = isTRUE(input$hide_instance_titlebars)
        )
      )
    })

    workspace_default_type <- function(i) {
      key <- as.character(i)
      x <- isolate(workspace$type_defaults[[key]])
      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]])) {
        return(NA_character_)
      }
      x[[1]]
    }

    make_free_workspace_window_ui <- function(id, kind = "map", pos = 1L) {
      id <- suppressWarnings(as.integer(id))
      pos <- suppressWarnings(as.integer(pos))

      if (is.na(id) || id < 1L) {
        id <- 1L
      }

      if (is.null(pos) || length(pos) == 0) {
        pos <- isolate(length(workspace$ids))
      }

      if (is.na(pos) || pos < 1L) {
        pos <- id
      }

      # Cascade new windows instead of placing them exactly over old ones.
      # Existing windows are not rebuilt, so their current size/position remains intact.
      offset <- (pos - 1L) %% 8L
      left <- 18 + offset * 46
      top <- 18 + offset * 38
      width <- if (identical(kind, "selection_info")) 410 else if (identical(kind, "info")) 360 else if (identical(kind, "logos")) 460 else if (identical(kind, "plotly")) 560 else if (identical(kind, "temperature_series")) 620 else if (identical(kind, "map")) 1120 else 500
      height <- if (identical(kind, "selection_info")) 300 else if (identical(kind, "info")) 260 else if (identical(kind, "logos")) 300 else if (identical(kind, "plotly")) 380 else if (identical(kind, "temperature_series")) 390 else if (identical(kind, "map")) 660 else 340
      z_index <- 800 + id

      div(
        id = session$ns(paste0("free_window_", id)),
        class = paste(
          "lstf-free-window",
          if (identical(id, 1L)) "lstf-window-maximized active" else ""
        ),
        `data-instance` = as.character(id),
        `data-default-left` = as.character(left),
        `data-default-top` = as.character(top),
        `data-default-width` = as.character(width),
        `data-default-height` = as.character(height),
        `data-z-index` = as.character(z_index),
        style = sprintf(
          "left:%spx; top:%spx; width:%spx; height:%spx; z-index:%s;",
          left,
          top,
          width,
          height,
          z_index
        ),
        div(
          class = "lstf-free-window-titlebar",
          div(
            class = "lstf-free-window-title",
            textOutput(session$ns(paste0("cell_", id, "_title")), inline = TRUE)
          ),
          div(
            class = "lstf-free-window-actions",
            tags$button(
              class = "lstf-free-window-btn lstf-free-maximize",
              type = "button",
              title = "Maximize / restore",
              if (identical(id, 1L)) "▣" else "□"
            ),
            tags$button(
              class = "lstf-free-window-btn lstf-free-close",
              type = "button",
              title = "Close instance",
              "×"
            )
          )
        ),
        div(
          class = "lstf-free-window-body",
          uiOutput(session$ns(paste0("cell_", id, "_ui")))
        ),
        div(class = "lstf-free-window-resize", title = "Drag to resize")
      )
    }

    workspace_update_empty_state <- function() {
      session$sendCustomMessage(
        type = "lstf-free-workspace-refresh",
        message = list(rootId = session$ns("lstf_free_workspace_root"))
      )
    }

    workspace_insert_instance <- function(id, kind = "map", pos = NULL) {
      shiny::insertUI(
        selector = paste0("#", session$ns("lstf_free_workspace_root")),
        where = "beforeEnd",
        ui = make_free_workspace_window_ui(id = id, kind = kind, pos = pos),
        immediate = TRUE
      )
      workspace_update_empty_state()
      invisible(id)
    }

    workspace_remove_instance_ui <- function(id) {
      shiny::removeUI(
        selector = paste0("#", session$ns(paste0("free_window_", id))),
        immediate = TRUE
      )
      workspace_update_empty_state()
      invisible(id)
    }

    workspace_remove_all_instance_ui <- function() {
      shiny::removeUI(
        selector = paste0("#", session$ns("lstf_free_workspace_root"), " .lstf-free-window"),
        multiple = TRUE,
        immediate = TRUE
      )
      workspace_update_empty_state()
      invisible(NULL)
    }

    workspace_add_instance <- function(kind = c("map", "selection_info", "info", "logos", "plotly", "temperature_series")) {
      kind <- match.arg(kind)
      id <- isolate(suppressWarnings(as.integer(workspace$next_id)))
      if (is.na(id) || id < 1L) {
        id <- 1L
      }
      if (id > 100L) {
        lstf_safe_show_notification("Maximum number of workspace instances reached for this prototype.", type = "warning")
        return(invisible(NULL))
      }

      current_ids <- isolate(workspace$ids)
      new_ids <- unique(c(current_ids, id))

      workspace$ids <- new_ids

      # Do not modify a nested element of reactiveValues directly.
      # `workspace$type_defaults[[key]] <- value` first reads the reactive value,
      # which can trigger: "Can't access reactive value ... outside of reactive consumer".
      # Work on an isolated copy and assign the whole list back.
      type_defaults_now <- isolate(workspace$type_defaults)
      if (is.null(type_defaults_now) || !is.list(type_defaults_now)) {
        type_defaults_now <- list()
      }
      type_defaults_now[[as.character(id)]] <- kind
      workspace$type_defaults <- type_defaults_now

      workspace$next_id <- id + 1L

      workspace_insert_instance(
        id = id,
        kind = kind,
        pos = length(new_ids)
      )

      invisible(id)
    }

    session$onFlushed(function() {
      if (isTRUE(length(isolate(workspace$ids)) == 0)) {
        session$sendCustomMessage(
          type = session$ns("clear-map-view-state"),
          message = list()
        )

        # Default visual state: one large WGS84 map only.
        workspace_add_instance("map")
      }
    }, once = TRUE)

    observeEvent(input$workspace_add_map, {
      workspace_add_instance("map")
    }, ignoreInit = TRUE)

    observeEvent(input$workspace_add_info, {
      workspace_add_instance("info")
    }, ignoreInit = TRUE)

    observeEvent(input$workspace_add_selection_info, {
      workspace_add_instance("selection_info")
    }, ignoreInit = TRUE)

    observeEvent(input$workspace_add_logos, {
      workspace_add_instance("logos")
    }, ignoreInit = TRUE)

    observeEvent(input$workspace_add_plotly, {
      workspace_add_instance("plotly")
    }, ignoreInit = TRUE)

    observeEvent(input$workspace_add_temperature_series, {
      workspace_add_instance("temperature_series")
    }, ignoreInit = TRUE)

    observeEvent(input$workspace_clear, {
      workspace_remove_all_instance_ui()
      workspace$ids <- integer(0)
      workspace$next_id <- 1L
      workspace$type_defaults <- list()

      # Force map outputs to rebuild after removeUI/insertUI.
      workspace$reset_token <- isolate(workspace$reset_token) + 1L

      session$sendCustomMessage(
        type = session$ns("clear-map-view-state"),
        message = list()
      )

      # Reset returns to the same default visual state: one large WGS84 map only.
      workspace_add_instance("map")

      lstf_schedule_non_mercator_map_rebuild(delay = 0.05)

      later::later(
        function() {
          session$sendCustomMessage(
            type = session$ns("workspace-reset-fix"),
            message = list(rootId = session$ns("lstf_free_workspace_root"))
          )

          session$sendCustomMessage(
            type = session$ns("invalidate-all-maps"),
            message = list(delay = 80)
          )
        },
        delay = 0.15
      )
    }, ignoreInit = TRUE)

    observeEvent(input$workspace_close_instance, {
      msg <- input$workspace_close_instance
      id <- suppressWarnings(as.integer(msg$id))
      if (!is.na(id)) {
        workspace$ids <- setdiff(isolate(workspace$ids), id)

        type_defaults_now <- isolate(workspace$type_defaults)
        if (is.list(type_defaults_now)) {
          type_defaults_now[[as.character(id)]] <- NULL
          workspace$type_defaults <- type_defaults_now
        }

        workspace_remove_instance_ui(id)
      }
    }, ignoreInit = TRUE)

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
        default_kind <- workspace_default_type(i)
        if (!is.na(default_kind) && nzchar(default_kind)) {
          return(default_kind)
        }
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

    map_controls_coordinated <- function() {
      isTRUE(input$coordinate_maps)
    }

    view_show_lstf <- function(i) {
      if (map_controls_coordinated()) {
        return(isTRUE(input$show_lstf))
      }

      x <- input[[paste0("view_", i, "_show_lstf")]]
      if (is.null(x)) {
        return(TRUE)
      }

      isTRUE(x)
    }

    view_reference_layers <- function(i) {
      selected <- character()

      if (map_controls_coordinated()) {
        if (isTRUE(input$global_show_countries)) {
          selected <- c(selected, "countries")
        }
        x <- input$reference_layers
      } else {
        if (isTRUE(input[[paste0("view_", i, "_countries")]])) {
          selected <- c(selected, "countries")
        }
        x <- input[[paste0("view_", i, "_reference_layers")]]
      }

      if (!is.null(x) && length(x) > 0) {
        selected <- c(selected, as.character(x))
      }

      unique(selected[!is.na(selected) & nzchar(selected)])
    }

    view_base_map_local <- function(i, projection) {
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

    global_base_map_for_projection <- function(projection) {
      if (identical(projection, "goes")) {
        return("none")
      }

      input_id <- if (identical(projection, "wgs84")) {
        "global_wgs84_base_map"
      } else {
        "global_mercator_base_map"
      }

      x <- input[[input_id]]
      choices <- BASE_MAPS_BY_PROJECTION[[projection]]
      if (is.null(choices) || length(choices) == 0) {
        choices <- c("No geographic base map" = "none")
      }

      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(x[[1]]) || !x[[1]] %in% unname(choices)) {
        return(default_base_for_projection(projection))
      }

      x[[1]]
    }

    view_base_map <- function(i, projection) {
      if (map_controls_coordinated()) {
        return(global_base_map_for_projection(projection))
      }

      view_base_map_local(i, projection)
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


    lstf_attach_map_view_state <- function(m, i, projection) {
      htmlwidgets::onRender(
        m,
        paste0(
          "
          function(el, x, data) {
            var map = this;
            if (!map || !data) return;

            window.LSTF_MAP_VIEW_STATE = window.LSTF_MAP_VIEW_STATE || {};

            var stableViewIndex = data.viewIndex || 'x';
            var stableProjection = data.projection || 'unknown';
            var key = 'lstf-map-view-v11:' + data.rootId + ':view_' + stableViewIndex + ':' + stableProjection;

            function finiteNumber(x) {
              return typeof x === 'number' && isFinite(x);
            }

            function readSavedView() {
              // Session-only map memory.
              // Do not restore from localStorage: a new app start/reset must begin
              // at the projection default center.
              try {
                window.LSTF_MAP_VIEW_STATE = window.LSTF_MAP_VIEW_STATE || {};
                if (window.LSTF_MAP_VIEW_STATE[key]) {
                  return window.LSTF_MAP_VIEW_STATE[key];
                }
              } catch(e) {}

              return null;
            }

            function writeSavedView(obj) {
              try {
                window.LSTF_MAP_VIEW_STATE = window.LSTF_MAP_VIEW_STATE || {};
                window.LSTF_MAP_VIEW_STATE[key] = obj;
              } catch(e) {}
            }

            function saveView() {
              try {
                if (window.LSTF_SERIES_CAPTURE_ACTIVE_", js_id, " || map.lstfProgrammaticViewChange) {
                  return;
                }

                var c = map.getCenter();
                var z = map.getZoom();

                if (c && finiteNumber(c.lat) && finiteNumber(c.lng) && finiteNumber(z)) {
                  writeSavedView({
                    projection: stableProjection,
                    center: [c.lat, c.lng],
                    zoom: z
                  });
                }
              } catch(e) {}
            }

            function restoreView() {
              try {
                var saved = readSavedView();
                if (!saved || saved.projection !== stableProjection) return false;
                if (!saved.center || saved.center.length !== 2) return false;
                if (!finiteNumber(Number(saved.center[0])) || !finiteNumber(Number(saved.center[1])) || !finiteNumber(Number(saved.zoom))) return false;

                map.lstfProgrammaticViewChange = true;
                map.setView(
                  L.latLng(Number(saved.center[0]), Number(saved.center[1])),
                  Number(saved.zoom),
                  {animate: false, pan: false, reset: false}
                );
                map.lstfUserViewRestored = true;

                window.setTimeout(function() {
                  if (map) map.lstfProgrammaticViewChange = false;
                }, 500);

                return true;
              } catch(e) {
                try { map.lstfProgrammaticViewChange = false; } catch(ee) {}
                return false;
              }
            }

            if (!map.lstfPersistentViewReady) {
              map.on('moveend zoomend', saveView);
              map.lstfPersistentViewReady = true;
            }

            [0, 120, 320, 700, 1150, 1700].forEach(function(delay) {
              window.setTimeout(function() {
                restoreView();
                try { map.invalidateSize({pan:false}); } catch(e) {}
              }, delay);
            });

            window.setTimeout(function() {
              restoreView();
              saveView();
            }, 2100);
          }
          "
        ),
        data = list(
          rootId = session$ns("lstf_free_workspace_root"),
          viewIndex = i,
          projection = projection
        )
      )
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
      processed <- isolate(last_processed())

      default_center <- c(0, 0)
      default_zoom <- 2

      if (identical(projection, "goes")) {
        goes_nrow <- if (!is.null(processed) && !is.null(processed$original_nrow)) processed$original_nrow else 5424
        goes_ncol <- if (!is.null(processed) && !is.null(processed$original_ncol)) processed$original_ncol else 5424
        default_center <- c(goes_nrow / 2, goes_ncol / 2)
        default_zoom <- -2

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
          setView(lng = goes_ncol / 2, lat = goes_nrow / 2, zoom = -2)
      } else if (identical(projection, "wgs84")) {
        default_center <- c(0, 0)
        # WGS84 starts farther away by default.
        default_zoom <- 1

        m <- leaflet(
          options = leafletOptions(
            crs = leafletCRS(crsClass = "L.CRS.EPSG4326"),
            zoomControl = TRUE,
            # Wider zoom range: allow the user to zoom farther out and farther in.
            minZoom = 0,
            maxZoom = 14,
            zoomSnap = 0.10,
            zoomDelta = 0.10,
            worldCopyJump = FALSE,
            continuousWorld = FALSE,
            maxBounds = list(
              list(-90, -180),
              list(90, 180)
            ),
            maxBoundsViscosity = 1.0,
            attributionControl = FALSE
          )
        ) %>%
          addMapPane("pngPane", zIndex = 450) %>%
          addMapPane("refPane", zIndex = 650) %>%
          setView(lng = 0, lat = 0, zoom = 1)

        m <- add_base_layer_to_map(
          m = m,
          projection = projection,
          base_id = base_selected
        )
      } else {
        default_center <- c(0, 0)
        default_zoom <- 2

        m <- leaflet(
          options = leafletOptions(
            zoomControl = TRUE,
            minZoom = 1,
            maxZoom = 10,
            zoomSnap = 0.10,
            zoomDelta = 0.10,
            worldCopyJump = FALSE,
            continuousWorld = FALSE,
            maxBounds = list(
              list(-85.05112878, -180),
              list(85.05112878, 180)
            ),
            maxBoundsViscosity = 1.0,
            attributionControl = FALSE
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

      # Register every map instance in JavaScript.
      # IMPORTANT:
      # The Leaflet widget is now rendered as a shell only. The current PNG is not
      # inserted during renderLeaflet(). Instead, JS notifies Shiny that the map is
      # registered/alive, and R sends the current PNG afterwards through reload-lstf.
      # This avoids placing the first overlay before Leaflet has finished DOM sizing.
      m <- htmlwidgets::onRender(
        m,
        paste0(
          "
          function(el, x, data) {
            var map = this;

            if (!map || !data) {
              return;
            }

            if (typeof lstf_registerLeafletMap_", js_id, " === 'function') {
              lstf_registerLeafletMap_", js_id, "(map, el, data);
            }

            if (data.projection === 'wgs84' || data.projection === 'mercator') {
              try {
                var singleWorldBounds = data.projection === 'mercator'
                  ? L.latLngBounds(L.latLng(-85.05112878, -180), L.latLng(85.05112878, 180))
                  : L.latLngBounds(L.latLng(-90, -180), L.latLng(90, 180));

                map.options.worldCopyJump = false;
                map.options.continuousWorld = false;
                map.options.maxBoundsViscosity = 1.0;

                if (map.options && map.options.crs) {
                  try { map.options.crs.wrapLng = undefined; } catch(e) {}
                  try { map.options.crs.wrapLat = undefined; } catch(e) {}
                }

                map.setMaxBounds(singleWorldBounds);

                map.eachLayer(function(layer) {
                  try {
                    if (layer && layer.options) {
                      layer.options.noWrap = true;
                      layer.options.continuousWorld = false;
                      layer.options.worldCopyJump = false;
                    }
                  } catch(e) {}
                });
              } catch(e) {}
            }

            function applyDefaultInitialViewIfNeeded() {
              try {
                if (!data || !data.defaultCenter || data.defaultCenter.length !== 2) {
                  return;
                }

                var root = data.rootId || 'root';
                var viewIndex = data.viewIndex || 'x';
                var projection = data.projection || 'unknown';
                var key = 'lstf-map-view-v11:' + root + ':view_' + viewIndex + ':' + projection;

                window.LSTF_MAP_VIEW_STATE = window.LSTF_MAP_VIEW_STATE || {};

                // If there is already an in-session saved view, keep it.
                // Otherwise force the projection default center:
                // WGS84/Mercator: 0,0. GOES: center of the native PNG.
                if (!window.LSTF_MAP_VIEW_STATE[key]) {
                  map.lstfProgrammaticViewChange = true;
                  map.setView(
                    L.latLng(Number(data.defaultCenter[0]), Number(data.defaultCenter[1])),
                    Number(data.defaultZoom),
                    {animate: false, pan: false, reset: false}
                  );

                  window.setTimeout(function() {
                    try { map.lstfProgrammaticViewChange = false; } catch(e) {}
                  }, 350);
                }
              } catch(e) {}
            }

            function notifyReady() {
              if (window.Shiny && data && data.inputId) {
                Shiny.setInputValue(data.inputId, {
                  viewIndex: data.viewIndex,
                  projection: data.projection,
                  id: el && el.id ? el.id : null,
                  time: Date.now()
                }, {priority: 'event'});
              }
            }

            // Delay the first PNG request until Leaflet and the browser DOM have
            // calculated size, pane transforms and zoom transforms.
            if (map.whenReady) {
              map.whenReady(function() {
                window.setTimeout(function() {
                  applyDefaultInitialViewIfNeeded();
                  try { map.invalidateSize({pan: false}); } catch(e) {}

                  window.requestAnimationFrame(function() {
                    window.requestAnimationFrame(function() {
                      notifyReady();
                    });
                  });
                }, 900);
              });
            } else {
              window.setTimeout(function() {
                applyDefaultInitialViewIfNeeded();
                notifyReady();
              }, 1200);
            }
          }
          "
        ),
        data = list(
          visible = isTRUE(view_show_lstf(i)),
          projection = projection,
          viewIndex = i,
          rootId = session$ns("lstf_free_workspace_root"),
          inputId = session$ns("lstf_leaflet_map_registered"),
          nrow = if (!is.null(processed)) processed$original_nrow else NULL,
          ncol = if (!is.null(processed)) processed$original_ncol else NULL,
          defaultCenter = as.list(default_center),
          defaultZoom = default_zoom
        )
      )


      m <- add_reference_layers_to_leaflet(
        m = m,
        projection = projection,
        selected = view_reference_layers(i)
      )

      # Keep each map instance independent from workspace changes.
      # If Shiny re-renders a map while adding/removing another instance,
      # this restores the last center/zoom for that specific map/projection.
      m <- lstf_attach_map_view_state(
        m = m,
        i = i,
        projection = projection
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

    output$lstf_status_inline <- renderText({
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
      ids <- workspace$ids
      n <- length(ids)
      div(
        class = "small-note",
        paste0("Active instances: ", n, ". Instances are labeled 001 to 100 and can be Map, Information, Logos, Plotly, or Empty. Map coordination is currently: ", ifelse(isTRUE(input$coordinate_maps), "ON", "OFF"), ".")
      )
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
            selected = view_base_map_local(ii, projection),
            width = "100%",
            selectize = FALSE
          )
        })
      })
    }

    # Free workspace windows are inserted incrementally with insertUI/removeUI.
    # This avoids rebuilding existing maps when a new instance is added.

    plotly_products_df <- reactive({
      processed <- last_processed()

      empty <- data.frame(
        key = character(),
        label = character(),
        path = character(),
        png_path = character(),
        stringsAsFactors = FALSE
      )

      if (is.null(processed)) {
        return(empty)
      }

      rows <- list()

      add_plot <- function(key, label, path, png_path = NA_character_) {
        if (!is.null(path) && length(path) > 0 && !is.na(path[[1]]) && nzchar(path[[1]]) && file.exists(path[[1]])) {
          png_path_out <- NA_character_

          if (!is.null(png_path) && length(png_path) > 0 && !is.na(png_path[[1]]) && nzchar(png_path[[1]]) && file.exists(png_path[[1]])) {
            png_path_out <- normalizePath(png_path[[1]], winslash = "/", mustWork = TRUE)
          } else {
            candidate_png <- file.path(dirname(path[[1]]), paste0(tools::file_path_sans_ext(basename(path[[1]])), ".png"))
            if (file.exists(candidate_png)) {
              png_path_out <- normalizePath(candidate_png, winslash = "/", mustWork = TRUE)
            }
          }

          rows[[length(rows) + 1L]] <<- data.frame(
            key = key,
            label = paste0(label, " | ", basename(path[[1]])),
            path = normalizePath(path[[1]], winslash = "/", mustWork = TRUE),
            png_path = png_path_out,
            stringsAsFactors = FALSE
          )
        }
      }

      add_plot("histogram_plot_html", "Histogram", processed$histogram_plot_html, processed$histogram_plot_png)
      add_plot("boxplot_plot_html", "Boxplot", processed$boxplot_plot_html, processed$boxplot_plot_png)

      if (!is.null(processed$outputs_df) && is.data.frame(processed$outputs_df) && nrow(processed$outputs_df) > 0) {
        df <- processed$outputs_df
        if (all(c("key", "path", "extension") %in% names(df))) {
          df <- df[!is.na(df$path) & file.exists(df$path) & tolower(df$extension) %in% c("html", "htm"), , drop = FALSE]

          if (nrow(df) > 0) {
            for (rr in seq_len(nrow(df))) {
              key_rr <- as.character(df$key[[rr]])
              path_rr <- normalizePath(df$path[[rr]], winslash = "/", mustWork = TRUE)
              label_rr <- if ("file_name" %in% names(df) && !is.na(df$file_name[[rr]]) && nzchar(df$file_name[[rr]])) {
                df$file_name[[rr]]
              } else {
                basename(path_rr)
              }

              png_path_rr <- NA_character_
              png_same_stem <- file.path(dirname(path_rr), paste0(tools::file_path_sans_ext(basename(path_rr)), ".png"))

              if (file.exists(png_same_stem)) {
                png_path_rr <- normalizePath(png_same_stem, winslash = "/", mustWork = TRUE)
              } else {
                df_png <- processed$outputs_df
                if (!is.null(df_png) && is.data.frame(df_png) && all(c("path", "extension") %in% names(df_png))) {
                  df_png <- df_png[!is.na(df_png$path) & file.exists(df_png$path) & tolower(df_png$extension) == "png", , drop = FALSE]
                  if (nrow(df_png) > 0) {
                    stem_html <- tools::file_path_sans_ext(basename(path_rr))
                    stems_png <- tools::file_path_sans_ext(basename(df_png$path))
                    idx_png <- which(stems_png == stem_html)
                    if (length(idx_png) > 0) {
                      png_path_rr <- normalizePath(df_png$path[[idx_png[[1]]]], winslash = "/", mustWork = TRUE)
                    }
                  }
                }
              }

              rows[[length(rows) + 1L]] <- data.frame(
                key = key_rr,
                label = paste0(key_rr, " | ", label_rr),
                path = path_rr,
                png_path = png_path_rr,
                stringsAsFactors = FALSE
              )
            }
          }
        }
      }

      if (length(rows) == 0) {
        return(empty)
      }

      out <- do.call(rbind, rows)
      out <- out[!duplicated(out$path), , drop = FALSE]
      rownames(out) <- NULL
      out
    })

    plotly_choices <- reactive({
      df <- plotly_products_df()
      if (is.null(df) || nrow(df) == 0) {
        return(c("No Plotly HTML available" = "__none__"))
      }
      stats::setNames(df$key, df$label)
    })

    selected_plotly_row <- function(i) {
      df <- plotly_products_df()
      if (is.null(df) || nrow(df) == 0) {
        return(NULL)
      }

      selected <- input[[paste0("cell_", i, "_plotly_key")]]
      if (is.null(selected) || length(selected) == 0 || is.na(selected[[1]]) || !nzchar(selected[[1]]) || identical(selected[[1]], "__none__")) {
        selected <- df$key[[1]]
      }

      idx <- which(df$key == selected[[1]])
      if (length(idx) == 0) {
        idx <- 1L
      }

      df[idx[[1]], , drop = FALSE]
    }

    build_plotly_cell <- function(i) {
      row <- selected_plotly_row(i)

      if (is.null(row) || nrow(row) == 0) {
        return(div(
          class = "lstf-info-card-grid",
          div(class = "lstf-info-card-title", paste0("Slot ", i, " · Plotly")),
          div(class = "small-note", "No Plotly HTML products are available yet. Process an LSTF image with FNP02 first.")
        ))
      }

      processed <- last_processed()

      if (is.null(processed) || is.null(processed$data_proc_dir) || !dir.exists(processed$data_proc_dir)) {
        return(div(class = "small-note", "The data_proc folder is not available for serving this Plotly object."))
      }

      resource_path_now <- processed$data_proc_resource_path
      if (is.null(resource_path_now) || length(resource_path_now) == 0 || is.na(resource_path_now[[1]]) || !nzchar(resource_path_now[[1]])) {
        resource_path_now <- data_proc_resource_path
      }

      lstf_set_data_proc_resource_path(processed$data_proc_dir, resource_path = resource_path_now)

      url <- lstf_data_proc_url(
        file_path = row$path[[1]],
        data_proc_dir = processed$data_proc_dir,
        resource_path = resource_path_now
      )

      if (is.null(url) || length(url) == 0 || is.na(url[[1]]) || !nzchar(url[[1]])) {
        return(div(class = "small-note", "The selected Plotly HTML could not be served."))
      }

      png_url <- NULL

      if ("png_path" %in% names(row) && !is.na(row$png_path[[1]]) && nzchar(row$png_path[[1]]) && file.exists(row$png_path[[1]])) {
        png_url <- lstf_data_proc_url(
          file_path = row$png_path[[1]],
          data_proc_dir = processed$data_proc_dir,
          resource_path = resource_path_now
        )
      }

      div(
        class = "lstf-plotly-host",
        tags$iframe(
          src = url,
          class = "lstf-plotly-frame"
        ),
        if (!is.null(png_url) && length(png_url) > 0 && !is.na(png_url[[1]]) && nzchar(png_url[[1]])) {
          tags$img(
            src = png_url,
            class = "lstf-plotly-capture-image",
            alt = "Plotly capture image"
          )
        } else {
          div(
            class = "lstf-plotly-capture-placeholder",
            "This Plotly object has no PNG companion, so the browser may export it as a blank area."
          )
        }
      )
    }


    lstf_value_or_na <- function(x, fallback = "Not available") {
      if (is.null(x) || length(x) == 0 || is.na(x[[1]]) || !nzchar(as.character(x[[1]]))) {
        return(fallback)
      }
      as.character(x[[1]])
    }

    build_selection_info_cell <- function(i) {
      mode_now <- lstf_value_or_na(input$lstf_selection_mode, "latest")
      mode_label <- switch(
        mode_now,
        latest = "Latest available file",
        specific = "Specific UTC file",
        range = "UTC file range",
        mode_now
      )

      position_now <- lstf_value_or_na(input$lstf_position, "EAST")
      search_action_now <- lstf_value_or_na(input$lstf_search_action, "local_download")
      search_action_label <- switch(
        search_action_now,
        local_only = "Local files only",
        local_download = "Local + download missing files",
        search_action_now
      )

      single_date_txt <- tryCatch(as.character(as.Date(input$lstf_single_date_utc)), error = function(e) "Not available")
      date_range_txt <- tryCatch({
        dr <- as.Date(input$lstf_date_range_utc)
        if (length(dr) >= 2 && !any(is.na(dr))) {
          paste(as.character(dr[[1]]), "to", as.character(dr[[2]]))
        } else {
          "Not available"
        }
      }, error = function(e) "Not available")

      time_request <- if (identical(mode_now, "range")) {
        paste0("Date range: ", date_range_txt, " | Hour UTC: ", lstf_value_or_na(input$lstf_hour_utc, "ALL"))
      } else if (identical(mode_now, "specific")) {
        paste0("Date: ", single_date_txt, " | Hour UTC: ", lstf_value_or_na(input$lstf_hour_utc, "ALL"))
      } else {
        "Latest available file"
      }

      candidates <- lstf_candidates()
      n_candidates <- if (is.null(candidates) || !is.data.frame(candidates)) 0L else nrow(candidates)

      selected_file <- lstf_value_or_na(input$lstf_candidate_file, "No file selected")
      selected_base <- if (file.exists(selected_file)) basename(selected_file) else selected_file
      selected_time <- "Not available"
      if (!identical(selected_file, "No file selected") && file.exists(selected_file)) {
        tt_sel <- lstf_parse_goes_start_time_from_file(basename(selected_file))
        if (!is.na(tt_sel)) {
          selected_time <- format(tt_sel, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
        }
      }

      processed_key <- current_key()
      processed_file <- if (is.null(processed_key) || length(processed_key) == 0 || is.na(processed_key[[1]]) || !nzchar(processed_key[[1]])) {
        "No processed file yet"
      } else {
        basename(processed_key[[1]])
      }

      processed_time <- current_file_start_time_utc()
      processed_utc <- if (is.na(processed_time)) "Not available" else format(processed_time, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
      tz_sys <- lstf_system_timezone()
      processed_local <- if (is.na(processed_time)) {
        "Not available"
      } else {
        paste0(format(lubridate::with_tz(processed_time, tz_sys), "%Y-%m-%d %H:%M:%S %Z", tz = tz_sys), " | ", tz_sys)
      }

      last_update_txt <- {
        lu <- last_update()
        if (is.null(lu) || length(lu) == 0 || is.na(lu[[1]])) {
          "Not available"
        } else {
          format(lu[[1]], "%Y-%m-%d %H:%M:%S")
        }
      }

      rows <- list(
        list("Mode", mode_label),
        list("Position", position_now),
        list("Search", search_action_label),
        list("Requested time", time_request),
        list("Available files", as.character(n_candidates)),
        list("Selected file", selected_base),
        list("Selected UTC", selected_time),
        list("Processed file", processed_file),
        list("Processed UTC", processed_utc),
        list("Processed local", processed_local),
        list("Last update", last_update_txt)
      )

      div(
        class = "lstf-info-card-grid",
        div(class = "lstf-info-card-title", paste0("Slot ", i, " · Selection summary")),
        lapply(rows, function(x) {
          div(
            class = "lstf-info-line",
            span(class = "lstf-info-line-name", x[[1]]),
            span(class = "lstf-info-line-value", x[[2]])
          )
        })
      )
    }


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


    build_logo_cell <- function(i) {
      logos <- available_logos

      if (is.null(logos) || !is.data.frame(logos) || nrow(logos) == 0) {
        return(div(
          class = "lstf-logo-card",
          div(class = "lstf-logo-empty", "No logos were found. Check inst/www/logos or LEGION_GOES_LOGOS_DIR.")
        ))
      }

      menu <- div(
        class = "lstf-logo-menu",
        lapply(seq_len(nrow(logos)), function(j) {
          checkboxInput(
            inputId = session$ns(paste0("logo_", i, "_", logos$id[[j]], "_show")),
            label = logos$label[[j]],
            value = TRUE
          )
        })
      )

      objects <- lapply(seq_len(nrow(logos)), function(j) {
        show_input <- input[[paste0("logo_", i, "_", logos$id[[j]], "_show")]]
        if (isFALSE(show_input)) {
          return(NULL)
        }

        default_left <- 14 + ((j - 1L) %% 3L) * 132
        default_top <- 14 + ((j - 1L) %/% 3L) * 84
        default_width <- if (grepl("legion", logos$file[[j]], ignore.case = TRUE)) 160 else 118
        default_height <- if (grepl("legion", logos$file[[j]], ignore.case = TRUE)) 82 else 64

        div(
          class = "lstf-logo-object",
          `data-logo-id` = logos$id[[j]],
          `data-default-left` = as.character(default_left),
          `data-default-top` = as.character(default_top),
          `data-default-width` = as.character(default_width),
          `data-default-height` = as.character(default_height),
          style = sprintf(
            "left:%spx; top:%spx; width:%spx; height:%spx;",
            default_left,
            default_top,
            default_width,
            default_height
          ),
          tags$img(
            src = logos$url[[j]],
            alt = logos$label[[j]],
            draggable = "false"
          ),
          div(class = "lstf-logo-object-resize", title = "Resize logo")
        )
      })

      div(
        class = "lstf-logo-card lstf-cell-card",
        menu,
        div(class = "lstf-logo-canvas", objects)
      )
    }

    for (i in 1:100) {
      local({
        ii <- i

        output[[paste0("cell_", ii, "_ui")]] <- renderUI({
          typ <- cell_type(ii)
          projection <- view_projection(ii)

          cell_type_input <- selectInput(
            inputId = session$ns(paste0("cell_", ii, "_type")),
            label = "Content",
            choices = c(
              "Map" = "map",
              "Selection summary" = "selection_info",
              "Information" = "info",
              "Logos" = "logos",
              "Plotly" = "plotly",
              "Temperature series" = "temperature_series",
              "Empty" = "empty"
            ),
            selected = typ,
            width = "100%",
            selectize = FALSE
          )

          map_projection_input <- selectInput(
            inputId = session$ns(paste0("view_", ii, "_projection")),
            label = "Projection",
            choices = PROJECTION_CHOICES,
            selected = projection,
            width = "100%",
            selectize = FALSE
          )

          info_preset_input <- selectInput(
            inputId = session$ns(paste0("cell_", ii, "_info_preset")),
            label = "Information",
            choices = c(
              "Time + stats" = "summary",
              "Time only" = "time",
              "Stats only" = "stats",
              "Status" = "status"
            ),
            selected = info_preset(ii),
            width = "100%",
            selectize = FALSE
          )

          plotly_input <- selectInput(
            inputId = session$ns(paste0("cell_", ii, "_plotly_key")),
            label = "Plotly object",
            choices = plotly_choices(),
            selected = {
              current_plotly <- input[[paste0("cell_", ii, "_plotly_key")]]
              choices_now <- plotly_choices()
              if (!is.null(current_plotly) && length(current_plotly) > 0 && current_plotly[[1]] %in% unname(choices_now)) {
                current_plotly[[1]]
              } else {
                unname(choices_now[[1]])
              }
            },
            width = "100%",
            selectize = FALSE
          )

          temperature_series_mode_input <- selectInput(
            inputId = session$ns(paste0("cell_", ii, "_temperature_series_mode")),
            label = "Series",
            choices = c(
              "Complete series + current point" = "complete",
              "From start to current frame" = "to_current"
            ),
            selected = temperature_series_mode(ii),
            width = "100%",
            selectize = FALSE
          )

          map_lstf_input <- div(
            class = "lstf-cell-map-lstf",
            checkboxInput(
              inputId = session$ns(paste0("view_", ii, "_show_lstf")),
              label = "Show LSTF overlay",
              value = TRUE
            )
          )

          map_countries_input <- div(
            class = "lstf-cell-map-countries",
            checkboxInput(
              inputId = session$ns(paste0("view_", ii, "_countries")),
              label = "International borders",
              value = FALSE
            )
          )

          map_layers_input <- div(
            class = "lstf-cell-map-layers",
            checkboxGroupInput(
              inputId = session$ns(paste0("view_", ii, "_reference_layers")),
              label = "More layers",
              choices = c(
                "Administrative borders" = "admin1",
                "Capitals" = "capitals"
              ),
              selected = character()
            )
          )

          map_more_menu_input <- div(
            class = "lstf-map-more-wrap",
            tags$button(
              class = "lstf-map-more-btn",
              type = "button",
              onclick = paste0("lstf_toggleFloatingMenu_", js_id, "('", session$ns(paste0("view_", ii, "_more_menu")), "')"),
              "More"
            ),
            div(
              id = session$ns(paste0("view_", ii, "_more_menu")),
              class = "lstf-map-more-popover",
              div(class = "lstf-map-more-title", paste0("Map ", sprintf("%03d", ii), " options")),
              map_lstf_input,
              map_layers_input,
              div(
                class = "small-note",
                "These controls affect only this map when Coordinate maps is disabled."
              )
            )
          )

          if (identical(typ, "selection_info")) {
            return(div(
              class = "lstf-info-card lstf-cell-card",
              div(
                class = "lstf-cell-card-header lstf-cell-card-header-info",
                div(class = "lstf-cell-slot-label", paste0("#", sprintf("%03d", ii))),
                cell_type_input,
                div(class = "lstf-card-badge", "SELECTION")
              ),
              div(
                class = "lstf-cell-card-body",
                uiOutput(session$ns(paste0("layout_selection_info_cell_", ii)))
              )
            ))
          }

          if (identical(typ, "info")) {
            return(div(
              class = "lstf-info-card lstf-cell-card",
              div(
                class = "lstf-cell-card-header lstf-cell-card-header-info",
                div(class = "lstf-cell-slot-label", paste0("#", sprintf("%03d", ii))),
                cell_type_input,
                info_preset_input
              ),
              div(
                class = "lstf-cell-card-body",
                uiOutput(session$ns(paste0("layout_info_cell_", ii)))
              )
            ))
          }

          if (identical(typ, "logos")) {
            return(div(
              class = "lstf-info-card lstf-cell-card",
              div(
                class = "lstf-cell-card-header lstf-cell-card-header-info",
                div(class = "lstf-cell-slot-label", paste0("#", sprintf("%03d", ii))),
                cell_type_input,
                div(class = "lstf-card-badge", "LOGOS")
              ),
              div(
                class = "lstf-cell-card-body",
                uiOutput(session$ns(paste0("layout_logo_cell_", ii)))
              )
            ))
          }

          if (identical(typ, "plotly")) {
            return(div(
              class = "lstf-info-card lstf-cell-card",
              div(
                class = "lstf-cell-card-header lstf-cell-card-header-info",
                div(class = "lstf-cell-slot-label", paste0("#", sprintf("%03d", ii))),
                cell_type_input,
                plotly_input
              ),
              div(
                class = "lstf-cell-card-body",
                uiOutput(session$ns(paste0("layout_plotly_cell_", ii)))
              )
            ))
          }

          if (identical(typ, "temperature_series")) {
            return(div(
              class = "lstf-info-card lstf-cell-card",
              div(
                class = "lstf-cell-card-header lstf-cell-card-header-info",
                div(class = "lstf-cell-slot-label", paste0("#", sprintf("%03d", ii))),
                cell_type_input,
                temperature_series_mode_input
              ),
              div(
                class = "lstf-cell-card-body",
                uiOutput(session$ns(paste0("layout_temperature_series_cell_", ii)))
              )
            ))
          }

          if (identical(typ, "empty")) {
            return(div(
              class = "lstf-empty-card lstf-cell-card",
              div(
                class = "lstf-cell-card-header lstf-cell-card-header-empty",
                div(class = "lstf-cell-slot-label", paste0("#", sprintf("%03d", ii))),
                cell_type_input,
                div(class = "lstf-card-badge", "EMPTY")
              ),
              div(class = "lstf-empty-message", paste0("Slot ", ii, " is empty"))
            ))
          }

          div(
            class = "lstf-map-card lstf-cell-card",
            div(
              class = "lstf-cell-card-header lstf-cell-card-header-map",
              div(class = "lstf-cell-slot-label", paste0("#", sprintf("%03d", ii))),
              cell_type_input,
              map_projection_input,
              uiOutput(session$ns(paste0("cell_", ii, "_base_ui"))),
              map_countries_input,
              map_more_menu_input
            ),
            leafletOutput(session$ns(paste0("map_", ii)), height = "100%")
          )
        })

        output[[paste0("cell_", ii, "_title")]] <- renderText({
          typ <- cell_type(ii)
          typ_label <- switch(
            typ,
            map = "Map",
            selection_info = "Selection summary",
            info = "Information",
            logos = "Logos",
            plotly = "Plotly",
            temperature_series = "Temperature series",
            empty = "Empty",
            "Unknown"
          )
          paste0("Instance ", sprintf("%03d", ii), " - ", typ_label)
        })

        output[[paste0("layout_selection_info_cell_", ii)]] <- renderUI({
          build_selection_info_cell(ii)
        })

        output[[paste0("layout_info_cell_", ii)]] <- renderUI({
          build_layout_info_cell(ii)
        })

        output[[paste0("layout_logo_cell_", ii)]] <- renderUI({
          build_logo_cell(ii)
        })

        output[[paste0("layout_plotly_cell_", ii)]] <- renderUI({
          build_plotly_cell(ii)
        })

        output[[paste0("layout_temperature_series_cell_", ii)]] <- renderUI({
          build_temperature_series_cell(ii)
        })

        if (requireNamespace("plotly", quietly = TRUE)) {
          output[[paste0("temperature_series_plot_", ii)]] <- plotly::renderPlotly({
            req(identical(cell_type(ii), "temperature_series"))

            mode <- temperature_series_mode(ii)
            df <- lstf_temporal_temperature_data()

            if (is.null(df) || !is.data.frame(df) || nrow(df) == 0 || !requireNamespace("plotly", quietly = TRUE)) {
              return(NULL)
            }

            idx_now <- suppressWarnings(as.integer(input$lstf_visual_file_index))

            if (length(idx_now) == 0 || is.na(idx_now[[1]])) {
              idx_now <- df$index[[nrow(df)]]
            }

            current_row <- df[df$index == idx_now, , drop = FALSE]

            if (nrow(current_row) == 0) {
              current_row <- df[which.min(abs(df$index - idx_now)), , drop = FALSE]
            }

            current_time <- current_row$time_utc[[1]]

            # Fixed axes for both chart modes.
            # This prevents visual jumps when moving from frame to frame:
            # the chart area, x-axis limits and y-axis limits are always defined
            # by the full temporal series, not by the currently highlighted subset.
            x_min <- min(df$time_utc, na.rm = TRUE)
            x_max <- max(df$time_utc, na.rm = TRUE)
            y_min <- min(df$mean_c, na.rm = TRUE)
            y_max <- max(df$mean_c, na.rm = TRUE)

            if (is.finite(y_min) && is.finite(y_max)) {
              y_pad <- (y_max - y_min) * 0.08

              if (!is.finite(y_pad) || y_pad <= 0) {
                y_pad <- max(abs(y_min), 1) * 0.05
              }

              y_axis_range <- c(y_min - y_pad, y_max + y_pad)
            } else {
              y_axis_range <- NULL
            }

            if (!is.na(x_min) && !is.na(x_max)) {
              if (identical(as.numeric(x_min), as.numeric(x_max))) {
                x_axis_range <- c(x_min - 60, x_max + 60)
              } else {
                x_pad <- as.numeric(difftime(x_max, x_min, units = "secs")) * 0.02
                x_axis_range <- c(x_min - x_pad, x_max + x_pad)
              }
            } else {
              x_axis_range <- NULL
            }

            hover_txt_all <- paste0(
              "Frame: ", sprintf("%03d", df$index),
              "<br>UTC: ", format(df$time_utc, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
              "<br>Mean temperature: ", round(df$mean_c, 3), " °C",
              "<br>File: ", df$file
            )

            title_txt <- if (identical(mode, "to_current")) {
              "Mean temperature · progression to current frame"
            } else {
              "Mean temperature · complete temporal series"
            }

            if (identical(mode, "to_current") && nrow(current_row) > 0) {
              # Keep the full time axis and complete curve geometry.
              # Future frames are shown as a faint reference; the already reached
              # segment is drawn strongly on top.
              elapsed_df <- df[df$time_utc <= current_time, , drop = FALSE]

              hover_txt_elapsed <- paste0(
                "Frame: ", sprintf("%03d", elapsed_df$index),
                "<br>UTC: ", format(elapsed_df$time_utc, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                "<br>Mean temperature: ", round(elapsed_df$mean_c, 3), " °C",
                "<br>File: ", elapsed_df$file
              )

              p <- plotly::plot_ly() %>%
                plotly::add_trace(
                  data = df,
                  x = ~time_utc,
                  y = ~mean_c,
                  type = "scatter",
                  mode = "lines+markers",
                  text = hover_txt_all,
                  hoverinfo = "text",
                  name = "Complete series reference",
                  opacity = 0.26,
                  line = list(color = "#94a3b8", width = 2, dash = "dot"),
                  marker = list(size = 5, color = "#94a3b8")
                ) %>%
                plotly::add_trace(
                  data = elapsed_df,
                  x = ~time_utc,
                  y = ~mean_c,
                  type = "scatter",
                  mode = "lines+markers",
                  text = hover_txt_elapsed,
                  hoverinfo = "text",
                  name = "Reached frames",
                  line = list(color = "#2563eb", width = 3),
                  marker = list(size = 7, color = "#2563eb")
                )
            } else {
              p <- plotly::plot_ly(
                data = df,
                x = ~time_utc,
                y = ~mean_c,
                type = "scatter",
                mode = "lines+markers",
                text = hover_txt_all,
                hoverinfo = "text",
                name = "Mean temperature",
                line = list(color = "#2563eb", width = 3),
                marker = list(size = 7, color = "#2563eb")
              )
            }

            if (nrow(current_row) > 0) {
              current_hover <- paste0(
                "CURRENT FRAME",
                "<br>Frame: ", sprintf("%03d", current_row$index),
                "<br>UTC: ", format(current_row$time_utc, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                "<br>Mean temperature: ", round(current_row$mean_c, 3), " °C",
                "<br>File: ", current_row$file
              )

              p <- plotly::add_trace(
                p,
                data = current_row,
                x = ~time_utc,
                y = ~mean_c,
                type = "scatter",
                mode = "markers",
                marker = list(
                  size = 18,
                  symbol = "circle-open",
                  color = "#ffffff",
                  line = list(color = "#f97316", width = 4)
                ),
                text = current_hover,
                hoverinfo = "text",
                name = "Current image",
                inherit = FALSE
              )
            }

            plotly::layout(
              p,
              title = list(
                text = title_txt,
                x = 0.02,
                xanchor = "left",
                font = list(size = 14, color = "#0f172a")
              ),
              font = list(
                family = "Inter, Arial, sans-serif",
                color = "#0f172a",
                size = 11
              ),
              xaxis = list(
                title = list(text = "UTC time", font = list(size = 12, color = "#334155")),
                range = x_axis_range,
                autorange = FALSE,
                showgrid = TRUE,
                gridcolor = "rgba(148, 163, 184, 0.28)",
                zeroline = FALSE,
                linecolor = "rgba(15, 23, 42, 0.45)",
                tickfont = list(size = 10, color = "#475569")
              ),
              yaxis = list(
                title = list(text = "Mean temperature (°C)", font = list(size = 12, color = "#334155")),
                range = y_axis_range,
                autorange = FALSE,
                showgrid = TRUE,
                gridcolor = "rgba(148, 163, 184, 0.28)",
                zeroline = FALSE,
                linecolor = "rgba(15, 23, 42, 0.45)",
                tickfont = list(size = 10, color = "#475569")
              ),
              margin = list(l = 62, r = 22, t = 50, b = 58),
              legend = list(
                orientation = "h",
                x = 0,
                y = -0.22,
                font = list(size = 10, color = "#334155"),
                bgcolor = "rgba(255,255,255,0.82)"
              ),
              hoverlabel = list(
                bgcolor = "#ffffff",
                bordercolor = "rgba(15,23,42,0.18)",
                font = list(color = "#0f172a")
              ),
              paper_bgcolor = "#ffffff",
              plot_bgcolor = "#ffffff"
            ) %>%
              plotly::config(
                displaylogo = FALSE,
                responsive = TRUE
              )
          })
        } else {
          output[[paste0("temperature_series_plot_", ii)]] <- renderUI({
            NULL
          })
        }

        output[[paste0("map_", ii)]] <- renderLeaflet({
          req(identical(cell_type(ii), "map"))

          # Stable mode:
          # Rebuild the Leaflet widget when the displayed PNG changes.
          # This is heavier and flashes more, but WGS84/GOES original enter through
          # the first-overlay path that is known to align correctly.
          non_mercator_map_rebuild_version()

          # Reset workspace must also force a new Leaflet widget. Otherwise Shiny can
          # reuse the previous map_1 widget after removeUI/insertUI and WGS84 may be
          # measured as a square container.
          workspace$reset_token

          build_view_leaflet(ii)
        })

        outputOptions(output, paste0("temperature_series_plot_", ii), suspendWhenHidden = FALSE)
        outputOptions(output, paste0("map_", ii), suspendWhenHidden = TRUE)
      })
    }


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
        lstf_safe_show_notification(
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
        lstf_safe_show_notification(
          paste0("Screenshot saved: ", normalizePath(map_screenshot_png, winslash = "/", mustWork = FALSE)),
          type = "message",
          duration = 5
        )
      } else {
        lstf_safe_show_notification(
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
    outputOptions(output, "lst_hist_python_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "lst_boxplot_python_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "general_info_table", suspendWhenHidden = FALSE)
    outputOptions(output, "pixel_info_table", suspendWhenHidden = FALSE)
    outputOptions(output, "position_stats_table", suspendWhenHidden = FALSE)
    outputOptions(output, "dispersion_stats_table", suspendWhenHidden = FALSE)
    # Estos outputs viven en paneles ocultos/mostrados por JavaScript.
    # Shiny no siempre detecta ese cambio de visibilidad, así que los mantenemos activos
    # para que Descargas y Screenshot sean menús realmente independientes.
    outputOptions(output, "lstf_download_outputs_list", suspendWhenHidden = FALSE)
    outputOptions(output, "visual_file_selector_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "visual_file_details_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "lstf_candidate_table", suspendWhenHidden = FALSE)
    outputOptions(output, "lstf_candidate_summary", suspendWhenHidden = FALSE)
    outputOptions(output, "process_lstf_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "list_files_button_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "list_files_status_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "lstf_status_inline", suspendWhenHidden = FALSE)
    outputOptions(output, "process_full_status_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "time_file_close_refresh_ui", suspendWhenHidden = FALSE)

    lstf_process_and_load <- function(
    nc_file,
    source_label = basename(nc_file),
    progress_title = "Processing GOES LSTF",
    reset_log = TRUE
    ) {
      if (is.null(nc_file) || length(nc_file) == 0 || !nzchar(nc_file[[1]])) {
        lstf_safe_show_notification("No LSTF file is selected for processing.", type = "warning", duration = 6)
        return(invisible(FALSE))
      }

      if (!file.exists(nc_file[[1]])) {
        lstf_safe_show_notification("The selected file no longer exists.", type = "error", duration = 8)
        return(invisible(FALSE))
      }

      nc_file <- normalizePath(nc_file[[1]], winslash = "/", mustWork = TRUE)

      if (!lstf_path_is_inside_dir(nc_file, download_dir)) {
        lstf_safe_show_notification("The selected file is outside the configured data_raw folder.", type = "error", duration = 8)
        return(invisible(FALSE))
      }

      status_log <- if (isTRUE(reset_log)) {
        character()
      } else {
        current_status <- status_text()
        if (is.null(current_status) || !nzchar(current_status)) {
          character()
        } else {
          strsplit(current_status, "\n", fixed = FALSE)[[1]]
        }
      }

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
      on.exit({
        if (isTRUE(lstf_file_locked())) {
          lstf_set_selection_inputs_enabled(FALSE)
        } else {
          lstf_set_selection_inputs_enabled(TRUE)
        }
      }, add = TRUE)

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

          lstf_safe_show_notification(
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
        progress_status("Loading PNG products from data_proc into all active map views...")

        current_key(info$key)
        current_path(info$path)
        last_update(Sys.time())
        last_processed(info$processed)
        lstf_schedule_non_mercator_map_rebuild(delay = 0.05)
        info_path_norm <- normalizePath(info$path, winslash = "/", mustWork = FALSE)
        lstf_processed_paths(unique(c(lstf_processed_paths(), info_path_norm)))

        info_map <- isolate(lstf_processed_info_by_path())
        if (is.null(info_map) || !is.list(info_map)) {
          info_map <- list()
        }
        info_map[[info_path_norm]] <- info
        lstf_processed_info_by_path(info_map)

        stats_source_file(basename(info$key))

        projection <- isolate(input$map_projection)

        if (is.null(projection)) {
          projection <- DEFAULT_PROJECTION
        }

        show_lstf_now <- isolate(isTRUE(input$show_lstf))

        session$sendCustomMessage(
          type = session$ns("reload-lstf"),
          message = list(
            url = selected_lstf_url(projection, info$processed),
            urls = list(
              goes = selected_lstf_url("goes", info$processed),
              wgs84 = selected_lstf_url("wgs84", info$processed),
              mercator = selected_lstf_url("mercator", info$processed)
            ),
            boundsByProjection = list(
              goes = map_bounds_for_projection("goes", info$processed),
              wgs84 = map_bounds_for_projection("wgs84", info$processed),
              mercator = map_bounds_for_projection("mercator", info$processed)
            ),
            visible = show_lstf_now,
            stableRebuildNonMercator = TRUE,
            fastOverlayOnly = FALSE,
            forceLeafletRebuild = TRUE,
            projection = projection,
            nrow = info$processed$original_nrow,
            ncol = info$processed$original_ncol
          )
        )

        progress_status("Image loaded into the active map views.")

        lstf_safe_show_notification(
          paste("LSTF image processed with Python pipeline:", basename(info$key)),
          type = "message",
          duration = 6
        )

        ok <- TRUE
      })

      invisible(ok)
    }


    lstf_existing_files_for_debug <- function(dir_path, pattern = NULL, max_files = 80) {
      if (is.null(dir_path) || length(dir_path) == 0 || is.na(dir_path[[1]]) || !nzchar(dir_path[[1]]) || !dir.exists(dir_path[[1]])) {
        return(character())
      }

      files <- list.files(
        dir_path[[1]],
        pattern = pattern,
        full.names = TRUE,
        recursive = FALSE,
        all.files = FALSE,
        no.. = TRUE
      )

      files <- files[file.exists(files)]

      if (length(files) == 0) {
        return(character())
      }

      files <- files[order(file.info(files)$mtime, decreasing = TRUE)]
      utils::head(normalizePath(files, winslash = "/", mustWork = FALSE), max_files)
    }

    lstf_file_debug_line <- function(path) {
      if (is.null(path) || length(path) == 0 || is.na(path[[1]]) || !nzchar(path[[1]])) {
        return("<empty>")
      }

      exists_now <- file.exists(path[[1]])
      size_now <- if (exists_now) file.info(path[[1]])$size else NA_real_
      mtime_now <- if (exists_now) as.character(file.info(path[[1]])$mtime) else NA_character_

      paste0(
        basename(path[[1]]),
        " | exists=", exists_now,
        " | size=", ifelse(is.na(size_now), "NA", size_now),
        " bytes | modified=", ifelse(is.na(mtime_now), "NA", mtime_now),
        "\n    ",
        normalizePath(path[[1]], winslash = "/", mustWork = FALSE)
      )
    }

    output$screenshot_storage_info <- renderText({
      invalidateLater(1000, session)

      frame_files_state <- series_capture$files
      frame_files_state <- frame_files_state[!is.na(frame_files_state) & nzchar(frame_files_state)]
      frame_files_state <- normalizePath(frame_files_state, winslash = "/", mustWork = FALSE)

      frames_dir_now <- series_capture$frames_dir
      frames_dir_pngs <- lstf_existing_files_for_debug(frames_dir_now, pattern = "\\.(png|PNG)$", max_files = 80)
      tempdir_pngs <- lstf_existing_files_for_debug(tempdir(), pattern = "\\.(png|PNG)$", max_files = 30)
      tempdir_zips <- lstf_existing_files_for_debug(tempdir(), pattern = "\\.(zip|ZIP)$", max_files = 20)
      tempdir_mp4s <- lstf_existing_files_for_debug(tempdir(), pattern = "\\.(mp4|MP4)$", max_files = 20)

      lines <- c(
        "SINGLE WORKSPACE SCREENSHOT",
        paste0("  Path: ", normalizePath(map_screenshot_png, winslash = "/", mustWork = FALSE)),
        paste0("  Exists: ", file.exists(map_screenshot_png)),
        if (file.exists(map_screenshot_png)) {
          paste0("  Size: ", file.info(map_screenshot_png)$size, " bytes")
        } else {
          "  Size: NA"
        },
        "",
        "TEMPORAL SERIES",
        paste0("  Active: ", isTRUE(series_capture$active)),
        paste0("  Status: ", series_capture$status),
        paste0("  PNG state: ", series_capture$png_state),
        paste0("  PNG status: ", series_capture$png_status),
        paste0("  PNG capture scale: ", lstf_png_capture_scale(), "x"),
        paste0("  Frames directory: ", ifelse(is.null(frames_dir_now) || is.na(frames_dir_now) || !nzchar(frames_dir_now), "<not created yet>", normalizePath(frames_dir_now, winslash = "/", mustWork = FALSE))),
        paste0("  Frames directory exists: ", !is.null(frames_dir_now) && nzchar(frames_dir_now) && dir.exists(frames_dir_now)),
        paste0("  Frames registered in app state: ", length(frame_files_state)),
        paste0("  PNG files found in frames directory: ", length(frames_dir_pngs)),
        paste0("  Last ZIP created: ", ifelse(is.null(series_capture$last_zip) || is.na(series_capture$last_zip) || !nzchar(series_capture$last_zip), "<none>", normalizePath(series_capture$last_zip, winslash = "/", mustWork = FALSE))),
        paste0("  Last ZIP exists: ", !is.null(series_capture$last_zip) && nzchar(series_capture$last_zip) && file.exists(series_capture$last_zip)),
        "",
        "MP4 VIDEO",
        paste0("  State: ", series_capture$mp4_state),
        paste0("  Status: ", series_capture$mp4_status),
        paste0("  Frame duration: ", lstf_mp4_frame_duration_sec(), " second(s) per PNG"),
        paste0("  Equivalent fps: ", round(lstf_mp4_fps_from_duration(lstf_mp4_frame_duration_sec()), 3)),
        paste0("  Last MP4 created: ", ifelse(is.null(series_capture$last_mp4) || is.na(series_capture$last_mp4) || !nzchar(series_capture$last_mp4), "<none>", normalizePath(series_capture$last_mp4, winslash = "/", mustWork = FALSE))),
        paste0("  Last MP4 exists: ", !is.null(series_capture$last_mp4) && nzchar(series_capture$last_mp4) && file.exists(series_capture$last_mp4)),
        if (!is.null(series_capture$last_mp4) && nzchar(series_capture$last_mp4) && file.exists(series_capture$last_mp4)) {
          paste0("  Last MP4 size: ", file.info(series_capture$last_mp4)$size, " bytes")
        } else {
          "  Last MP4 size: NA"
        },
        "",
        "REGISTERED FRAME FILES"
      )

      if (length(frame_files_state) > 0) {
        lines <- c(lines, paste0("  - ", vapply(frame_files_state, lstf_file_debug_line, character(1))))
      } else {
        lines <- c(lines, "  <none registered>")
      }

      lines <- c(lines, "", "PNG FILES FOUND IN FRAMES DIRECTORY")

      if (length(frames_dir_pngs) > 0) {
        lines <- c(lines, paste0("  - ", vapply(frames_dir_pngs, lstf_file_debug_line, character(1))))
      } else {
        lines <- c(lines, "  <none found>")
      }

      lines <- c(lines, "", "RECENT PNG FILES IN tempdir()")

      if (length(tempdir_pngs) > 0) {
        lines <- c(lines, paste0("  - ", vapply(tempdir_pngs, lstf_file_debug_line, character(1))))
      } else {
        lines <- c(lines, "  <none found>")
      }

      lines <- c(lines, "", "RECENT ZIP FILES IN tempdir()")

      if (length(tempdir_zips) > 0) {
        lines <- c(lines, paste0("  - ", vapply(tempdir_zips, lstf_file_debug_line, character(1))))
      } else {
        lines <- c(lines, "  <none found>")
      }

      lines <- c(lines, "", "RECENT MP4 FILES IN tempdir()")

      if (length(tempdir_mp4s) > 0) {
        lines <- c(lines, paste0("  - ", vapply(tempdir_mp4s, lstf_file_debug_line, character(1))))
      } else {
        lines <- c(lines, "  <none found>")
      }

      paste(lines, collapse = "\n")
    })


    outputOptions(output, "screenshot_storage_info", suspendWhenHidden = FALSE)

    write_screenshot_data_url <- function(data_url, output_file) {
      if (is.null(data_url) || length(data_url) == 0 || !nzchar(data_url[[1]])) {
        stop("Empty screenshot data URL.")
      }

      payload <- sub("^data:image/png;base64,", "", data_url[[1]])
      dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)

      base64enc::base64decode(
        what = payload,
        output = output_file
      )

      if (!file.exists(output_file) || is.na(file.info(output_file)$size) || file.info(output_file)$size <= 0) {
        stop("The screenshot PNG was not written correctly.")
      }

      normalizePath(output_file, winslash = "/", mustWork = TRUE)
    }

    safe_frame_name <- function(i, candidate_row) {
      tt <- candidate_row$start_time_utc[[1]]
      stamp <- if (!is.null(tt) && !is.na(tt)) {
        format(tt, "%Y%m%d_%H%M%SUTC", tz = "UTC")
      } else {
        tools::file_path_sans_ext(basename(candidate_row$path[[1]]))
      }

      lstf_sanitize_download_filename(
        paste0("frame_", sprintf("%03d", i), "_", stamp, ".png"),
        fallback = paste0("frame_", sprintf("%03d", i), ".png")
      )
    }

    lstf_png_capture_scale <- function() {
      x <- suppressWarnings(as.numeric(isolate(input$png_capture_scale)))

      if (length(x) == 0 || is.na(x[[1]]) || x[[1]] <= 0) {
        return(2)
      }

      max(1, min(4, x[[1]]))
    }

    lstf_mp4_frame_duration_sec <- function() {
      x <- suppressWarnings(as.numeric(isolate(input$mp4_frame_duration_sec)))

      if (length(x) == 0 || is.na(x[[1]]) || x[[1]] <= 0) {
        return(0.5)
      }

      max(0.05, min(10, x[[1]]))
    }

    lstf_mp4_fps_from_duration <- function(frame_duration_sec) {
      frame_duration_sec <- suppressWarnings(as.numeric(frame_duration_sec[[1]]))

      if (length(frame_duration_sec) == 0 || is.na(frame_duration_sec) || frame_duration_sec <= 0) {
        frame_duration_sec <- 0.5
      }

      fps <- 1 / frame_duration_sec
      max(0.1, min(60, fps))
    }


    lstf_series_frame_files <- function() {
      files <- isolate(series_capture$files)
      files <- files[!is.na(files) & nzchar(files) & file.exists(files)]

      frames_dir_now <- isolate(series_capture$frames_dir)

      if (length(files) == 0 && !is.null(frames_dir_now) && nzchar(frames_dir_now) && dir.exists(frames_dir_now)) {
        files <- list.files(
          frames_dir_now,
          pattern = "\\.(png|PNG)$",
          full.names = TRUE,
          recursive = FALSE
        )
        files <- files[file.exists(files)]
      }

      files <- unique(normalizePath(files, winslash = "/", mustWork = FALSE))
      files <- files[order(basename(files))]

      files
    }

    lstf_check_video_file <- function(path) {
      if (is.null(path) || length(path) == 0 || is.na(path[[1]]) || !nzchar(path[[1]]) || !file.exists(path[[1]])) {
        return(FALSE)
      }

      size_now <- file.info(path[[1]])$size
      !is.na(size_now) && size_now > 0
    }

    lstf_create_series_mp4_file <- function(frame_duration_sec = 0.5, fps = NULL) {
      if (!is.null(fps)) {
        fps <- suppressWarnings(as.numeric(fps[[1]]))
      } else {
        frame_duration_sec <- suppressWarnings(as.numeric(frame_duration_sec[[1]]))

        if (length(frame_duration_sec) == 0 || is.na(frame_duration_sec) || frame_duration_sec <= 0) {
          frame_duration_sec <- 0.5
        }

        fps <- lstf_mp4_fps_from_duration(frame_duration_sec)
      }

      if (length(fps) == 0 || is.na(fps) || fps <= 0) {
        fps <- 2
      }

      frames <- lstf_series_frame_files()

      if (length(frames) == 0) {
        stop("No PNG frames are available. Generate temporal PNG frames first.")
      }

      staging_dir <- file.path(
        tempdir(),
        paste0("lstf_mp4_frames_", session$token, "_", format(Sys.time(), "%Y%m%d_%H%M%S"))
      )

      dir.create(staging_dir, recursive = TRUE, showWarnings = FALSE)

      staged_files <- character(length(frames))

      for (i in seq_along(frames)) {
        staged_files[[i]] <- file.path(staging_dir, sprintf("frame_%06d.png", i))
        ok <- file.copy(
          from = frames[[i]],
          to = staged_files[[i]],
          overwrite = TRUE,
          copy.mode = FALSE,
          copy.date = FALSE
        )

        if (!isTRUE(ok) || !file.exists(staged_files[[i]])) {
          stop("Could not stage PNG frame for MP4: ", frames[[i]])
        }
      }

      output_file <- file.path(
        tempdir(),
        paste0("lstf_workspace_series_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".mp4")
      )

      # H.264 requires even width/height in many players.
      vfilter <- "scale=trunc(iw/2)*2:trunc(ih/2)*2,format=yuv420p"

      av_error <- NULL

      if (requireNamespace("av", quietly = TRUE)) {
        ok_av <- tryCatch({
          av::av_encode_video(
            input = staged_files,
            output = output_file,
            framerate = fps,
            vfilter = vfilter,
            verbose = FALSE
          )

          TRUE
        }, error = function(e) {
          av_error <<- conditionMessage(e)
          FALSE
        })

        if (isTRUE(ok_av) && lstf_check_video_file(output_file)) {
          return(normalizePath(output_file, winslash = "/", mustWork = TRUE))
        }
      }

      ffmpeg <- Sys.which("ffmpeg")

      if (!nzchar(ffmpeg)) {
        msg <- "Could not create MP4. Install the R package 'av' or make ffmpeg available in PATH."

        if (!is.null(av_error) && nzchar(av_error)) {
          msg <- paste0(msg, " av error: ", av_error)
        }

        stop(msg)
      }

      input_pattern <- file.path(staging_dir, "frame_%06d.png")

      args <- c(
        "-y",
        "-framerate", as.character(fps),
        "-i", normalizePath(input_pattern, winslash = "/", mustWork = FALSE),
        "-vf", vfilter,
        "-c:v", "libx264",
        "-preset", "medium",
        "-crf", "20",
        "-pix_fmt", "yuv420p",
        "-movflags", "+faststart",
        normalizePath(output_file, winslash = "/", mustWork = FALSE)
      )

      stdout_file <- file.path(staging_dir, "ffmpeg_stdout.txt")
      stderr_file <- file.path(staging_dir, "ffmpeg_stderr.txt")

      status <- tryCatch({
        system2(
          command = ffmpeg,
          args = args,
          stdout = stdout_file,
          stderr = stderr_file
        )
      }, error = function(e) {
        paste0("system2 error: ", conditionMessage(e))
      })

      if (!identical(status, 0L) || !lstf_check_video_file(output_file)) {
        stderr_txt <- if (file.exists(stderr_file)) {
          paste(readLines(stderr_file, warn = FALSE), collapse = "\n")
        } else {
          ""
        }

        stop(
          "ffmpeg could not create the MP4. Status: ",
          as.character(status),
          if (nzchar(stderr_txt)) paste0("\nffmpeg stderr:\n", stderr_txt) else ""
        )
      }

      normalizePath(output_file, winslash = "/", mustWork = TRUE)
    }


    lstf_freeze_map_views <- function() {
      session$sendCustomMessage(
        type = session$ns("freeze-map-views"),
        message = list(nonce = runif(1))
      )
    }

    lstf_restore_frozen_map_views <- function(delay = 0) {
      session$sendCustomMessage(
        type = session$ns("restore-frozen-map-views"),
        message = list(delay = delay, nonce = runif(1))
      )
    }

    lstf_unfreeze_map_views <- function() {
      session$sendCustomMessage(
        type = session$ns("unfreeze-map-views"),
        message = list(nonce = runif(1))
      )
    }


    series_capture_guard_update <- function(
    show = TRUE,
    title = "Generating PNG series",
    message = "",
    progress = "",
    countdown = "",
    submessage = "The workspace remains visible behind this transparent protection layer. Please do not interact until the process finishes.",
    canClose = FALSE,
    canStop = TRUE
    ) {
      session$sendCustomMessage(
        type = session$ns("series-capture-guard"),
        message = list(
          show = isTRUE(show),
          title = title,
          message = message,
          progress = progress,
          countdown = countdown,
          submessage = submessage,
          canClose = isTRUE(canClose),
          canStop = isTRUE(canStop)
        )
      )
    }

    series_capture_guard_done <- function(message, title = "PNG series finished") {
      series_capture_guard_update(
        show = TRUE,
        title = title,
        message = message,
        progress = paste0("Saved frames: ", length(isolate(series_capture$files)), " / ", isolate(series_capture$total)),
        countdown = "✓",
        submessage = "The process has finished. Review the diagnostics or download the ZIP, then close this protection layer.",
        canClose = TRUE,
        canStop = FALSE
      )
    }

    series_capture_guard_error <- function(message) {
      series_capture_guard_update(
        show = TRUE,
        title = "PNG series stopped",
        message = message,
        progress = paste0("Saved frames: ", length(isolate(series_capture$files)), " / ", isolate(series_capture$total)),
        countdown = "!",
        submessage = "The process stopped. You can close this protection layer and review the console/diagnostics.",
        canClose = TRUE,
        canStop = FALSE
      )
    }

    series_capture_countdown_then_capture <- function(index, total, file_name, step = 5L) {
      if (!isTRUE(isolate(series_capture$active))) {
        return(invisible(FALSE))
      }

      step <- as.integer(step[[1]])

      if (is.na(step) || step < 1L) {
        status_msg <- paste0(
          "Taking workspace screenshot for frame ",
          index,
          " / ",
          total,
          ": ",
          file_name
        )

        series_capture$status <- status_msg
        series_capture$png_state <- "running"
        series_capture$png_status <- status_msg
        lstf_restore_frozen_map_views(delay = 0)

        series_capture_guard_update(
          show = TRUE,
          title = "Capturing workspace",
          message = paste0("Capturing frame ", index, " / ", total),
          progress = paste0("Image ", index, " of ", total),
          countdown = "Screenshot",
          submessage = "The screenshot is being captured now.",
          canClose = FALSE
        )

        session$sendCustomMessage(
          type = session$ns("capture-series-frame"),
          message = list(
            index = index,
            total = total,
            fileName = file_name,
            scale = lstf_png_capture_scale(),
            delay = 2500
          )
        )

        return(invisible(TRUE))
      }

      status_msg <- paste0(
        "Frame ",
        index,
        " / ",
        total,
        " ready. Screenshot in ",
        step,
        " second(s): ",
        file_name
      )

      series_capture$status <- status_msg
      series_capture$png_state <- "running"
      series_capture$png_status <- status_msg
      lstf_restore_frozen_map_views(delay = 0)

      series_capture_guard_update(
        show = TRUE,
        title = "Preparing screenshot",
        message = paste0("The visual scene was updated for image ", index, " / ", total, "."),
        progress = paste0("Image ", index, " of ", total),
        countdown = as.character(step),
        submessage = "Waiting 5 seconds so maps, information cards and browser rendering can finish before capture.",
        canClose = FALSE
      )

      later::later(
        function() {
          series_capture_countdown_then_capture(index, total, file_name, step = step - 1L)
        },
        delay = 1
      )

      invisible(TRUE)
    }


    process_next_series_capture <- function() {
      if (!isTRUE(isolate(series_capture$active))) {
        return(invisible(FALSE))
      }

      candidates <- isolate(series_capture$candidates)

      if (is.null(candidates) || nrow(candidates) == 0) {
        status_msg <- "No candidates are available for temporal capture."
        series_capture$active <- FALSE
        series_capture$updating_visual <- FALSE
        lstf_ignore_visual_selector(FALSE)
        lstf_auto_visual_index(NULL)
        series_capture$status <- status_msg
        series_capture$png_state <- "error"
        series_capture$png_status <- status_msg
        lstf_unfreeze_map_views()
        series_capture_guard_error(status_msg)
        return(invisible(FALSE))
      }

      next_index <- as.integer(isolate(series_capture$index)) + 1L
      total <- nrow(candidates)

      if (next_index > total) {
        status_msg <- paste0(
          "Temporal capture complete: ",
          length(isolate(series_capture$files)),
          " PNG frame(s) saved."
        )

        series_capture$active <- FALSE
        series_capture$updating_visual <- FALSE
        lstf_ignore_visual_selector(FALSE)
        lstf_auto_visual_index(NULL)
        series_capture$status <- status_msg
        series_capture$png_state <- "done"
        series_capture$png_status <- status_msg
        lstf_unfreeze_map_views()
        series_capture_guard_done(status_msg)
        lstf_safe_show_notification(status_msg, type = "message", duration = 8)
        return(invisible(TRUE))
      }

      candidate <- candidates[next_index, , drop = FALSE]
      frame_file_name <- safe_frame_name(next_index, candidate)

      selected_file <- candidate$path[[1]]
      selected_file <- if (!is.null(selected_file) && !is.na(selected_file) && nzchar(selected_file)) {
        normalizePath(selected_file, winslash = "/", mustWork = FALSE)
      } else {
        ""
      }

      info_map <- isolate(lstf_processed_info_by_path())
      info <- if (nzchar(selected_file) && !is.null(info_map) && is.list(info_map)) {
        info_map[[selected_file]]
      } else {
        NULL
      }

      if (is.null(info)) {
        status_msg <- paste0(
          "Temporal capture stopped: candidate ",
          next_index,
          " has not been processed yet. Run Download and processing before generating PNG frames."
        )

        series_capture$active <- FALSE
        series_capture$updating_visual <- FALSE
        lstf_ignore_visual_selector(FALSE)
        lstf_auto_visual_index(NULL)
        series_capture$status <- status_msg
        series_capture$png_state <- "error"
        series_capture$png_status <- status_msg
        lstf_unfreeze_map_views()
        series_capture_guard_error(status_msg)
        lstf_safe_show_notification(status_msg, type = "error", duration = 10)
        return(invisible(FALSE))
      }

      series_capture$index <- next_index
      series_capture$pending_file_name <- frame_file_name

      status_msg <- paste0(
        "Loading visual scene ",
        next_index,
        " / ",
        total,
        ": ",
        basename(candidate$path[[1]])
      )

      series_capture$status <- status_msg
      series_capture$png_state <- "running"
      series_capture$png_status <- status_msg
      lstf_restore_frozen_map_views(delay = 80)

      series_capture_guard_update(
        show = TRUE,
        title = "Updating visual scene",
        message = status_msg,
        progress = paste0("Image ", next_index, " of ", total),
        countdown = "",
        submessage = "The app is updating the selected file through the same internal visual state used by File actions.",
        canClose = FALSE
      )

      # Update the selector so the UI reflects the current image, but suppress
      # File actions while this automatic series capture is controlling selection.
      series_capture$updating_visual <- TRUE
      lstf_ignore_visual_selector(TRUE)
      lstf_auto_visual_index(as.character(next_index))

      updateSelectInput(
        session,
        "lstf_visual_file_index",
        selected = as.character(next_index)
      )

      ok <- isTRUE(lstf_apply_processed_info_to_maps(info, notify = FALSE))

      if (!isTRUE(ok)) {
        status_msg <- paste0("Temporal capture stopped while loading candidate ", next_index, ".")

        series_capture$active <- FALSE
        series_capture$updating_visual <- FALSE
        lstf_ignore_visual_selector(FALSE)
        lstf_auto_visual_index(NULL)
        series_capture$status <- status_msg
        series_capture$png_state <- "error"
        series_capture$png_status <- status_msg
        lstf_unfreeze_map_views()
        series_capture_guard_error(status_msg)
        lstf_safe_show_notification(status_msg, type = "error", duration = 8)
        return(invisible(FALSE))
      }

      # Wait 5 seconds before screenshot so Leaflet, information cards and browser layout
      # have enough time to repaint.
      series_capture_countdown_then_capture(
        index = next_index,
        total = total,
        file_name = frame_file_name,
        step = 5L
      )

      invisible(TRUE)
    }

    output$capture_series_status <- renderText({
      series_capture$status
    })

    lstf_state_icon <- function(state) {
      switch(
        as.character(state %||% "waiting"),
        waiting = "⏱",
        running = "",
        done = "✓",
        error = "!",
        stopped = "■",
        "⏱"
      )
    }

    output$png_generation_state_ui <- renderUI({
      state <- series_capture$png_state %||% "waiting"
      status <- series_capture$png_status %||% "Waiting for user action."

      title <- switch(
        as.character(state),
        waiting = "PNG: waiting for user action",
        running = "PNG: capturing frames",
        done = "PNG: done",
        error = "PNG: failed",
        stopped = "PNG: stopped",
        "PNG status"
      )

      div(
        class = paste("lstf-process-state-box", state),
        div(class = "lstf-process-state-icon", lstf_state_icon(state)),
        div(
          class = "lstf-process-state-text",
          div(class = "lstf-process-state-title", title),
          div(class = "lstf-process-state-detail", status)
        )
      )
    })

    output$mp4_timing_preview_ui <- renderUI({
      duration <- suppressWarnings(as.numeric(input$mp4_frame_duration_sec))

      if (length(duration) == 0 || is.na(duration[[1]]) || duration[[1]] <= 0) {
        duration <- 0.5
      }

      duration <- max(0.05, min(10, duration[[1]]))
      fps <- lstf_mp4_fps_from_duration(duration)

      div(
        class = "small-note",
        paste0(
          "Equivalent encoding rate: ",
          format(round(fps, 3), trim = TRUE),
          " fps. Each PNG remains visible for approximately ",
          format(round(duration, 3), trim = TRUE),
          " second(s)."
        )
      )
    })


    output$mp4_generation_state_ui <- renderUI({
      state <- series_capture$mp4_state %||% "waiting"
      status <- series_capture$mp4_status %||% "Waiting for generated PNGs."

      title <- switch(
        as.character(state),
        waiting = "MP4: waiting for generated PNGs",
        running = "MP4: creating video",
        done = "MP4: done",
        error = "MP4: failed",
        stopped = "MP4: stopped",
        "MP4 status"
      )

      div(
        class = paste("lstf-process-state-box", state),
        div(class = "lstf-process-state-icon", lstf_state_icon(state)),
        div(
          class = "lstf-process-state-text",
          div(class = "lstf-process-state-title", title),
          div(class = "lstf-process-state-detail", status)
        )
      )
    })

    outputOptions(output, "png_generation_state_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "mp4_generation_state_ui", suspendWhenHidden = FALSE)
    outputOptions(output, "mp4_timing_preview_ui", suspendWhenHidden = FALSE)

    observeEvent(input$capture_series_frames, {
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        lstf_safe_show_notification("Prepare a candidate list first.", type = "warning", duration = 6)
        return()
      }

      info_map <- lstf_processed_info_by_path()

      candidate_paths <- normalizePath(candidates$path, winslash = "/", mustWork = FALSE)
      missing_processed <- candidate_paths[
        !candidate_paths %in% names(info_map %||% list())
      ]

      if (length(missing_processed) > 0) {
        lstf_safe_show_notification(
          paste0(
            "Temporal capture requires processed files. Missing processed outputs for ",
            length(missing_processed),
            " candidate(s). Run Download and processing first."
          ),
          type = "warning",
          duration = 10
        )
        return()
      }

      frames_dir <- file.path(
        tempdir(),
        paste0("lstf_workspace_frames_", session$token, "_", format(Sys.time(), "%Y%m%d_%H%M%S"))
      )
      dir.create(frames_dir, recursive = TRUE, showWarnings = FALSE)

      series_capture$active <- TRUE
      series_capture$candidates <- candidates
      series_capture$index <- 0L
      series_capture$total <- nrow(candidates)
      series_capture$frames_dir <- normalizePath(frames_dir, winslash = "/", mustWork = TRUE)
      series_capture$files <- character()
      series_capture$last_zip <- NULL
      series_capture$last_mp4 <- NULL
      series_capture$png_state <- "running"
      series_capture$png_status <- paste0("Starting PNG capture for ", nrow(candidates), " candidate file(s).")
      series_capture$mp4_state <- "waiting"
      series_capture$mp4_status <- "Waiting for generated PNGs."
      series_capture$pending_file_name <- NULL
      series_capture$updating_visual <- FALSE
      lstf_ignore_visual_selector(FALSE)
      lstf_auto_visual_index(NULL)

      status_msg <- paste0("Starting temporal capture for ", nrow(candidates), " candidate file(s).")
      series_capture$status <- status_msg
      series_capture$png_status <- status_msg
      lstf_freeze_map_views()

      series_capture_guard_update(
        show = TRUE,
        title = "Generating PNG series",
        message = status_msg,
        progress = paste0("Image 0 of ", nrow(candidates)),
        countdown = "",
        submessage = "A transparent protection layer is active. The workspace remains visible while images change behind it.",
        canClose = FALSE
      )

      process_next_series_capture()
    }, ignoreInit = TRUE)

    observeEvent(input$create_series_mp4, {
      frames <- lstf_series_frame_files()

      if (length(frames) == 0) {
        msg <- "No PNG frames are available. Generate temporal PNG frames first."
        series_capture$mp4_state <- "error"
        series_capture$mp4_status <- msg
        lstf_safe_show_notification(msg, type = "warning", duration = 8)
        return()
      }

      frame_duration_sec <- lstf_mp4_frame_duration_sec()
      fps_now <- lstf_mp4_fps_from_duration(frame_duration_sec)

      series_capture$mp4_state <- "running"
      mp4_status_msg <- paste0(
        "Creating MP4 from ",
        length(frames),
        " PNG frame(s). Frame duration: ",
        round(frame_duration_sec, 3),
        " s; encoding rate: ",
        round(fps_now, 3),
        " fps..."
      )
      series_capture$mp4_status <- mp4_status_msg
      status_text(paste0(status_text(), "\n", timestamp_ms(), " - ", mp4_status_msg))

      withProgress(message = "Creating MP4 from PNG frames", value = 0.1, {
        incProgress(0.25, detail = "Preparing frames")

        mp4_path <- tryCatch({
          incProgress(0.45, detail = "Encoding video")
          lstf_create_series_mp4_file(frame_duration_sec = frame_duration_sec)
        }, error = function(e) {
          mp4_status_msg <- paste0("MP4 generation failed: ", conditionMessage(e))
          series_capture$mp4_state <- "error"
          series_capture$mp4_status <- mp4_status_msg
          status_text(paste0(status_text(), "\n", timestamp_ms(), " - ", mp4_status_msg))
          lstf_safe_show_notification(mp4_status_msg, type = "error", duration = 12)
          NULL
        })

        incProgress(0.2, detail = "Finalizing")

        if (!is.null(mp4_path) && file.exists(mp4_path)) {
          series_capture$last_mp4 <- mp4_path
          mp4_status_msg <- paste0(
            "MP4 created with ",
            length(frames),
            " frame(s). Frame duration: ",
            round(frame_duration_sec, 3),
            " s; encoding rate: ",
            round(fps_now, 3),
            " fps. File: ",
            normalizePath(mp4_path, winslash = "/", mustWork = FALSE)
          )

          series_capture$mp4_state <- "done"
          series_capture$mp4_status <- mp4_status_msg
          status_text(paste0(status_text(), "\n", timestamp_ms(), " - ", mp4_status_msg))
          lstf_safe_show_notification("MP4 created. Use Download MP4 to save it.", type = "message", duration = 8)
        }
      })
    }, ignoreInit = TRUE)


    observeEvent(input$stop_capture_series, {
      status_msg <- paste0(
        "Temporal capture stopped. Frames saved so far: ",
        length(isolate(series_capture$files))
      )

      series_capture$active <- FALSE
      series_capture$updating_visual <- FALSE
      lstf_ignore_visual_selector(FALSE)
      lstf_auto_visual_index(NULL)
      series_capture$status <- status_msg
      series_capture$png_state <- "stopped"
      series_capture$png_status <- status_msg
      lstf_unfreeze_map_views()
      series_capture_guard_error(status_msg)
    }, ignoreInit = TRUE)

    observeEvent(input$series_frame_data, {
      if (!isTRUE(isolate(series_capture$active))) {
        return()
      }

      x <- input$series_frame_data
      idx <- as.integer(x$index %||% isolate(series_capture$index))
      file_name <- x$fileName

      if (is.null(file_name) || !nzchar(file_name)) {
        file_name <- paste0("frame_", sprintf("%03d", idx), ".png")
      }

      out_file <- file.path(isolate(series_capture$frames_dir), lstf_sanitize_download_filename(file_name))

      ok <- tryCatch({
        saved <- write_screenshot_data_url(x$data, out_file)
        series_capture$files <- unique(c(isolate(series_capture$files), saved))
        TRUE
      }, error = function(e) {
        status_msg <- paste0("Could not save frame ", idx, ": ", conditionMessage(e))
        series_capture$updating_visual <- FALSE
        lstf_ignore_visual_selector(FALSE)
        lstf_auto_visual_index(NULL)
        series_capture$status <- status_msg
        series_capture$png_state <- "error"
        series_capture$png_status <- status_msg
        lstf_unfreeze_map_views()
        lstf_safe_show_notification(status_msg, type = "error", duration = 8)
        FALSE
      })

      if (!isTRUE(ok)) {
        series_capture$active <- FALSE
        return()
      }

      series_capture$updating_visual <- FALSE
      lstf_ignore_visual_selector(FALSE)
      lstf_auto_visual_index(NULL)

      total_now <- isolate(series_capture$total)
      files_now <- isolate(series_capture$files)

      status_msg <- paste0(
        "Saved frame ", idx, " / ", total_now,
        ". Saved frames: ", length(files_now)
      )

      series_capture$status <- status_msg
      series_capture$png_state <- "running"
      series_capture$png_status <- status_msg
      lstf_restore_frozen_map_views(delay = 0)

      series_capture_guard_update(
        show = TRUE,
        title = "Frame saved",
        message = status_msg,
        progress = paste0("Saved ", length(files_now), " of ", total_now),
        countdown = "✓",
        submessage = "Preparing next image...",
        canClose = FALSE
      )

      later::later(function() {
        process_next_series_capture()
      }, delay = 0.25)
    }, ignoreInit = TRUE)

    observeEvent(input$series_frame_error, {
      series_capture$active <- FALSE
      err <- input$series_frame_error$error
      if (is.null(err) || !nzchar(err)) err <- "Unknown browser capture error."

      status_msg <- paste0("Temporal capture stopped: ", err)

      series_capture$updating_visual <- FALSE
      lstf_ignore_visual_selector(FALSE)
      lstf_auto_visual_index(NULL)
      series_capture$status <- status_msg
      series_capture$png_state <- "error"
      series_capture$png_status <- status_msg
      lstf_unfreeze_map_views()
      series_capture_guard_error(status_msg)
      lstf_safe_show_notification(status_msg, type = "error", duration = 10)
    }, ignoreInit = TRUE)

    output$download_series_mp4 <- downloadHandler(
      filename = function() {
        paste0("lstf_workspace_series_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".mp4")
      },
      content = function(file) {
        mp4_path <- isolate(series_capture$last_mp4)

        if (is.null(mp4_path) || length(mp4_path) == 0 || is.na(mp4_path[[1]]) || !nzchar(mp4_path[[1]]) || !file.exists(mp4_path[[1]])) {
          mp4_path <- lstf_create_series_mp4_file(frame_duration_sec = lstf_mp4_frame_duration_sec())
          series_capture$last_mp4 <- mp4_path
          series_capture$mp4_state <- "done"
          series_capture$mp4_status <- paste0("MP4 created for download: ", normalizePath(mp4_path, winslash = "/", mustWork = FALSE))
        }

        ok <- file.copy(
          from = mp4_path[[1]],
          to = file,
          overwrite = TRUE,
          copy.mode = FALSE,
          copy.date = FALSE
        )

        if (!isTRUE(ok) || !file.exists(file)) {
          stop("Could not copy MP4 to Shiny download path.")
        }

        invisible(file)
      },
      contentType = "video/mp4"
    )


    output$download_series_frames_zip <- downloadHandler(
      filename = function() {
        paste0("lstf_workspace_frames_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip")
      },
      content = function(file) {
        files <- isolate(series_capture$files)
        frames_dir_now <- isolate(series_capture$frames_dir)
        status_now <- isolate(series_capture$status)

        files <- files[!is.na(files) & nzchar(files) & file.exists(files)]

        # If app state missed a frame but the directory exists, recover PNGs from the folder.
        if (length(files) == 0 && !is.null(frames_dir_now) && nzchar(frames_dir_now) && dir.exists(frames_dir_now)) {
          files <- list.files(
            frames_dir_now,
            pattern = "\\.(png|PNG)$",
            full.names = TRUE,
            recursive = FALSE
          )
          files <- files[file.exists(files)]
        }

        files <- unique(normalizePath(files, winslash = "/", mustWork = FALSE))

        if (length(files) == 0) {
          # Avoid Shiny returning an HTML error page as the "download".
          # Create a valid ZIP with a diagnostic README instead.
          diag_dir <- file.path(tempdir(), paste0("lstf_empty_frames_zip_", session$token, "_", format(Sys.time(), "%Y%m%d_%H%M%S")))
          dir.create(diag_dir, recursive = TRUE, showWarnings = FALSE)

          readme <- file.path(diag_dir, "README_no_frames_found.txt")
          writeLines(
            c(
              "No temporal frame PNGs were available when the ZIP was requested.",
              "",
              paste0("Time: ", as.character(Sys.time())),
              paste0("series_capture$status: ", status_now),
              paste0("series_capture$active: ", isTRUE(isolate(series_capture$active))),
              paste0("series_capture$frames_dir: ", ifelse(is.null(frames_dir_now), "<NULL>", frames_dir_now)),
              paste0("frames_dir exists: ", !is.null(frames_dir_now) && nzchar(frames_dir_now) && dir.exists(frames_dir_now)),
              paste0("registered files count: ", length(files)),
              "",
              "Use the Screenshot panel diagnostics in the app to inspect where files are being written."
            ),
            con = readme,
            useBytes = TRUE
          )

          lstf_make_outputs_zip(
            zipfile = file,
            files = readme
          )

          series_capture$last_zip <- normalizePath(file, winslash = "/", mustWork = FALSE)
          return(invisible(file))
        }

        ok <- tryCatch({
          lstf_make_outputs_zip(
            zipfile = file,
            files = files
          )
          TRUE
        }, error = function(e) {
          diag_dir <- file.path(tempdir(), paste0("lstf_failed_frames_zip_", session$token, "_", format(Sys.time(), "%Y%m%d_%H%M%S")))
          dir.create(diag_dir, recursive = TRUE, showWarnings = FALSE)
          readme <- file.path(diag_dir, "README_zip_error.txt")
          writeLines(
            c(
              "The app found PNG frames but failed to create the normal ZIP.",
              "",
              paste0("Error: ", conditionMessage(e)),
              paste0("Time: ", as.character(Sys.time())),
              "",
              "Files that were going to be zipped:",
              files
            ),
            con = readme,
            useBytes = TRUE
          )

          lstf_make_outputs_zip(
            zipfile = file,
            files = readme
          )

          FALSE
        })

        series_capture$last_zip <- normalizePath(file, winslash = "/", mustWork = FALSE)

        if (isTRUE(ok)) {
          series_capture$status <- paste0("ZIP created with ", length(files), " PNG frame(s).")
        } else {
          series_capture$status <- "ZIP fallback created with diagnostic README because normal ZIP creation failed."
        }

        invisible(file)
      },
      contentType = "application/zip"
    )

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

          lstf_safe_show_notification(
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

    observe({
      invalidateLater(500, session)

      if (!isTRUE(lstf_list_job$active) || isTRUE(lstf_list_job$consumed)) {
        return()
      }

      status <- lstf_job_read_json(lstf_list_job$status_path)
      log_txt <- lstf_job_read_log(lstf_list_job$log_path)

      if (nzchar(log_txt)) {
        status_text(log_txt)
      }

      state <- if (!is.null(status) && "state" %in% names(status) && length(status$state) > 0) {
        as.character(status$state[[1]])
      } else {
        "running"
      }

      if (identical(state, "running") || identical(state, "queued")) {
        lstf_list_files_state("listing")
        return()
      }

      if (identical(state, "done")) {
        result <- tryCatch(readRDS(lstf_list_job$result_path), error = function(e) NULL)
        candidates <- lstf_job_result_candidates(result)

        if (is.null(candidates)) {
          lstf_list_files_state("error")
          status_text(paste(
            status_text(),
            paste0(timestamp_ms(), " - ERROR: Worker finished but no valid candidate table was found."),
            sep = "\n"
          ))
          lstf_list_job$active <- FALSE
          lstf_list_job$consumed <- TRUE
          lstf_safe_show_notification("List-files worker finished without a valid result table.", type = "error", duration = 8)
          return()
        }

        lstf_candidates(candidates)
        lstf_list_files_done(TRUE)
        lstf_process_full_done(FALSE)
        lstf_process_full_state("waiting")
        lstf_list_files_state("done")
        local_nc_refresh_counter(local_nc_refresh_counter() + 1L)

        lstf_list_job$active <- FALSE
        lstf_list_job$consumed <- TRUE

        n_candidates <- nrow(candidates)

        status_text(paste(
          status_text(),
          paste0(timestamp_ms(), " - External list-files worker done. Candidates: ", n_candidates),
          sep = "\n"
        ))

        lstf_safe_show_notification(
          paste("LSTF files available:", n_candidates),
          type = if (n_candidates > 0) "message" else "warning",
          duration = 5
        )

        return()
      }

      if (identical(state, "error")) {
        stderr_txt <- lstf_job_read_log(lstf_list_job$stderr_path)
        if (nzchar(stderr_txt)) {
          status_text(paste(status_text(), "\n\nWorker stderr:\n", stderr_txt))
        }

        lstf_list_files_state("error")
        lstf_list_job$active <- FALSE
        lstf_list_job$consumed <- TRUE

        msg <- if (!is.null(status) && "message" %in% names(status)) {
          as.character(status$message[[1]])
        } else {
          "The list-files worker failed."
        }

        lstf_safe_show_notification(msg, type = "error", duration = 10)
        return()
      }

      # Safety net: process ended without status update.
      proc <- lstf_list_job$process
      alive <- tryCatch(!is.null(proc) && isTRUE(proc$is_alive()), error = function(e) FALSE)

      if (!alive) {
        stderr_txt <- lstf_job_read_log(lstf_list_job$stderr_path)
        lstf_list_files_state("error")
        lstf_list_job$active <- FALSE
        lstf_list_job$consumed <- TRUE
        status_text(paste(
          status_text(),
          paste0(timestamp_ms(), " - ERROR: External list-files worker stopped without a final status."),
          if (nzchar(stderr_txt)) paste0("\n\nWorker stderr:\n", stderr_txt) else "",
          sep = "\n"
        ))
        lstf_safe_show_notification("The list-files worker stopped without a final status.", type = "error", duration = 10)
      }
    })


    observe({
      invalidateLater(500, session)

      if (!isTRUE(lstf_process_job$active) || isTRUE(lstf_process_job$consumed)) {
        return()
      }

      status <- lstf_job_read_json(lstf_process_job$status_path)
      log_txt <- lstf_job_read_log(lstf_process_job$log_path)

      if (nzchar(log_txt)) {
        status_text(log_txt)
      }

      state <- if (!is.null(status) && "state" %in% names(status) && length(status$state) > 0) {
        as.character(status$state[[1]])
      } else {
        "running"
      }

      if (identical(state, "running") || identical(state, "queued")) {
        lstf_process_full_state("processing")
        return()
      }

      if (identical(state, "done")) {
        result <- tryCatch(readRDS(lstf_process_job$result_path), error = function(e) NULL)

        if (is.null(result) || !is.list(result)) {
          lstf_process_full_state("error")
          lstf_process_job$active <- FALSE
          lstf_process_job$consumed <- TRUE
          lstf_safe_show_notification("Download/process worker finished without a valid result.", type = "error", duration = 8)
          return()
        }

        if (is.data.frame(result$candidates)) {
          lstf_candidates(result$candidates)
        }

        if (!is.null(result$processed_paths)) {
          lstf_processed_paths(unique(c(lstf_processed_paths(), result$processed_paths)))
        }

        if (!is.null(result$processed_infos) && is.list(result$processed_infos)) {
          info_map <- isolate(lstf_processed_info_by_path())
          if (is.null(info_map) || !is.list(info_map)) {
            info_map <- list()
          }

          for (nm in names(result$processed_infos)) {
            if (!is.null(nm) && nzchar(nm)) {
              nm_norm <- normalizePath(nm, winslash = "/", mustWork = FALSE)
              info_map[[nm_norm]] <- result$processed_infos[[nm]]
            }
          }

          lstf_processed_info_by_path(info_map)
        }

        processed_ok <- suppressWarnings(as.integer(result$processed_ok %||% 0L))
        processed_fail <- suppressWarnings(as.integer(result$processed_fail %||% 0L))

        info <- result$last_info

        if (!is.null(info) && is.list(info) && !is.null(info$processed)) {
          general_info_data(info$processed$general_info)
          pixel_info_data(info$processed$pixel_info)
          position_stats_data(info$processed$position_stats)
          dispersion_stats_data(info$processed$dispersion_stats)

          current_key(info$key)
          current_path(info$path)
          last_update(Sys.time())
          last_processed(info$processed)
          lstf_schedule_non_mercator_map_rebuild(delay = 0.05)
          stats_source_file(basename(info$key))

          projection <- isolate(input$map_projection)

          if (is.null(projection)) {
            projection <- DEFAULT_PROJECTION
          }

          show_lstf_now <- isolate(isTRUE(input$show_lstf))

          session$sendCustomMessage(
            type = session$ns("reload-lstf"),
            message = list(
              url = selected_lstf_url(projection, info$processed),
              urls = list(
                goes = selected_lstf_url("goes", info$processed),
                wgs84 = selected_lstf_url("wgs84", info$processed),
                mercator = selected_lstf_url("mercator", info$processed)
              ),
              boundsByProjection = list(
                goes = map_bounds_for_projection("goes", info$processed),
                wgs84 = map_bounds_for_projection("wgs84", info$processed),
                mercator = map_bounds_for_projection("mercator", info$processed)
              ),
              visible = show_lstf_now,
              stableRebuildNonMercator = FALSE,
              fastOverlayOnly = TRUE,
              projection = projection,
              nrow = info$processed$original_nrow,
              ncol = info$processed$original_ncol
            )
          )
        }

        local_nc_refresh_counter(local_nc_refresh_counter() + 1L)
        lstf_process_job$active <- FALSE
        lstf_process_job$consumed <- TRUE

        if (!is.na(processed_ok) && processed_ok > 0L) {
          lstf_process_full_done(TRUE)
          lstf_process_full_state("done")
        } else {
          lstf_process_full_done(FALSE)
          lstf_process_full_state("error")
        }

        status_text(paste(
          status_text(),
          paste0(timestamp_ms(), " - External download/process worker done. Success: ", processed_ok, "; failed/skipped: ", processed_fail, "."),
          sep = "\n"
        ))

        lstf_safe_show_notification(
          paste0("Download/process finished. Success: ", processed_ok, "; failed/skipped: ", processed_fail),
          type = if (!is.na(processed_fail) && processed_fail == 0L && processed_ok > 0L) "message" else "warning",
          duration = 8
        )

        return()
      }

      if (identical(state, "error")) {
        stderr_txt <- lstf_job_read_log(lstf_process_job$stderr_path)
        if (nzchar(stderr_txt)) {
          status_text(paste(status_text(), "\n\nWorker stderr:\n", stderr_txt))
        }

        lstf_process_full_state("error")
        lstf_process_job$active <- FALSE
        lstf_process_job$consumed <- TRUE

        msg <- if (!is.null(status) && "message" %in% names(status)) {
          as.character(status$message[[1]])
        } else {
          "The download/process worker failed."
        }

        lstf_safe_show_notification(msg, type = "error", duration = 10)
        return()
      }

      proc <- lstf_process_job$process
      alive <- tryCatch(!is.null(proc) && isTRUE(proc$is_alive()), error = function(e) FALSE)

      if (!alive) {
        stderr_txt <- lstf_job_read_log(lstf_process_job$stderr_path)
        lstf_process_full_state("error")
        lstf_process_job$active <- FALSE
        lstf_process_job$consumed <- TRUE
        status_text(paste(
          status_text(),
          paste0(timestamp_ms(), " - ERROR: External download/process worker stopped without a final status."),
          if (nzchar(stderr_txt)) paste0("\n\nWorker stderr:\n", stderr_txt) else "",
          sep = "\n"
        ))
        lstf_safe_show_notification("The download/process worker stopped without a final status.", type = "error", duration = 10)
      }
    })


    observeEvent(input$refresh_lstf, {

      if (!isTRUE(lstf_file_locked())) {
        lstf_candidates(NULL)
        lstf_processed_paths(character())
        lstf_processed_info_by_path(list())
        status_text(paste0(
          timestamp_ms(),
          " - Cannot list files while options are unlocked. Close the lock first."
        ))
        lstf_list_files_state("waiting")
        lstf_safe_show_notification(
          "Close the lock before listing files.",
          type = "warning",
          duration = 6
        )
        return()
      }

      if (isTRUE(lstf_list_files_done())) {
        lstf_list_files_state("done")
        lstf_safe_show_notification(
          "Files are already listed. Open the lock to reset/change the selection.",
          type = "message",
          duration = 5
        )
        return()
      }

      lstf_process_full_done(FALSE)
      lstf_process_full_state("waiting")
      lstf_processed_info_by_path(list())
      lstf_processed_paths(character())
      lstf_list_files_state("listing")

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

      lstf_locked_file(NULL)
      lstf_set_selection_inputs_enabled(FALSE)

      mode_now <- input$lstf_selection_mode

      if (is.null(mode_now) || length(mode_now) == 0 || is.na(mode_now[[1]]) || !nzchar(mode_now[[1]])) {
        mode_now <- "latest"
      }

      mode_now <- mode_now[[1]]

      if (requireNamespace("processx", quietly = TRUE)) {
        job_started <- tryCatch({
          payload <- list(
            selection_mode = mode_now,
            position = input$lstf_position,
            single_date_utc = as.character(input$lstf_single_date_utc),
            date_range_utc = as.character(input$lstf_date_range_utc),
            hour_utc = input$lstf_hour_utc,
            download_dir = download_dir,
            hours_back = LSTF_LATEST_LOOKBACK_HOURS
          )

          jobs_root <- file.path(data_proc_dir, "_jobs")
          job <- lstf_start_list_files_job(
            jobs_root = jobs_root,
            payload = payload
          )

          lstf_list_job$active <- TRUE
          lstf_list_job$consumed <- FALSE
          lstf_list_job$job_id <- job$job_id
          lstf_list_job$job_dir <- job$job_dir
          lstf_list_job$process <- job$process
          lstf_list_job$status_path <- job$status_path
          lstf_list_job$log_path <- job$log_path
          lstf_list_job$result_path <- job$result_path
          lstf_list_job$stderr_path <- job$stderr_path

          status_text(paste0(
            timestamp_ms(),
            " - External list-files worker started: ",
            job$job_id
          ))

          TRUE
        }, error = function(e) {
          status_text(paste0(
            timestamp_ms(),
            " - Could not start external list-files worker. Falling back to synchronous listing. Error: ",
            e$message
          ))
          FALSE
        })

        if (isTRUE(job_started)) {
          return()
        }
      }

      withProgress(message = "Preparing GOES LSTF files", value = 0, {
        incProgress(0.05, detail = "Preparing selection mode")

        if (identical(mode_now, "latest")) {
          latest_candidates <- tryCatch({
            add_status("Selected mode: latest available file.")
            add_status("Listing latest available file only. No download or processing will be performed now.")

            lstf_find_latest_candidate_for_position(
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
            lstf_list_files_state("error")

            lstf_safe_show_notification(
              paste("Error:", e$message),
              type = "error",
              duration = 10
            )

            return(NULL)
          })

          if (is.null(latest_candidates) || nrow(latest_candidates) == 0) {
            lstf_list_files_state("error")
            return()
          }

          lstf_candidates(latest_candidates)
          lstf_list_files_done(TRUE)
          lstf_list_files_state("done")
          lstf_process_full_done(FALSE)
          local_nc_refresh_counter(local_nc_refresh_counter() + 1L)

          add_status(paste("Latest available file listed:", latest_candidates$file[[1]]))
          add_status("Now press 'Download / process' to download/process the selected file.")

          lstf_safe_show_notification(
            paste("Latest available LSTF listed:", latest_candidates$file[[1]]),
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
          lstf_list_candidates_online_local(
            download_dir = download_dir,
            position = input$lstf_position,
            date_mode = date_mode_now,
            single_date_utc = input$lstf_single_date_utc,
            date_range_utc = input$lstf_date_range_utc,
            hour_utc = input$lstf_hour_utc,
            status_fun = function(txt) {
              incProgress(0.04, detail = txt)
              add_status(txt)
            }
          )
        }, error = function(e) {
          add_status(paste("ERROR:", e$message))

          lstf_safe_show_notification(
            paste("Error:", e$message),
            type = "error",
            duration = 10
          )

          return(NULL)
        })

        if (is.null(result)) {
          lstf_list_files_state("error")
          return()
        }

        lstf_candidates(result$candidates)
        lstf_list_files_done(TRUE)
        lstf_list_files_state("done")
        lstf_process_full_done(FALSE)
        local_nc_refresh_counter(local_nc_refresh_counter() + 1L)

        add_status("List files finished. No download or processing was performed by this button.")

        n_candidates <- if (is.null(result$candidates)) 0L else nrow(result$candidates)

        if (n_candidates > 0) {
          add_status("Choose a file from the list and press 'Download / process'.")
        } else {
          add_status("No file is available for processing with the selected criteria.")
        }

        lstf_safe_show_notification(
          paste("LSTF files available:", n_candidates),
          type = if (n_candidates > 0) "message" else "warning",
          duration = 5
        )
      })
    }, ignoreInit = TRUE)

    append_status_line <- function(txt) {
      txt <- as.character(txt)
      line <- paste0(timestamp_ms(), " - ", txt)
      existing <- status_text()

      nuevo_texto <- if (is.null(existing) || !nzchar(existing)) {
        line
      } else {
        paste(existing, line, sep = "\n")
      }

      status_text(nuevo_texto)

      session$sendCustomMessage(
        type = session$ns("update-status-live"),
        message = list(text = nuevo_texto)
      )

      try(session$flushReact(), silent = TRUE)
      message(txt)
      invisible(nuevo_texto)
    }

    download_candidate_for_index <- function(idx, status_fun = append_status_line) {
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        status_fun("No candidate files are listed.")
        return(NA_character_)
      }

      idx <- suppressWarnings(as.integer(idx[[1]]))

      if (is.na(idx) || idx < 1 || idx > nrow(candidates)) {
        status_fun("Invalid candidate index.")
        return(NA_character_)
      }

      selected_file <- candidates$path[[idx]]

      if (!is.null(selected_file) && nzchar(selected_file) && file.exists(selected_file)) {
        selected_file <- normalizePath(selected_file, winslash = "/", mustWork = TRUE)
        candidates$path[[idx]] <- selected_file
        candidates$size_mb[[idx]] <- round(file.info(selected_file)$size / 1024^2, 3)
        lstf_candidates(candidates)
        return(selected_file)
      }

      key_now <- if ("key" %in% names(candidates)) candidates$key[[idx]] else NA_character_
      bucket_now <- if ("bucket" %in% names(candidates)) candidates$bucket[[idx]] else NA_character_

      if (is.na(key_now) || !nzchar(key_now) || is.na(bucket_now) || !nzchar(bucket_now)) {
        status_fun(paste0("Candidate ", idx, " is not local and has no online key/bucket available."))
        return(NA_character_)
      }

      status_fun(paste0("Downloading candidate ", idx, ": ", basename(selected_file)))

      downloaded_path <- tryCatch({
        download_s3_object(
          bucket = bucket_now,
          key = key_now,
          dest_dir = download_dir,
          status_fun = status_fun
        )
      }, error = function(e) {
        status_fun(paste("Download error:", e$message))
        NA_character_
      })

      if (is.na(downloaded_path) || !file.exists(downloaded_path)) {
        status_fun(paste0("Candidate ", idx, " could not be downloaded."))
        return(NA_character_)
      }

      downloaded_path <- normalizePath(downloaded_path, winslash = "/", mustWork = TRUE)
      candidates$path[[idx]] <- downloaded_path
      candidates$size_mb[[idx]] <- round(file.info(downloaded_path)$size / 1024^2, 3)
      lstf_candidates(candidates)
      local_nc_refresh_counter(local_nc_refresh_counter() + 1L)

      downloaded_path
    }

    process_candidate_for_index <- function(idx, reset_log = FALSE, progress_prefix = "Processing candidate") {
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        lstf_safe_show_notification("Search/list LSTF files first.", type = "warning", duration = 6)
        return(invisible(FALSE))
      }

      idx <- suppressWarnings(as.integer(idx[[1]]))

      if (is.na(idx) || idx < 1 || idx > nrow(candidates)) {
        lstf_safe_show_notification("Choose a valid file from the listed candidates.", type = "error", duration = 6)
        return(invisible(FALSE))
      }

      nc_file <- download_candidate_for_index(idx, status_fun = append_status_line)

      if (is.na(nc_file) || !file.exists(nc_file)) {
        lstf_safe_show_notification("The selected/listed candidate could not be downloaded or found locally.", type = "error", duration = 8)
        return(invisible(FALSE))
      }

      candidates <- lstf_candidates()
      source_label <- if (!is.null(candidates) && idx <= nrow(candidates) && "file" %in% names(candidates)) {
        candidates$file[[idx]]
      } else {
        basename(nc_file)
      }

      lstf_process_and_load(
        nc_file = nc_file,
        source_label = source_label,
        progress_title = paste0(progress_prefix, " ", idx, " / ", nrow(candidates)),
        reset_log = reset_log
      )
    }

    observeEvent(input$open_visual_file_selector, {
      lstf_safe_show_notification("Use the selector in column 3 to choose the file to visualize.", type = "message", duration = 4)
    }, ignoreInit = TRUE)


    lstf_push_current_processed_to_leaflet_maps <- function(delay = 0.25) {
      later::later(
        function() {
          processed <- isolate(last_processed())

          if (is.null(processed)) {
            return(invisible(FALSE))
          }

          projection <- isolate(input$map_projection)

          if (is.null(projection)) {
            projection <- DEFAULT_PROJECTION
          }

          show_lstf_now <- isolate(isTRUE(input$show_lstf))

          session$sendCustomMessage(
            type = session$ns("reload-lstf"),
            message = list(
              url = selected_lstf_url(projection, processed),
              urls = list(
                goes = selected_lstf_url("goes", processed),
                wgs84 = selected_lstf_url("wgs84", processed),
                mercator = selected_lstf_url("mercator", processed)
              ),
              boundsByProjection = list(
                goes = map_bounds_for_projection("goes", processed),
                wgs84 = map_bounds_for_projection("wgs84", processed),
                mercator = map_bounds_for_projection("mercator", processed)
              ),
              visible = show_lstf_now,
              stableRebuildNonMercator = FALSE,
              fastOverlayOnly = TRUE,
              forceLeafletRebuild = FALSE,
              projection = projection,
              nrow = processed$original_nrow,
              ncol = processed$original_ncol,
              firstPlacementAfterMapReady = TRUE
            )
          )

          invisible(TRUE)
        },
        delay = delay
      )

      invisible(TRUE)
    }

    observeEvent(input$lstf_leaflet_map_registered, {
      # A Leaflet widget has finished its initial render and JS registration.
      # Now place the current PNG. This is intentionally done after renderLeaflet(),
      # not inside renderLeaflet(), to avoid racing Leaflet DOM/layout calculations.
      lstf_push_current_processed_to_leaflet_maps(delay = 0.20)
    }, ignoreInit = TRUE)


    lstf_apply_processed_info_to_maps <- function(info, notify = TRUE) {
      if (is.null(info) || !is.list(info) || is.null(info$processed)) {
        if (isTRUE(notify)) {
          lstf_safe_show_notification("The selected file does not have processed outputs available yet.", type = "warning", duration = 6)
        }
        return(invisible(FALSE))
      }

      if (!is.null(info$processed$data_proc_dir) && dir.exists(info$processed$data_proc_dir)) {
        try(
          lstf_set_data_proc_resource_path(
            info$processed$data_proc_dir,
            resource_path = info$processed$data_proc_resource_path %||% data_proc_resource_path
          ),
          silent = TRUE
        )
      }

      general_info_data(info$processed$general_info)
      pixel_info_data(info$processed$pixel_info)
      position_stats_data(info$processed$position_stats)
      dispersion_stats_data(info$processed$dispersion_stats)

      current_key(info$key)
      current_path(info$path)
      last_update(Sys.time())
      last_processed(info$processed)
      lstf_schedule_non_mercator_map_rebuild(delay = 0.05)
      stats_source_file(basename(info$key))

      projection <- isolate(input$map_projection)

      if (is.null(projection)) {
        projection <- DEFAULT_PROJECTION
      }

      show_lstf_now <- isolate(isTRUE(input$show_lstf))

      session$sendCustomMessage(
        type = session$ns("reload-lstf"),
        message = list(
          url = selected_lstf_url(projection, info$processed),
          urls = list(
            goes = selected_lstf_url("goes", info$processed),
            wgs84 = selected_lstf_url("wgs84", info$processed),
            mercator = selected_lstf_url("mercator", info$processed)
          ),
          boundsByProjection = list(
            goes = map_bounds_for_projection("goes", info$processed),
            wgs84 = map_bounds_for_projection("wgs84", info$processed),
            mercator = map_bounds_for_projection("mercator", info$processed)
          ),
          visible = show_lstf_now,
          stableRebuildNonMercator = TRUE,
          fastOverlayOnly = FALSE,
          forceLeafletRebuild = TRUE,
          projection = projection,
          nrow = info$processed$original_nrow,
          ncol = info$processed$original_ncol
        )
      )

      if (isTRUE(notify)) {
        lstf_safe_show_notification(
          paste("Loaded processed LSTF product:", basename(info$key)),
          type = "message",
          duration = 5
        )
      }

      invisible(TRUE)
    }

    lstf_load_visual_candidate <- function(idx) {
      if (!isTRUE(isolate(lstf_file_locked()))) {
        lstf_safe_show_notification("Close the lock before choosing a file to visualize.", type = "warning", duration = 6)
        return(invisible(FALSE))
      }

      idx <- suppressWarnings(as.integer(idx[[1]]))

      if (length(idx) == 0 || is.na(idx[[1]])) {
        lstf_safe_show_notification("Choose a valid file to visualize.", type = "error", duration = 6)
        return(invisible(FALSE))
      }

      candidates <- isolate(lstf_candidates())

      if (is.null(candidates) || nrow(candidates) == 0 || idx < 1 || idx > nrow(candidates)) {
        lstf_safe_show_notification("The selected file index is outside the listed files.", type = "error", duration = 6)
        return(invisible(FALSE))
      }

      selected_file <- candidates$path[[idx]]
      selected_file <- if (!is.null(selected_file) && !is.na(selected_file) && nzchar(selected_file)) {
        normalizePath(selected_file, winslash = "/", mustWork = FALSE)
      } else {
        ""
      }

      info_map <- isolate(lstf_processed_info_by_path())
      info <- if (nzchar(selected_file) && !is.null(info_map) && is.list(info_map)) {
        info_map[[selected_file]]
      } else {
        NULL
      }

      if (is.null(info)) {
        lstf_safe_show_notification(
          "This file is listed but has not been processed in this session. Click 'Download and processing' first.",
          type = "warning",
          duration = 7
        )
        append_status_line(paste0(
          "File actions: candidate ",
          idx,
          " is listed only. No download or processing was started from File actions."
        ))
        return(invisible(FALSE))
      }

      append_status_line(paste0("Loading already processed candidate into maps: ", idx))
      lstf_apply_processed_info_to_maps(info, notify = TRUE)
    }

    observeEvent(input$lstf_visual_file_index, {
      current_visual_index <- as.character(input$lstf_visual_file_index %||% "")
      auto_visual_index <- isolate(lstf_auto_visual_index())

      if (!is.null(auto_visual_index) && identical(current_visual_index, as.character(auto_visual_index))) {
        lstf_auto_visual_index(NULL)
        return()
      }

      # During temporal capture the selector is controlled by the series engine.
      # Never let this observer start File actions while the series is active.
      if (
        isTRUE(isolate(lstf_ignore_visual_selector())) ||
        isTRUE(isolate(series_capture$updating_visual)) ||
        isTRUE(isolate(series_capture$active))
      ) {
        return()
      }

      lstf_load_visual_candidate(input$lstf_visual_file_index)
    }, ignoreInit = TRUE)

    observeEvent(input$visual_file_first, {
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        lstf_safe_show_notification("No listed files are available.", type = "warning", duration = 5)
        return()
      }

      updateSelectInput(
        session,
        "lstf_visual_file_index",
        selected = "1"
      )
    }, ignoreInit = TRUE)

    observeEvent(input$visual_file_prev, {
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        lstf_safe_show_notification("No listed files are available.", type = "warning", duration = 5)
        return()
      }

      idx <- suppressWarnings(as.integer(input$lstf_visual_file_index))

      if (length(idx) == 0 || is.na(idx[[1]])) {
        idx <- 1L
      }

      idx <- max(1L, idx - 1L)

      updateSelectInput(
        session,
        "lstf_visual_file_index",
        selected = as.character(idx)
      )
    }, ignoreInit = TRUE)

    observeEvent(input$visual_file_next, {
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        lstf_safe_show_notification("No listed files are available.", type = "warning", duration = 5)
        return()
      }

      idx <- suppressWarnings(as.integer(input$lstf_visual_file_index))

      if (length(idx) == 0 || is.na(idx[[1]])) {
        idx <- 1L
      }

      idx <- min(nrow(candidates), idx + 1L)

      updateSelectInput(
        session,
        "lstf_visual_file_index",
        selected = as.character(idx)
      )
    }, ignoreInit = TRUE)

    observeEvent(input$visual_file_last, {
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        lstf_safe_show_notification("No listed files are available.", type = "warning", duration = 5)
        return()
      }

      updateSelectInput(
        session,
        "lstf_visual_file_index",
        selected = as.character(nrow(candidates))
      )
    }, ignoreInit = TRUE)

    observeEvent(input$time_file_close_refresh, {
      session$sendCustomMessage(
        type = session$ns("close-time-file-panel"),
        message = list()
      )

      # Force the stable rebuild path so instances created before PNG processing
      # receive the current processed image.
      lstf_schedule_non_mercator_map_rebuild(delay = 0.05)

      session$sendCustomMessage(
        type = "lstf-free-workspace-refresh",
        message = list(rootId = session$ns("lstf_free_workspace_root"))
      )

      lstf_safe_show_notification(
        "Time/File closed. Open visual instances were refreshed with the current processed image.",
        type = "message",
        duration = 4
      )
    }, ignoreInit = TRUE)

    observeEvent(input$process_lstf, {
      if (!isTRUE(lstf_file_locked())) {
        lstf_safe_show_notification("Close the lock before downloading/processing files.", type = "warning", duration = 6)
        return()
      }

      if (identical(lstf_process_full_state(), "processing")) {
        lstf_safe_show_notification("Download/process is already running.", type = "message", duration = 5)
        return()
      }

      if (isTRUE(lstf_process_full_done())) {
        lstf_safe_show_notification(
          "The full listed set has already been processed. Open the lock to reset/change the selection.",
          type = "message",
          duration = 5
        )
        return()
      }

      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        lstf_safe_show_notification("List LSTF files first.", type = "warning", duration = 6)
        return()
      }

      lstf_process_full_state("processing")
      status_text(paste0(timestamp_ms(), " - Starting external download/process worker for full listed set: ", nrow(candidates), " file(s)."))

      if (requireNamespace("processx", quietly = TRUE)) {
        job_started <- tryCatch({
          payload <- list(
            download_dir = download_dir,
            data_proc_resource_path = data_proc_resource_path
          )

          jobs_root <- file.path(data_proc_dir, "_jobs")
          job <- lstf_start_process_full_job(
            jobs_root = jobs_root,
            candidates = candidates,
            payload = payload
          )

          lstf_process_job$active <- TRUE
          lstf_process_job$consumed <- FALSE
          lstf_process_job$job_id <- job$job_id
          lstf_process_job$job_dir <- job$job_dir
          lstf_process_job$process <- job$process
          lstf_process_job$status_path <- job$status_path
          lstf_process_job$log_path <- job$log_path
          lstf_process_job$result_path <- job$result_path
          lstf_process_job$stderr_path <- job$stderr_path

          status_text(paste0(
            timestamp_ms(),
            " - External download/process worker started: ",
            job$job_id
          ))

          TRUE
        }, error = function(e) {
          status_text(paste0(
            timestamp_ms(),
            " - Could not start external download/process worker. Falling back to synchronous processing. Error: ",
            e$message
          ))
          FALSE
        })

        if (isTRUE(job_started)) {
          return()
        }
      }

      # Fallback: original synchronous processing.
      status_text(paste0(timestamp_ms(), " - Starting synchronous download/process for full listed set: ", nrow(candidates), " file(s)."))

      processed_ok <- 0L
      processed_fail <- 0L

      for (idx in seq_len(nrow(candidates))) {
        append_status_line(paste0("[", idx, "/", nrow(candidates), "] Download/process candidate: ", candidates$file[[idx]]))

        ok <- isTRUE(process_candidate_for_index(
          idx,
          reset_log = FALSE,
          progress_prefix = "Processing listed candidate"
        ))

        if (ok) {
          processed_ok <- processed_ok + 1L
          append_status_line(paste0("[", idx, "/", nrow(candidates), "] Finished successfully."))
        } else {
          processed_fail <- processed_fail + 1L
          append_status_line(paste0("[", idx, "/", nrow(candidates), "] Failed or skipped."))
        }
      }

      append_status_line(paste0(
        "Full listed set finished. Success: ", processed_ok,
        "; failed/skipped: ", processed_fail, "."
      ))

      if (processed_ok > 0L) {
        lstf_process_full_done(TRUE)
        lstf_process_full_state("done")
      } else {
        lstf_process_full_done(FALSE)
        lstf_process_full_state("error")
      }

      lstf_safe_show_notification(
        paste0("Download/process finished. Success: ", processed_ok, "; failed/skipped: ", processed_fail),
        type = if (processed_fail == 0L && processed_ok > 0L) "message" else "warning",
        duration = 8
      )
    }, ignoreInit = TRUE)
  })
}

# Alias v05 opcionales para nuevos llamados
#
# mod_goes_lstf_06_ui <- mod_goes_lstf_06_python_ui
# mod_goes_lstf_06_server <- mod_goes_lstf_06_python_server
#
# # Experimental multiview aliases
# mod_goes_lstf_06_multiview_ui <- mod_goes_lstf_06_python_ui
# mod_goes_lstf_06_multiview_server <- mod_goes_lstf_06_python_server
#
# mod_goes_lstf_06_matrix_ui <- mod_goes_lstf_06_python_ui
# mod_goes_lstf_06_matrix_server <- mod_goes_lstf_06_python_server
#
# mod_goes_lstf_06_free_workspace_ui <- mod_goes_lstf_06_python_ui
# mod_goes_lstf_06_free_workspace_server <- mod_goes_lstf_06_python_server

