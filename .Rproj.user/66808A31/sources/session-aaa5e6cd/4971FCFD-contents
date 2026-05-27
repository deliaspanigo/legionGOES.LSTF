library(shiny)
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
# mod_goes_lstf_02_v04_mercator.R
#
# v04 basada en tu v02:
# - NO elimina las librerías de la v02.
# - Conserva el enfoque de UI: mapa full screen, paneles flotantes,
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

message("Carpeta temporal de descarga NetCDF: ", NC_DIR)
message("Ruta web data_proc de LSTF: /", DATA_PROC_RESOURCE_PATH)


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
    "    return str(x).strip().lower() in ['1', 'true', 'yes', 'y', 'si', 'sí']",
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
    stop("No existe Python portable: ", python_exe)
  }

  if (!dir.exists(python_code)) {
    stop("No existe python_code: ", python_code)
  }

  if (!file.exists(nc_file)) {
    stop("No existe archivo NC: ", nc_file)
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
      "Python no generó JSON de salida.\n\nSTDOUT:\n",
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
    stop("Para descargar todos los productos en ZIP necesitás instalar el paquete R 'zip': install.packages('zip')")
  }

  files <- as.character(files)
  files <- files[!is.na(files) & nzchar(files)]
  files <- normalizePath(files, winslash = "/", mustWork = FALSE)
  files <- unique(files[file.exists(files) & !file.info(files)$isdir])

  if (length(files) == 0) {
    stop("No hay archivos de salida disponibles para comprimir.")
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
      stop("No se pudo copiar al staging ZIP: ", src)
    }

    dst_size <- file.info(dst)$size

    if (is.na(dst_size) || dst_size != src_size) {
      stop("La copia al staging ZIP no coincide en tamaño: ", src)
    }

    staged_names <- c(staged_names, safe_name)
  }

  if (length(staged_names) == 0) {
    stop("No se pudieron preparar archivos válidos para el ZIP.")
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
    stop("No se pudo crear el archivo ZIP temporal.")
  }

  zip_size <- file.info(tmp_zip)$size

  if (is.na(zip_size) || zip_size <= 0) {
    stop("El archivo ZIP temporal quedó vacío o inválido.")
  }

  if (file.exists(zipfile)) {
    unlink(zipfile, force = TRUE)
  }

  ok_zip <- file.copy(tmp_zip, zipfile, overwrite = TRUE)

  if (!isTRUE(ok_zip) || !file.exists(zipfile)) {
    stop("No se pudo copiar el ZIP final al destino de descarga de Shiny.")
  }

  final_size <- file.info(zipfile)$size

  if (is.na(final_size) || final_size != zip_size) {
    stop("El ZIP final no coincide en tamaño con el ZIP temporal.")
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
    stop("No se seleccionó un producto para descargar.")
  }

  src <- lstf_norm_path(src[[1]], mustWork = TRUE)

  if (!file.exists(src)) {
    stop("No existe el producto seleccionado: ", src)
  }

  if (isTRUE(file.info(src)$isdir)) {
    stop("El producto seleccionado no es un archivo: ", src)
  }

  src_size <- file.info(src)$size

  if (is.na(src_size) || src_size <= 0) {
    stop("El producto seleccionado está vacío o no tiene tamaño válido: ", src)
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
    stop("No se pudo copiar el producto para la descarga: ", src)
  }

  dest_size <- file.info(dest)$size

  if (is.na(dest_size) || dest_size != src_size) {
    stop(
      "La copia para descarga no coincide con el archivo original. ",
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
  "Oscuro - CartoDB DarkMatter"       = "CartoDB.DarkMatter",
  "Claro - CartoDB Positron"          = "CartoDB.Positron",
  "Voyager - CartoDB"                 = "CartoDB.Voyager",
  "OpenStreetMap"                     = "OpenStreetMap",
  "Topográfico - OpenTopoMap"         = "OpenTopoMap",

  "ESRI Imagen satelital"             = "Esri.WorldImagery",
  "ESRI Calles"                       = "Esri.WorldStreetMap",
  "ESRI Topográfico"                  = "Esri.WorldTopoMap",
  "ESRI Terreno"                      = "Esri.WorldTerrain",
  "ESRI Físico"                       = "Esri.WorldPhysical",
  "ESRI Gris"                         = "Esri.WorldGrayCanvas",
  "ESRI National Geographic"          = "Esri.NatGeoWorldMap",
  "ESRI Relieve sombreado"            = "Esri.WorldShadedRelief",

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
  "NASA GIBS VIIRS luces nocturnas 2012" = "gibs_viirs_night_2012",
  "OSM WMS - terrestris calles/rutas"    = "wms_terrestris_osm",
  "NASA GIBS Blue Marble NG"             = "gibs_blue_marble_ng",
  "Sin fondo geográfico"                 = "none"
)

BASE_MAPS_GOES <- c(
  "Sin fondo geográfico" = "none"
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
    message("No se pudieron cargar límites internacionales: ", e$message)
    NULL
  })

  admin1_argentina <- tryCatch({
    rnaturalearth::ne_states(
      country = "Argentina",
      returnclass = "sf"
    )
  }, error = function(e) {
    message("No se pudieron cargar provincias/estados: ", e$message)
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
    message("No se pudieron cargar capitales: ", e$message)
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
    warning("No se pudo listar S3. HTTP: ", httr::status_code(res))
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
  status_fun("Buscando la última imagen disponible...")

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
    stop("No se encontraron archivos recientes para ", product)
  }

  latest_key <- sort(keys) |> tail(1)

  status_fun(paste("Último archivo encontrado:", basename(latest_key)))

  latest_key
}


# ============================================================
# 5) DESCARGA ROBUSTA A CARPETA TEMPORAL
# ============================================================

get_online_file_size <- function(bucket, key) {
  url <- paste0("https://", bucket, ".s3.amazonaws.com/", key)

  res <- httr::HEAD(url)

  if (httr::status_code(res) != 200) {
    warning("No se pudo consultar tamaño online. HTTP: ", httr::status_code(res))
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

  status_fun("Consultando tamaño del archivo remoto...")

  online_size <- get_online_file_size(bucket, key)

  if (!is.na(online_size)) {
    status_fun(paste(
      "Peso online:",
      round(online_size / 1024^2, 2),
      "MB"
    ))
  } else {
    status_fun("Peso online no disponible.")
  }

  if (file.exists(dest)) {
    local_size <- file.info(dest)$size

    status_fun(paste(
      "Archivo local existente. Peso local:",
      round(local_size / 1024^2, 2),
      "MB"
    ))

    if (!is.na(online_size) &&
        !is.na(local_size) &&
        online_size == local_size) {
      status_fun("El archivo local coincide con el remoto. Se reutiliza.")
      return(dest)
    }

    status_fun("El archivo local no coincide con el remoto. Se borra y se descarga de nuevo.")
    unlink(dest)
  }

  status_fun("Descargando archivo NetCDF...")

  ok <- tryCatch({
    utils::download.file(
      url = url,
      destfile = dest,
      mode = "wb",
      quiet = FALSE
    )
    TRUE
  }, error = function(e) {
    warning("Error descargando archivo: ", e$message)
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
    "Descarga finalizada. Peso descargado:",
    round(local_size / 1024^2, 2),
    "MB"
  ))

  if (!is.na(online_size) &&
      !is.na(local_size) &&
      online_size != local_size) {
    unlink(dest)
    stop(
      "La descarga quedó incompleta. ",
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
    dest_dir = NC_DIR,
    status_fun = status_fun
  )

  if (is.na(latest_path) || !file.exists(latest_path)) {
    stop("No se pudo descargar el último archivo LSTF.")
  }

  list(
    key = latest_key,
    path = latest_path
  )
}


# ============================================================
# 6) RASTER A PNG
# Se conserva por compatibilidad, aunque v04 no lo usa para generar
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
  status_fun("Calculando detalle general del NetCDF original...")
  status_fun("Calculando detalle de píxeles del NetCDF original...")
  status_fun("Calculando medidas de posición y dispersión...")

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
    Medida = c(
      "Nombre del archivo",
      "Resolución original X, metros",
      "Resolución original Y, metros",
      "Resolución WGS84 X, grados",
      "Resolución WGS84 Y, grados",
      "Píxeles en filas",
      "Píxeles en columnas"
    ),
    Valor = c(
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
    Medida = c(
      "Cantidad total de píxeles",
      "Cantidad de píxeles sin datos",
      "Cantidad de píxeles con datos"
    ),
    n = c(
      nc_total,
      nc_na,
      nc_valid
    ),
    Porcentaje = c(
      100,
      round((nc_na / nc_total) * 100, 4),
      round((nc_valid / nc_total) * 100, 4)
    )
  )

  vals <- terra::values(r_stats, mat = FALSE)
  vals <- vals[is.finite(vals)]

  if (length(vals) == 0) {
    empty <- data.frame(
      Medida = character(),
      Valor = numeric()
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
    Medida = c(
      "n",
      "Mínimo",
      "Percentil 1",
      "Percentil 5",
      "Primer cuartil",
      "Media",
      "Mediana",
      "Tercer cuartil",
      "Percentil 95",
      "Percentil 99",
      "Máximo"
    ),
    Valor = c(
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
    Medida = c(
      "n",
      "Desvío estándar",
      "Varianza",
      "Rango intercuartílico",
      "Rango",
      "Desviación absoluta mediana",
      "Coeficiente de variación"
    ),
    Valor = c(
      n_valid,
      stats::sd(vals),
      stats::var(vals),
      stats::IQR(vals),
      diff(range(vals)),
      stats::mad(vals),
      stats::sd(vals) / abs(mean(vals))
    )
  )

  position_stats$Valor <- round(position_stats$Valor, 4)
  dispersion_stats$Valor <- round(dispersion_stats$Valor, 4)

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
    status_fun("No hay GeoTIFF WGS84 para estadísticas. Se devuelven tablas vacías.")

    return(list(
      general_info = data.frame(Medida = "Sin datos", Valor = ""),
      pixel_info = data.frame(Medida = "Sin datos", n = "", Porcentaje = ""),
      position_stats = data.frame(Medida = "Sin datos", Valor = ""),
      dispersion_stats = data.frame(Medida = "Sin datos", Valor = ""),
      hist_values = numeric()
    ))
  }

  status_fun("Leyendo GeoTIFF WGS84 generado por Python para estadísticas...")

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
# v04: el procesamiento principal se hace en Python.
# ============================================================

lstf_process_existing_nc <- function(
    nc_file,
    source_label = NA_character_,
    status_fun = default_status_fun,
    data_proc_resource_path = DATA_PROC_RESOURCE_PATH
) {
  if (is.null(nc_file) || length(nc_file) == 0 || !nzchar(nc_file)) {
    stop("No se indicó un archivo NetCDF local.")
  }

  if (!file.exists(nc_file)) {
    stop("No existe el archivo NetCDF local: ", nc_file)
  }

  nc_file_norm <- normalizePath(
    nc_file,
    winslash = "/",
    mustWork = TRUE
  )

  data_proc_dir <- lstf_data_proc_from_nc(nc_file_norm)

  status_fun("Archivo NetCDF listo.")
  status_fun(paste("NC:", basename(nc_file_norm)))
  status_fun(paste("data_proc:", data_proc_dir))
  status_fun("Ejecutando pipeline Python LSTF...")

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
      "El pipeline Python no terminó correctamente. Status: ",
      manifest$status,
      "\nError: ",
      manifest$error
    )
  }

  status_fun(paste("Pipeline finalizado:", manifest$status))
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
    stop("El pipeline terminó, pero no encontré PNG GOES nativo en manifest.")
  }

  if (is.na(wgs84_png) || !file.exists(wgs84_png)) {
    stop("El pipeline terminó, pero no encontré PNG WGS84 en manifest.")
  }

  if (is.na(mercator_png) || !file.exists(mercator_png)) {
    stop("El pipeline terminó, pero no encontré PNG Mercator en manifest.")
  }

  status_fun(paste("PNG GOES:", basename(goes_png)))
  status_fun(paste("PNG WGS84:", basename(wgs84_png)))
  status_fun(paste("PNG Mercator:", basename(mercator_png)))

  dims_goes <- lstf_png_dimensions(goes_png)

  status_fun("Leyendo gráficos y tablas generados por FNP02 en Python...")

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
    stop("El pipeline terminó, pero no encontré el histograma HTML de FNP02 en manifest.")
  }

  if (is.na(boxplot_plot_html) || !file.exists(boxplot_plot_html)) {
    stop("El pipeline terminó, pero no encontré el boxplot HTML de FNP02 en manifest.")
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

  status_fun(paste("Histograma Plotly:", basename(histogram_plot_html)))
  status_fun(paste("Boxplot Plotly:", basename(boxplot_plot_html)))
  status_fun("Procesamiento completo.")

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
  status_fun("Iniciando actualización LSTF...")

  latest <- download_latest_lstf(
    bucket = bucket,
    product = product,
    hours_back = hours_back,
    status_fun = status_fun
  )

  status_fun("Archivo NetCDF listo. Iniciando procesamiento Python...")

  processed <- lstf_process_existing_nc(
    nc_file = latest$path,
    source_label = latest$key,
    status_fun = status_fun
  )

  status_fun("Procesamiento completo.")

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
      "Faltan funciones del core GOES. Cargá primero goes_downloader_core.R o cargá/instalá el paquete legionGOES.downloader actualizado. Faltan: ",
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
    stop("Fecha UTC inválida.")
  }

  hour_utc <- sprintf("%02d", as.integer(hour_utc))

  if (is.na(as.integer(hour_utc)) || as.integer(hour_utc) < 0 || as.integer(hour_utc) > 23) {
    stop("Hora UTC inválida.")
  }

  product_times <- list(
    list(
      product = "LSTF",
      hour = hour_utc,
      minute = "FIRST",
      second = "FIRST"
    )
  )

  status_fun("Preparando plan de descarga LSTF con goes_downloader_core.R...")
  status_fun(paste("Posición:", position))
  status_fun(paste("Fecha UTC:", as.character(date_utc)))
  status_fun(paste("Hora UTC:", hour_utc))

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
    stop("No se pudo preparar la verificación para LSTF.")
  }

  download_result <- NULL

  if (!is.null(plan) && nrow(plan) > 0) {
    status_fun("Descargando archivo LSTF usando el plan generado por el core...")

    download_result <- core_download_plan(
      plan = plan,
      overwrite = TRUE,
      status_fun = status_fun
    )

    candidate <- plan$destination[[1]]

    if (!file.exists(candidate)) {
      stop("El plan indicó descarga, pero el archivo no existe luego de descargar: ", candidate)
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
    status_fun("El archivo ya existe localmente y coincide con el online. Se reutiliza.")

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
    stop("No se encontró archivo LSTF online para esa fecha/hora UTC.")
  }

  stop("No hay archivo LSTF local utilizable ni descarga pendiente para esa fecha/hora.")
}

lstf_update_from_core_date <- function(
    position = "EAST",
    date_utc,
    hour_utc,
    download_dir = NC_DIR,
    status_fun = default_status_fun
) {
  status_fun("Iniciando selección LSTF por fecha/hora UTC...")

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
# 10) MÓDULO UI LSTF
# ============================================================

mod_goes_lstf_04_python_ui <- function(
    id,
    home_button_left = "20px",
    home_button_bottom = "20px"
) {
  ns <- NS(id)
  js_id <- gsub("[^A-Za-z0-9_]", "_", id)

  tagList(
    tags$head(
      tags$script(src = "https://cdn.jsdelivr.net/npm/html2canvas@1.4.1/dist/html2canvas.min.js"),

      tags$style(HTML(paste0("
        html,
        body {
          background: #000000 !important;
        }

        #", ns("goes_lstf_app"), " {
          position: fixed;
          inset: 0;
          width: 100vw;
          height: 100vh;
          overflow: hidden;
          font-family: Arial, sans-serif;
          background: #000000 !important;
        }

        #", ns("goes_lstf_app"), " #", ns("map"), " {
          width: 100vw !important;
          height: 100vh !important;
        }

        #", ns("goes_lstf_app"), " .leaflet-container {
          background: #000000 !important;
        }

        #", ns("goes_lstf_app"), " .top-toolbar {
          position: absolute;
          z-index: 10000;
          background: rgba(0, 0, 0, 0.72);
          padding: 8px 10px;
          border-radius: 8px;
          display: flex;
          gap: 8px;
          align-items: center;
          font-family: Arial, sans-serif;
        }

        #", ns("goes_lstf_app"), " #", ns("map_toolbar_left"), " {
          top: ", LEFT_TOOLBAR_TOP, ";
          left: ", LEFT_TOOLBAR_LEFT, ";
        }

        #", ns("goes_lstf_app"), " #", ns("map_toolbar_right"), " {
          top: ", RIGHT_TOOLBAR_TOP, ";
          right: ", RIGHT_TOOLBAR_RIGHT, ";
        }

        #", ns("goes_lstf_app"), " .toolbar-btn {
          background: #1f78b4;
          color: white;
          border: none;
          padding: 7px 11px;
          border-radius: 5px;
          cursor: pointer;
          font-size: 13px;
        }

        #", ns("goes_lstf_app"), " .toolbar-btn:hover {
          background: #145a86;
        }

        #", ns("goes_lstf_app"), " .lstf-home-floating {
          position: absolute;
          left: ", home_button_left, ";
          bottom: ", home_button_bottom, ";
          z-index: 20000;
          width: auto;
          min-width: 130px;
          border: 1px solid rgba(255,255,255,0.25);
          border-radius: 12px;
          padding: 10px 14px;
          background: rgba(249, 115, 22, 0.92);
          color: white;
          cursor: pointer;
          font-weight: bold;
          box-shadow: 0 10px 30px rgba(0,0,0,0.35);
          backdrop-filter: blur(8px);
          pointer-events: auto;
        }

        #", ns("goes_lstf_app"), " .lstf-home-floating:hover {
          background: rgba(234, 88, 12, 0.98);
          color: white;
        }

        #", ns("goes_lstf_app"), " #", ns("projection_container"), " {
          display: flex !important;
          align-items: center !important;
          height: 30px;
          margin: 0 !important;
          padding: 0 !important;
        }

        #", ns("goes_lstf_app"), " #", ns("projection_container"), " .form-group {
          margin: 0 !important;
          padding: 0 !important;
        }

        #", ns("goes_lstf_app"), " #", ns("projection_container"), " select {
          height: 30px !important;
          min-height: 30px !important;
          padding: 3px 28px 3px 8px !important;
          font-size: 13px !important;
          border-radius: 5px !important;
          border: none !important;
        }

        #", ns("goes_lstf_app"), " #", ns("lstf_toggle_container"), " {
          display: flex !important;
          align-items: center !important;
          height: 30px;
          margin-left: 0;
          padding-left: 0;
          color: white !important;
        }

        #", ns("goes_lstf_app"), " #", ns("lstf_toggle_container"), " .form-group,
        #", ns("goes_lstf_app"), " #", ns("lstf_toggle_container"), " .checkbox {
          margin: 0 !important;
          padding: 0 !important;
        }

        #", ns("goes_lstf_app"), " #", ns("lstf_toggle_container"), " label {
          color: white !important;
          margin: 0 !important;
          padding: 0 !important;
          font-size: 13px !important;
          font-weight: normal !important;
          display: flex !important;
          align-items: center !important;
          gap: 4px;
          cursor: pointer;
        }

        #", ns("goes_lstf_app"), " #", ns("lstf_toggle_container"), " input[type='checkbox'] {
          position: static !important;
          margin: 0 4px 0 0 !important;
          opacity: 1 !important;
          display: inline-block !important;
          width: auto !important;
          height: auto !important;
        }

        #", ns("goes_lstf_app"), " .floating-panel {
          position: absolute;
          z-index: 9999;
          border-radius: 8px;
          font-family: Arial, sans-serif;
          box-shadow: 0 4px 16px rgba(0,0,0,0.35);
        }

        #", ns("goes_lstf_app"), " .panel-header {
          cursor: move;
          user-select: none;
          font-weight: bold;
          padding: 8px 10px;
          border-radius: 8px 8px 0 0;
        }

        #", ns("goes_lstf_app"), " .panel-body {
          padding: 10px 12px;
        }

        #", ns("panel_base"), " {
          top: 62px;
          left: 12px;
          width: 400px;
          max-height: 78vh;
          overflow-y: auto;
          background: rgba(255, 255, 255, 0.96);
          color: black;
        }

        #", ns("panel_base"), " .panel-header {
          background: rgba(235, 235, 235, 0.98);
        }

        #", ns("panel_layers"), " {
          top: 62px;
          left: 430px;
          width: 350px;
          background: rgba(255, 255, 255, 0.96);
          color: black;
        }

        #", ns("panel_layers"), " .panel-header {
          background: rgba(235, 235, 235, 0.98);
        }

        #", ns("panel_process"), " {
          top: 62px;
          right: 12px;
          width: 820px;
          max-width: calc(100vw - 36px);
          max-height: calc(100vh - 86px);
          overflow-y: auto;
          background: rgba(0, 0, 0, 0.84);
          color: white;
        }

        #", ns("panel_process"), " .panel-header {
          background: rgba(20, 20, 20, 0.95);
        }

        #", ns("panel_process"), " pre {
          color: white;
          background: transparent;
          border: none;
          padding: 0;
          margin: 8px 0 0 0;
          white-space: pre-wrap;
          max-height: 360px;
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

        #", ns("panel_process"), " .lstf-lock-switch {
          width: 122px !important;
          min-width: 122px !important;
          height: 46px !important;
          border-radius: 999px !important;
          border: none !important;
          padding: 4px !important;
          cursor: pointer !important;
          position: relative !important;
          transition: background 0.25s ease !important;
          box-shadow: inset 0 0 0 1px rgba(255,255,255,0.20) !important;
          margin-top: 8px !important;
          margin-bottom: 8px !important;
        }

        #", ns("panel_process"), " .lstf-lock-switch.unlocked {
          background: #1c7ed6 !important;
        }

        #", ns("panel_process"), " .lstf-lock-switch.locked {
          background: #2f9e44 !important;
        }

        #", ns("panel_process"), " .lstf-lock-knob {
          width: 38px !important;
          height: 38px !important;
          border-radius: 50% !important;
          background: white !important;
          position: absolute !important;
          top: 4px !important;
          left: 4px !important;
          display: flex !important;
          align-items: center !important;
          justify-content: center !important;
          font-size: 20px !important;
          transition: left 0.25s ease !important;
          box-shadow: 0 2px 8px rgba(0,0,0,0.35) !important;
        }

        #", ns("panel_process"), " .lstf-lock-switch.locked .lstf-lock-knob {
          left: 80px !important;
        }

        #", ns("panel_process"), " .lstf-lock-label {
          font-size: 11px !important;
          font-weight: 800 !important;
          color: white !important;
          position: absolute !important;
          top: 50% !important;
          transform: translateY(-50%) !important;
          pointer-events: none !important;
          letter-spacing: 0.3px !important;
        }

        #", ns("panel_process"), " .lstf-lock-label.open-label {
          right: 10px !important;
        }

        #", ns("panel_process"), " .lstf-lock-label.closed-label {
          left: 10px !important;
        }

        #", ns("panel_process"), " #", ns("process_lstf"), " {
          width: 100% !important;
          margin-top: 8px !important;
          font-weight: bold !important;
        }

        #", ns("panel_stats"), " {
          right: 12px;
          top: 62px;
          width: 850px;
          max-height: calc(100vh - 86px);
          overflow-y: auto;
          background: rgba(255, 255, 255, 0.96);
          color: black;
        }

        #", ns("panel_stats"), " .panel-header {
          background: rgba(235, 235, 235, 0.98);
        }

        #", ns("lst_hist"), " {
          height: 390px !important;
        }

        #", ns("panel_scale"), " {
          right: 14px;
          bottom: 14px;
          width: 760px;
          background: rgba(255, 255, 255, 0.96);
          color: black;
          overflow: hidden;
        }

        #", ns("panel_scale"), " .panel-header {
          background: rgba(235, 235, 235, 0.98);
        }

        #", ns("panel_scale"), " .panel-body {
          padding: 8px 18px 12px 18px;
        }

        #", ns("color_scale_plot"), " {
          width: 100% !important;
          height: 105px !important;
        }

        #", ns("panel_downloads"), " {
          top: 62px;
          left: 80px;
          right: 12px;
          width: auto;
          max-height: calc(100vh - 86px);
          overflow-y: auto;
          background: rgba(255, 255, 255, 0.96);
          color: black;
        }

        #", ns("panel_downloads"), " .panel-header {
          background: rgba(235, 235, 235, 0.98);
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

        #", ns("panel_screenshot"), " {
          top: 62px;
          right: 12px;
          width: 380px;
          max-height: calc(100vh - 86px);
          overflow-y: auto;
          background: rgba(255, 255, 255, 0.96);
          color: black;
        }

        #", ns("panel_screenshot"), " .panel-header {
          background: rgba(235, 235, 235, 0.98);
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

        #", ns("goes_lstf_app"), " .shiny-input-container {
          width: 100%;
        }

        #", ns("goes_lstf_app"), " .small-note {
          font-size: 12px;
          color: #555;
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
      "))),

      tags$script(HTML(paste0("
        function lstf_getEl_", js_id, "(id) {
          return document.getElementById(id);
        }

        function lstf_togglePanel_", js_id, "(id) {
          var el = lstf_getEl_", js_id, "(id);
          if (!el) return;

          if (el.style.display === 'none') {
            el.style.display = 'block';
          } else {
            el.style.display = 'none';
          }
        }

        function lstf_makePanelDraggable_", js_id, "(panelId) {
          var panel = lstf_getEl_", js_id, "(panelId);
          if (!panel) return;

          var header = panel.querySelector('.panel-header');
          if (!header) return;

          var isDown = false;
          var offsetX = 0;
          var offsetY = 0;

          header.addEventListener('mousedown', function(e) {
            isDown = true;

            var rect = panel.getBoundingClientRect();

            offsetX = e.clientX - rect.left;
            offsetY = e.clientY - rect.top;

            panel.style.left = rect.left + 'px';
            panel.style.top = rect.top + 'px';
            panel.style.right = 'auto';
            panel.style.bottom = 'auto';

            e.preventDefault();
          });

          document.addEventListener('mousemove', function(e) {
            if (!isDown) return;

            panel.style.left = (e.clientX - offsetX) + 'px';
            panel.style.top  = (e.clientY - offsetY) + 'px';
          });

          document.addEventListener('mouseup', function() {
            isDown = false;
          });
        }

        function lstf_captureMapScreenshot_", js_id, "() {
          var mapEl = lstf_getEl_", js_id, "('", ns("map"), "');

          if (!mapEl) {
            alert('No se encontró el mapa para capturar.');
            return;
          }

          if (typeof html2canvas === 'undefined') {
            alert('html2canvas no está cargado.');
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
            console.error('Error capturando screenshot:', error);
            alert('No se pudo capturar el mapa. Puede ser un problema CORS de algún fondo externo.');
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
            console.log('LSTF cargado:', url);
          });

          overlay.on('error', function(e) {
            console.error('ERROR cargando LSTF:', url, e);
            alert('No se pudo cargar la imagen LSTF.');
          });

          overlay.addTo(map);
          map.lstfOverlay = overlay;
        }

        document.addEventListener('DOMContentLoaded', function() {
          lstf_makePanelDraggable_", js_id, "('", ns("panel_base"), "');
          lstf_makePanelDraggable_", js_id, "('", ns("panel_layers"), "');
          lstf_makePanelDraggable_", js_id, "('", ns("panel_process"), "');
          lstf_makePanelDraggable_", js_id, "('", ns("panel_stats"), "');
          lstf_makePanelDraggable_", js_id, "('", ns("panel_scale"), "');
          lstf_makePanelDraggable_", js_id, "('", ns("panel_downloads"), "');
          lstf_makePanelDraggable_", js_id, "('", ns("panel_screenshot"), "');
        });

        Shiny.addCustomMessageHandler('", ns("reload-lstf"), "', function(message) {
          var widget = HTMLWidgets.find('#", ns("map"), "');

          if (!widget) {
            console.error('No se encontró el widget Leaflet');
            return;
          }

          var map = widget.getMap();

          if (!map) {
            console.error('No se encontró el objeto Leaflet');
            return;
          }

          lstf_addOrUpdateOverlay_", js_id, "(map, message);
        });

        Shiny.addCustomMessageHandler('", ns("toggle-lstf"), "', function(message) {
          var widget = HTMLWidgets.find('#", ns("map"), "');

          if (!widget) {
            console.error('No se encontró el widget Leaflet');
            return;
          }

          var map = widget.getMap();

          if (!map) {
            console.error('No se encontró el objeto Leaflet');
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
      id = ns("goes_lstf_app"),

      # actionButton(
      #   inputId = ns("btn_go_home"),
      #   label = "← Launcher",
      #   class = "lstf-home-floating"
      # ),

      div(
        id = ns("map_toolbar_left"),
        class = "top-toolbar",

        div(
          id = ns("projection_container"),
          selectInput(
            inputId = ns("map_projection"),
            label = NULL,
            choices = PROJECTION_CHOICES,
            selected = DEFAULT_PROJECTION,
            width = "150px"
          )
        ),

        tags$button(
          class = "toolbar-btn",
          onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_base"), "')"),
          "Fondos"
        ),

        div(
          id = ns("lstf_toggle_container"),
          checkboxInput(
            inputId = ns("show_lstf"),
            label = "LSTF",
            value = TRUE
          )
        ),

        tags$button(
          class = "toolbar-btn",
          onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_layers"), "')"),
          "Capas"
        )
      ),

      div(
        id = ns("map_toolbar_right"),
        class = "top-toolbar",
        tags$button(class = "toolbar-btn", onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_process"), "')"), "Procesamiento"),
        tags$button(class = "toolbar-btn", onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_stats"), "')"), "Estadísticas"),
        tags$button(class = "toolbar-btn", onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_scale"), "')"), "Escala de colores"),
        tags$button(class = "toolbar-btn", onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_downloads"), "')"), "Descargas"),
        tags$button(class = "toolbar-btn", onclick = paste0("lstf_togglePanel_", js_id, "('", ns("panel_screenshot"), "')"), "Screenshot")
      ),

      div(
        id = ns("panel_base"),
        class = "floating-panel",
        style = "display: none;",
        div(class = "panel-header", "Fondos de mapa"),
        div(
          class = "panel-body",
          radioButtons(
            inputId = ns("base_map"),
            label = NULL,
            choices = BASE_MAPS_BY_PROJECTION[[DEFAULT_PROJECTION]],
            selected = default_base_for_projection(DEFAULT_PROJECTION)
          ),
          div(
            class = "small-note",
            "Cada proyección tiene su propio menú de fondos."
          )
        )
      ),

      div(
        id = ns("panel_layers"),
        class = "floating-panel",
        style = "display: none;",
        div(class = "panel-header", "Capas referenciales"),
        div(
          class = "panel-body",
          checkboxGroupInput(
            inputId = ns("reference_layers"),
            label = NULL,
            choices = c(
              "Límites internacionales" = "countries",
              "Límites provinciales / administrativos" = "admin1",
              "Capitales" = "capitals"
            ),
            selected = character()
          ),
          div(
            class = "small-note",
            "Las capas geográficas se muestran encima de LSTF. En GOES original se desactivan."
          )
        )
      ),

      div(
        id = ns("panel_process"),
        class = "floating-panel",
        div(class = "panel-header", "Procesamiento GOES LSTF v04"),
        div(
          class = "panel-body",

          strong("1. Select one LSTF image"),
          div(
            class = "small-note",
            "Search is restricted to the configured download folder. Processing is executed by Python pipeline and outputs are saved in data_proc, sibling of data_raw."
          ),
          br(),
          strong("Download folder / data_raw:"),
          verbatimTextOutput(ns("lstf_download_dir")),
          strong("Processing folder / data_proc:"),
          verbatimTextOutput(ns("lstf_data_proc_dir")),
          tags$hr(),

          radioButtons(
            inputId = ns("lstf_search_action"),
            label = "Search mode",
            choices = c(
              "Search local" = "local_only",
              "Search local / download if missing" = "local_download"
            ),
            selected = "local_download",
            inline = FALSE
          ),

          selectInput(
            inputId = ns("lstf_position"),
            label = "Satellite position",
            choices = c("EAST", "WEST"),
            selected = "EAST"
          ),

          radioButtons(
            inputId = ns("lstf_date_mode"),
            label = "UTC date selection",
            choices = c("Single date" = "single", "Date range" = "range"),
            selected = "single",
            inline = TRUE
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'single'", ns("lstf_date_mode")),
            dateInput(
              inputId = ns("lstf_single_date_utc"),
              label = "UTC date",
              value = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))
            )
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'range'", ns("lstf_date_mode")),
            dateRangeInput(
              inputId = ns("lstf_date_range_utc"),
              label = "UTC date range",
              start = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC")),
              end = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))
            )
          ),

          selectInput(
            inputId = ns("lstf_hour_utc"),
            label = "UTC hour for LSTF",
            choices = c("ALL", sprintf("%02d", 0:23)),
            selected = "ALL"
          ),

          actionButton(ns("refresh_lstf"), "Search LSTF files", class = "lstf-main-action"),
          br(),
          br(),
          uiOutput(ns("lstf_candidate_selector")),
          DT::DTOutput(ns("lstf_candidate_table")),
          br(),
          uiOutput(ns("lstf_file_lock_ui")),
          uiOutput(ns("process_lstf_ui")),
          br(),
          br(),
          strong("Estado:"),
          verbatimTextOutput(ns("lstf_status"))
        )
      ),

      div(
        id = ns("panel_stats"),
        class = "floating-panel",
        style = "display: none;",
        div(class = "panel-header", "Estadísticas e histograma LST"),
        div(
          class = "panel-body",

          div(
            class = "stats-source-box",
            strong("Archivo NetCDF original:"),
            br(),
            textOutput(ns("stats_source_file")),
            br(),
            tags$small(
              "Las estadísticas, el histograma y el boxplot se leen desde los productos generados por Python/FNP02. R no recalcula estos resultados."
            )
          ),

          br(),

          strong("Histograma LST, °C"),
          uiOutput(ns("lst_hist_python_ui")),

          br(),
          strong("Boxplot LST, °C"),
          uiOutput(ns("lst_boxplot_python_ui")),

          div(class = "table-section-title", "Información general del archivo NetCDF original"),
          tableOutput(ns("general_info_table")),

          div(class = "table-section-title", "Detalle de píxeles del archivo NetCDF original"),
          tableOutput(ns("pixel_info_table")),

          div(class = "table-section-title", "Medidas de posición, °C"),
          tableOutput(ns("position_stats_table")),

          div(class = "table-section-title", "Medidas de dispersión, °C"),
          tableOutput(ns("dispersion_stats_table"))
        )
      ),

      div(
        id = ns("panel_scale"),
        class = "floating-panel",
        style = "display: none;",
        div(class = "panel-header", "Escala de colores"),
        div(
          class = "panel-body",
          plotlyOutput(ns("color_scale_plot"), height = "105px")
        )
      ),

      div(
        id = ns("panel_downloads"),
        class = "floating-panel",
        style = "display: none;",
        div(class = "panel-header", "Descargas de productos"),
        div(
          class = "panel-body",

          strong("Productos generados por el procesamiento"),
          div(
            class = "small-note",
            "Descargá cualquier salida generada por Python: PNG GOES, PNG WGS84, PNG Mercator y GeoTIFF. La descarga individual usa modo binario para evitar páginas HTML de error. También podés bajar todo junto en un ZIP creado con el paquete R zip."
          ),
          br(),

          div(
            class = "download-all-row",
            downloadButton(
              outputId = ns("download_all_products_zip"),
              label = "Descargar todos los productos (.zip)"
            )
          ),

          uiOutput(ns("lstf_download_outputs_list"))
        )
      ),

      div(
        id = ns("panel_screenshot"),
        class = "floating-panel",
        style = "display: none;",
        div(class = "panel-header", "Screenshot del mapa"),
        div(
          class = "panel-body",

          strong("Captura de pantalla del mapa visible"),
          div(
            class = "small-note",
            "Esto no descarga los productos originales ni los GeoTIFF. Solo captura una imagen PNG de lo que se ve en el navegador."
          ),
          br(),

          tags$button(
            id = ns("take_screenshot"),
            type = "button",
            onclick = paste0("lstf_captureMapScreenshot_", js_id, "();"),
            "Tomar screenshot"
          ),

          downloadButton(
            outputId = ns("download_map_screenshot"),
            label = "Descargar screenshot"
          ),

          tags$small(
            "La captura depende de lo que se ve en el navegador. Algunos fondos externos pueden bloquear la captura por CORS."
          )
        )
      ),

      leafletOutput(ns("map"))
    )
  )
}


# ============================================================
# 11) MÓDULO SERVER LSTF
# ============================================================

mod_goes_lstf_04_python_server <- function(id, str_folder_path_data_raw) {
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
      "App iniciada.\nMapa listo.\nElegí una fuente LSTF. El procesamiento se hará con Python y se guardará en data_proc."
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
        width = "100%"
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
          "No LSTF file has been found yet. Choose position, UTC date/range and UTC hour, then click Search."
        ))
      }

      label_col <- if ("short_label" %in% names(candidates)) {
        candidates$short_label
      } else {
        candidates$label
      }

      selectInput(
        inputId = session$ns("lstf_candidate_file"),
        label = "Choose one available LSTF .nc file",
        choices = stats::setNames(candidates$path, label_col),
        selected = candidates$path[[1]],
        width = "100%"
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
      if (!isTRUE(lstf_file_locked()) || is.null(lstf_locked_file())) {
        return(actionButton(
          inputId = session$ns("process_lstf"),
          label = "Process locked LSTF",
          class = "btn btn-success",
          disabled = "disabled"
        ))
      }

      actionButton(
        inputId = session$ns("process_lstf"),
        label = "Process locked LSTF",
        class = "btn btn-success"
      )
    })

    lstf_set_selection_inputs_enabled <- function(enabled) {
      if (!requireNamespace("shinyjs", quietly = TRUE)) {
        return(invisible(FALSE))
      }

      ids <- c(
        "lstf_search_action",
        "lstf_position",
        "lstf_date_mode",
        "lstf_single_date_utc",
        "lstf_date_range_utc",
        "lstf_hour_utc",
        "refresh_lstf",
        "lstf_candidate_file"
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

    output$lstf_status <- renderText({
      extra <- ""

      if (!is.null(current_key())) {
        processed <- last_processed()

        extra <- paste0(
          "\n\nÚltimo archivo:\n",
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
        "Sin archivo procesado todavía."
      } else {
        x
      }
    })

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
            worldCopyJump = TRUE,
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
        choices_now <- c("Sin fondo geográfico" = "none")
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
          "Todavía no hay productos generados para descargar. Primero procesá una imagen LSTF."
        ))
      }

      df <- processed$outputs_df
      df <- df[!is.na(df$path) & file.exists(df$path), , drop = FALSE]

      if (nrow(df) == 0) {
        return(div(
          class = "small-note",
          "El procesamiento existe, pero no encontré archivos válidos en disco para descargar."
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
              paste0("fnp: ", fnp_i, " | key: ", key_i, " | tipo: ", ext_i, " | peso: ", size_i)
            )
          ),
          if (is.null(url_i) || is.na(url_i) || !nzchar(url_i)) {
            tags$button(
              class = "btn btn-default disabled",
              type = "button",
              "No disponible"
            )
          } else {
            tags$a(
              href = url_i,
              download = file_name_i,
              class = "btn btn-primary",
              target = "_blank",
              paste0("Descargar ", ext_i)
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
                stop("No existe el producto en disco: ", src)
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
          need(!is.null(processed), "Todavía no hay imagen procesada."),
          need(!is.null(processed$outputs_df), "No hay tabla de productos generados."),
          need(nrow(processed$outputs_df) > 0, "No hay productos generados para comprimir.")
        )

        files <- processed$outputs_df$path
        files <- files[!is.na(files) & file.exists(files)]

        validate(
          need(length(files) > 0, "No hay productos existentes para comprimir.")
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
          "No se recibió información del screenshot.",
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
        message("Error guardando screenshot: ", e$message)
        FALSE
      })

      if (ok && file.exists(map_screenshot_png)) {
        showNotification(
          "Screenshot guardado en carpeta temporal. Ya podés descargarlo.",
          type = "message",
          duration = 5
        )
      } else {
        showNotification(
          "No se pudo guardar el screenshot.",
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
            "Primero capturá un screenshot del mapa."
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
          "Sin histograma generado todavía. Procesá una imagen LSTF con FNP02."
        ))
      }

      data_proc_now <- processed$data_proc_dir

      if (is.null(data_proc_now) || length(data_proc_now) == 0 || !dir.exists(data_proc_now[[1]])) {
        return(div(class = "small-note", "No se encontró la carpeta data_proc para servir el histograma."))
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
          "Sin boxplot generado todavía. Procesá una imagen LSTF con FNP02."
        ))
      }

      data_proc_now <- processed$data_proc_dir

      if (is.null(data_proc_now) || length(data_proc_now) == 0 || !dir.exists(data_proc_now[[1]])) {
        return(div(class = "small-note", "No se encontró la carpeta data_proc para servir el boxplot."))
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
            title = "Sin datos todavía",
            xaxis = list(
              title = "Temperatura superficial terrestre, °C",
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
              title = "Sin datos dentro del rango -70 a 70 °C",
              xaxis = list(
                title = "Temperatura superficial terrestre, °C",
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
              title = "Histograma LST",
              bargap = 0,
              xaxis = list(
                title = "Temperatura superficial terrestre, °C",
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
          Medida = "Sin datos todavía",
          Valor = ""
        )
      } else {
        x
      }
    }, striped = TRUE, bordered = TRUE, spacing = "xs")

    output$pixel_info_table <- renderTable({
      x <- pixel_info_data()

      if (is.null(x)) {
        data.frame(
          Medida = "Sin datos todavía",
          n = "",
          Porcentaje = ""
        )
      } else {
        x
      }
    }, striped = TRUE, bordered = TRUE, spacing = "xs")

    output$position_stats_table <- renderTable({
      x <- position_stats_data()

      if (is.null(x)) {
        data.frame(
          Medida = "Sin datos todavía",
          Valor = ""
        )
      } else {
        x
      }
    }, striped = TRUE, bordered = TRUE, spacing = "xs")

    output$dispersion_stats_table <- renderTable({
      x <- dispersion_stats_data()

      if (is.null(x)) {
        data.frame(
          Medida = "Sin datos todavía",
          Valor = ""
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
              text = "Temperatura superficial terrestre, °C",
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
      lstf_set_selection_inputs_enabled(TRUE)

      withProgress(message = "Searching GOES LSTF", value = 0, {
        incProgress(0.1, detail = "Searching local files")

        result <- tryCatch({
          lstf_search_or_download_selection(
            download_dir = download_dir,
            position = input$lstf_position,
            date_mode = input$lstf_date_mode,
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

        if (isTRUE(result$downloaded)) {
          add_status("Missing LSTF slot(s) were downloaded when available online.")
        } else {
          add_status("No download was performed.")
        }

        n_candidates <- if (is.null(result$candidates)) 0L else nrow(result$candidates)

        if (n_candidates > 0) {
          add_status("Choose one file from the selector/table and close the lock before processing.")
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

    observeEvent(input$toggle_lstf_file_lock, {
      candidates <- lstf_candidates()

      if (is.null(candidates) || nrow(candidates) == 0) {
        showNotification("Search or download a LSTF file first.", type = "warning", duration = 5)
        return()
      }

      if (isTRUE(lstf_file_locked())) {
        lstf_file_locked(FALSE)
        lstf_locked_file(NULL)
        lstf_set_selection_inputs_enabled(TRUE)
        status_text(paste0(status_text(), "\n", timestamp_ms(), " - File selection unlocked."))
        return()
      }

      selected_file <- input$lstf_candidate_file

      if (is.null(selected_file) || !nzchar(selected_file) || !file.exists(selected_file)) {
        showNotification("Select a valid LSTF .nc file before locking.", type = "error", duration = 6)
        return()
      }

      if (!lstf_path_is_inside_dir(selected_file, download_dir)) {
        showNotification("The selected file is outside the configured download folder.", type = "error", duration = 8)
        return()
      }

      lstf_locked_file(normalizePath(selected_file, winslash = "/", mustWork = TRUE))
      lstf_file_locked(TRUE)
      lstf_set_selection_inputs_enabled(FALSE)
      status_text(paste0(status_text(), "\n", timestamp_ms(), " - File selection locked: ", basename(selected_file)))
    }, ignoreInit = TRUE)

    observeEvent(input$process_lstf, {
      if (!isTRUE(lstf_file_locked()) || is.null(lstf_locked_file())) {
        showNotification("Lock one LSTF file before processing.", type = "warning", duration = 6)
        return()
      }

      locked_file <- lstf_locked_file()

      if (!file.exists(locked_file)) {
        showNotification("The locked file no longer exists.", type = "error", duration = 8)
        return()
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

      withProgress(message = "Processing GOES LSTF", value = 0, {
        step <- 0

        progress_status <- function(txt) {
          step <<- min(step + 1, 18)
          incProgress(amount = 1 / 18, detail = txt)
          add_status(txt)
        }

        info <- tryCatch({
          progress_status("Processing the locked NetCDF file with Python pipeline.")

          lstf_process_existing_nc(
            nc_file = locked_file,
            source_label = basename(locked_file),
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

        progress_status("Loading PNG from data_proc for the selected map projection...")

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

        progress_status("Image loaded into the map.")

        showNotification(
          paste("LSTF image processed with Python pipeline:", basename(info$key)),
          type = "message",
          duration = 6
        )
      })
    }, ignoreInit = TRUE)
  })
}

# Alias v04 opcionales para nuevos llamados

