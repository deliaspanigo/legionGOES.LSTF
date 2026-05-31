# ============================================================
# mod_goes_lstf_desktop01.R
# ------------------------------------------------------------
# Módulo Shiny reducido para GOES ABI-L2-LSTF.
# Contiene solamente:
#   1) elección de tiempo / posición
#   2) listado de archivos NetCDF locales y online
#   3) descarga del NetCDF si no está local
#   4) ejecución del pipeline Python
#   5) tabla de outputs + consola
#
# NO contiene mapas, Leaflet, escritorios visuales, capturas,
# toolbars, layout de instancias ni paneles WGS84/Mercator.
#
# Requiere que el pipeline Python esté accesible como en tu app original:
#   legion_goes.pycode_actions.pack01.a03_processing.sp001_single.f03_pipelines.ABI_L2_LSTF.pipeline_ABI_L2_LSTF
#   run_pipeline_ABI_L2_LSTF()
#
# Variables de entorno recomendadas:
#   Sys.setenv(LEGION_GOES_PYTHON_EXE  = "C:/.../python.exe")
#   Sys.setenv(LEGION_GOES_PYTHON_CODE = "C:/.../python_code")
# ============================================================

library(shiny)
library(DT)
library(httr)
library(xml2)
library(stringr)
library(lubridate)
library(jsonlite)
library(processx)
library(png)

# ============================================================
# 0) CONFIGURACIÓN
# ============================================================

LSTF01_PRODUCT <- "ABI-L2-LSTF"
LSTF01_DATA_PROC_RESOURCE_BASE <- "lstf01_data_proc"
LSTF01_LATEST_LOOKBACK_HOURS <- 24L

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

lstf01_timestamp <- function() {
  format(Sys.time(), "%H:%M:%OS3")
}

lstf01_norm_path <- function(x, mustWork = FALSE) {
  normalizePath(x, winslash = "/", mustWork = mustWork)
}

lstf01_default_status_fun <- function(txt) {
  message(txt)
}

lstf01_make_instance_key <- function(x, fallback = "lstf01") {
  x <- as.character(x[[1]])
  x <- gsub("[^A-Za-z0-9_]", "_", x)
  if (!nzchar(x)) x <- fallback
  x
}

lstf01_normalize_download_dir <- function(download_dir) {
  if (is.null(download_dir) || length(download_dir) == 0 || !nzchar(trimws(download_dir[[1]]))) {
    stop("str_folder_path_data_raw es requerido para este módulo.")
  }

  download_dir <- normalizePath(
    trimws(download_dir[[1]]),
    winslash = "/",
    mustWork = FALSE
  )

  dir.create(download_dir, recursive = TRUE, showWarnings = FALSE)
  normalizePath(download_dir, winslash = "/", mustWork = TRUE)
}

lstf01_find_parent_named <- function(path, folder_name) {
  p <- lstf01_norm_path(path, mustWork = TRUE)
  if (file.exists(p) && !dir.exists(p)) p <- dirname(p)

  folder_name_low <- tolower(folder_name)

  repeat {
    if (tolower(basename(p)) == folder_name_low) return(p)
    parent <- dirname(p)
    if (identical(parent, p)) return(NA_character_)
    p <- parent
  }
}

lstf01_data_proc_from_data_raw <- function(data_raw_dir) {
  data_raw_dir <- lstf01_norm_path(data_raw_dir, mustWork = TRUE)
  data_proc_dir <- file.path(dirname(data_raw_dir), "data_proc")
  dir.create(data_proc_dir, recursive = TRUE, showWarnings = FALSE)
  lstf01_norm_path(data_proc_dir, mustWork = TRUE)
}

lstf01_data_proc_from_nc <- function(nc_file) {
  data_raw_dir <- lstf01_find_parent_named(nc_file, "data_raw")

  if (!is.na(data_raw_dir) && nzchar(data_raw_dir)) {
    return(lstf01_data_proc_from_data_raw(data_raw_dir))
  }

  fallback <- file.path(dirname(nc_file), "data_proc")
  dir.create(fallback, recursive = TRUE, showWarnings = FALSE)
  lstf01_norm_path(fallback, mustWork = TRUE)
}

lstf01_set_data_proc_resource_path <- function(data_proc_dir, resource_path) {
  data_proc_dir <- lstf01_norm_path(data_proc_dir, mustWork = TRUE)
  resource_path <- lstf01_make_instance_key(resource_path, fallback = LSTF01_DATA_PROC_RESOURCE_BASE)

  try(shiny::removeResourcePath(resource_path), silent = TRUE)
  shiny::addResourcePath(prefix = resource_path, directoryPath = data_proc_dir)

  invisible(resource_path)
}

lstf01_path_is_inside_dir <- function(path, dir) {
  if (is.null(path) || length(path) == 0 || !nzchar(path[[1]])) return(FALSE)
  if (!file.exists(path[[1]])) return(FALSE)

  path_norm <- normalizePath(path[[1]], winslash = "/", mustWork = TRUE)
  dir_norm <- normalizePath(dir, winslash = "/", mustWork = TRUE)

  path_norm_low <- tolower(path_norm)
  dir_norm_low <- tolower(dir_norm)

  identical(path_norm_low, dir_norm_low) ||
    startsWith(path_norm_low, paste0(dir_norm_low, "/"))
}

lstf01_data_proc_url <- function(file_path, data_proc_dir, resource_path) {
  if (is.null(file_path) || length(file_path) == 0 || is.na(file_path) || !nzchar(file_path)) return(NA_character_)
  if (!file.exists(file_path)) return(NA_character_)
  if (!lstf01_path_is_inside_dir(file_path, data_proc_dir)) return(NA_character_)

  file_path <- lstf01_norm_path(file_path, mustWork = TRUE)
  data_proc_dir <- lstf01_norm_path(data_proc_dir, mustWork = TRUE)

  rel <- substring(file_path, nchar(data_proc_dir) + 2)
  rel_parts <- strsplit(rel, "/", fixed = TRUE)[[1]]
  rel_url <- paste(utils::URLencode(rel_parts, reserved = TRUE), collapse = "/")
  version <- as.numeric(file.info(file_path)$mtime)

  paste0(resource_path, "/", rel_url, "?v=", version)
}

# ============================================================
# 1) PYTHON PIPELINE
# ============================================================

lstf01_guess_python_runtime <- function() {
  env_py <- Sys.getenv("LEGION_GOES_PYTHON_EXE", unset = "")
  env_code <- Sys.getenv("LEGION_GOES_PYTHON_CODE", unset = "")

  if (nzchar(env_py) && nzchar(env_code)) {
    return(list(
      python_exe = lstf01_norm_path(env_py, mustWork = TRUE),
      python_code = lstf01_norm_path(env_code, mustWork = TRUE)
    ))
  }

  # Fallback para estructura portable esperada por tu instalador original:
  # f01_installer_legion/
  #   App/R-Portable/
  #   App/Python-Portable/Python312/python.exe
  #   python_code/
  r_home <- lstf01_norm_path(R.home(), mustWork = TRUE)
  app_folder <- dirname(r_home)
  base_dir <- dirname(app_folder)

  python_exe <- file.path(app_folder, "Python-Portable", "Python312", "python.exe")
  python_code <- file.path(base_dir, "python_code")

  list(
    python_exe = lstf01_norm_path(python_exe, mustWork = TRUE),
    python_code = lstf01_norm_path(python_code, mustWork = TRUE)
  )
}

lstf01_write_pipeline_bridge <- function() {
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
    "parser.add_argument('--fnps', default='fnp01,fnp02')",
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

  bridge_file <- tempfile(pattern = "legion_lstf01_pipeline_bridge_", fileext = ".py")
  writeLines(bridge_code, bridge_file, useBytes = TRUE)
  lstf01_norm_path(bridge_file, mustWork = TRUE)
}

lstf01_run_python_pipeline <- function(
    nc_file,
    data_proc_dir,
    overwrite = FALSE,
    fnps = c("fnp01", "fnp02"),
    echo_logs = TRUE
) {
  runtime <- lstf01_guess_python_runtime()

  python_exe <- runtime$python_exe
  python_code <- runtime$python_code

  if (!file.exists(python_exe)) stop("No existe Python: ", python_exe)
  if (!dir.exists(python_code)) stop("No existe python_code: ", python_code)
  if (!file.exists(nc_file)) stop("No existe el archivo NC: ", nc_file)

  dir.create(data_proc_dir, recursive = TRUE, showWarnings = FALSE)
  data_proc_dir <- lstf01_norm_path(data_proc_dir, mustWork = TRUE)

  bridge_file <- lstf01_write_pipeline_bridge()
  json_out <- tempfile(pattern = "legion_lstf01_manifest_copy_", fileext = ".json")

  old_pythonpath <- Sys.getenv("PYTHONPATH")
  old_path <- Sys.getenv("PATH")

  on.exit({
    Sys.setenv(PYTHONPATH = old_pythonpath, PATH = old_path)
    if (file.exists(bridge_file)) unlink(bridge_file)
    if (file.exists(json_out)) unlink(json_out)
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
      "--nc-path", lstf01_norm_path(nc_file, mustWork = TRUE),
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

  if (!file.exists(json_out)) {
    stop(
      "Python no generó el JSON de salida.\n\nSTDOUT:\n",
      paste(res$stdout, collapse = "\n"),
      "\n\nSTDERR:\n",
      paste(res$stderr, collapse = "\n")
    )
  }

  manifest <- jsonlite::fromJSON(json_out, simplifyVector = FALSE)

  list(process = res, manifest = manifest)
}

lstf01_get_output_path <- function(manifest, key, fnp_id = "fnp01") {
  if (is.null(manifest$outputs) || is.null(manifest$outputs[[fnp_id]]) || is.null(manifest$outputs[[fnp_id]][[key]])) {
    return(NA_character_)
  }

  p <- manifest$outputs[[fnp_id]][[key]]$path

  if (is.null(p) || is.na(p) || !nzchar(p) || !file.exists(p)) {
    return(NA_character_)
  }

  lstf01_norm_path(p, mustWork = TRUE)
}

lstf01_first_existing_output <- function(manifest, keys, fnp_id = "fnp01") {
  for (k in keys) {
    p <- lstf01_get_output_path(manifest, k, fnp_id = fnp_id)
    if (!is.na(p) && file.exists(p)) return(p)
  }
  NA_character_
}

lstf01_outputs_df_from_manifest <- function(manifest, fnp_id = "fnp01") {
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

  if (is.null(manifest) || is.null(manifest$outputs) || is.null(manifest$outputs[[fnp_id]])) return(empty)

  outs <- manifest$outputs[[fnp_id]]
  if (length(outs) == 0) return(empty)

  rows <- lapply(names(outs), function(k) {
    x <- outs[[k]]
    p <- if (!is.null(x$path)) x$path else NA_character_
    file_name <- if (!is.null(x$file_name)) x$file_name else if (!is.na(p)) basename(p) else NA_character_
    exists <- !is.na(p) && file.exists(p)
    size_bytes <- if (!is.null(x$size_bytes)) suppressWarnings(as.numeric(x$size_bytes)) else NA_real_

    if (exists && (is.na(size_bytes) || size_bytes <= 0)) {
      size_bytes <- file.info(p)$size
    }

    data.frame(
      fnp_id = fnp_id,
      key = k,
      file_name = file_name,
      path = if (exists) lstf01_norm_path(p, mustWork = TRUE) else NA_character_,
      extension = tolower(tools::file_ext(file_name)),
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

lstf01_outputs_df_all_from_manifest <- function(manifest, fnp_ids = NULL) {
  if (is.null(manifest) || is.null(manifest$outputs) || length(manifest$outputs) == 0) {
    return(data.frame())
  }

  if (is.null(fnp_ids)) fnp_ids <- names(manifest$outputs)

  pieces <- lapply(fnp_ids, function(fid) lstf01_outputs_df_from_manifest(manifest, fnp_id = fid))
  pieces <- pieces[vapply(pieces, nrow, integer(1)) > 0]

  if (length(pieces) == 0) return(data.frame())

  out <- do.call(rbind, pieces)
  rownames(out) <- NULL
  out
}

lstf01_read_python_table_json <- function(manifest, key, fnp_id = "fnp02") {
  p <- lstf01_get_output_path(manifest, key, fnp_id = fnp_id)
  if (is.na(p) || !file.exists(p)) return(NULL)

  out <- jsonlite::fromJSON(p, simplifyDataFrame = TRUE)
  if (is.data.frame(out)) return(out)
  as.data.frame(out, stringsAsFactors = FALSE)
}

lstf01_png_dimensions <- function(png_path) {
  if (is.na(png_path) || !file.exists(png_path)) return(c(nrow = NA_integer_, ncol = NA_integer_))

  dims <- tryCatch({
    img <- png::readPNG(png_path)
    dim(img)
  }, error = function(e) NULL)

  if (is.null(dims) || length(dims) < 2) return(c(nrow = NA_integer_, ncol = NA_integer_))
  c(nrow = dims[[1]], ncol = dims[[2]])
}

lstf01_process_existing_nc <- function(
    nc_file,
    source_label = NA_character_,
    status_fun = lstf01_default_status_fun,
    data_proc_resource_path = LSTF01_DATA_PROC_RESOURCE_BASE
) {
  if (is.null(nc_file) || length(nc_file) == 0 || !nzchar(nc_file)) {
    stop("No se indicó un NetCDF local.")
  }
  if (!file.exists(nc_file)) stop("No existe el NetCDF local: ", nc_file)

  nc_file_norm <- normalizePath(nc_file, winslash = "/", mustWork = TRUE)
  data_proc_dir <- lstf01_data_proc_from_nc(nc_file_norm)

  status_fun("NetCDF listo.")
  status_fun(paste("NC:", basename(nc_file_norm)))
  status_fun(paste("data_proc:", data_proc_dir))
  status_fun("Ejecutando pipeline Python LSTF...")

  data_proc_resource_path <- lstf01_make_instance_key(data_proc_resource_path, fallback = LSTF01_DATA_PROC_RESOURCE_BASE)
  lstf01_set_data_proc_resource_path(data_proc_dir, resource_path = data_proc_resource_path)

  pipeline <- lstf01_run_python_pipeline(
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
      manifest$status %||% "sin status",
      "\nError: ",
      manifest$error %||% "sin error informado"
    )
  }

  outputs_df <- lstf01_outputs_df_all_from_manifest(manifest)

  if (nrow(outputs_df) > 0) {
    outputs_df$url <- vapply(
      outputs_df$path,
      lstf01_data_proc_url,
      character(1),
      data_proc_dir = data_proc_dir,
      resource_path = data_proc_resource_path
    )
  }

  goes_png <- lstf01_first_existing_output(manifest, c("goes_native_color_png", "goes_native_grey_png"))
  wgs84_png <- lstf01_first_existing_output(manifest, c("wgs84_color_png", "wgs84_grey_png"))
  mercator_png <- lstf01_first_existing_output(manifest, c("mercator_color_png", "mercator_grey_png"))

  if (!is.na(goes_png)) status_fun(paste("PNG GOES:", basename(goes_png)))
  if (!is.na(wgs84_png)) status_fun(paste("PNG WGS84:", basename(wgs84_png)))
  if (!is.na(mercator_png)) status_fun(paste("PNG Mercator:", basename(mercator_png)))

  status_fun(paste("Pipeline terminado:", manifest$status %||% "OK"))
  status_fun("Procesamiento completo.")

  list(
    key = ifelse(is.na(source_label) || !nzchar(source_label), basename(nc_file_norm), source_label),
    path = nc_file_norm,
    processed = list(
      data_proc_dir = data_proc_dir,
      data_proc_resource_path = data_proc_resource_path,
      manifest = manifest,
      outputs_df = outputs_df,
      manifest_path = manifest$manifest_path %||% NA_character_,
      pipeline_log_path = manifest$pipeline_log_path %||% NA_character_,
      error_log_path = manifest$error_log_path %||% NA_character_,
      goes_png = goes_png,
      wgs84_png = wgs84_png,
      mercator_png = mercator_png,
      histogram_plot_html = lstf01_first_existing_output(manifest, c("histogram_plot_html"), fnp_id = "fnp02"),
      boxplot_plot_html = lstf01_first_existing_output(manifest, c("boxplot_plot_html"), fnp_id = "fnp02"),
      general_info = lstf01_read_python_table_json(manifest, "table_general_info_json", fnp_id = "fnp02"),
      pixel_info = lstf01_read_python_table_json(manifest, "table_pixel_info_json", fnp_id = "fnp02"),
      position_stats = lstf01_read_python_table_json(manifest, "table_position_stats_json", fnp_id = "fnp02"),
      dispersion_stats = lstf01_read_python_table_json(manifest, "table_dispersion_stats_json", fnp_id = "fnp02")
    )
  )
}

# ============================================================
# 2) GOES / LISTADO / DESCARGA
# ============================================================

lstf01_goes_core_function <- function(fn) {
  if (exists(fn, mode = "function", inherits = TRUE)) {
    return(get(fn, mode = "function", inherits = TRUE))
  }

  ns_candidates <- unique(c("legionGOES.downloader", loadedNamespaces()))

  for (ns_name in ns_candidates) {
    ns <- tryCatch(asNamespace(ns_name), error = function(e) NULL)
    if (!is.null(ns) && exists(fn, envir = ns, mode = "function", inherits = FALSE)) {
      return(get(fn, envir = ns, mode = "function", inherits = FALSE))
    }
  }

  NULL
}

lstf01_resolve_satellite <- function(position = "EAST", date_utc = Sys.Date()) {
  position <- toupper(as.character(position[[1]]))
  date_utc <- as.Date(date_utc)

  core_resolve <- lstf01_goes_core_function("goes_resolve_satellite")
  core_code <- lstf01_goes_core_function("goes_satellite_code")

  if (!is.null(core_resolve) && !is.null(core_code)) {
    sat <- core_resolve(position, date_utc)
    code <- core_code(sat$satellite)
    return(list(bucket = sat$bucket, satellite = sat$satellite, code = code))
  }

  # Fallback simple para fechas actuales/recientes.
  # Si trabajás con años históricos, conviene cargar legionGOES.downloader.
  if (identical(position, "WEST")) {
    return(list(bucket = "noaa-goes18", satellite = "GOES-18", code = "G18"))
  }

  list(bucket = "noaa-goes19", satellite = "GOES-19", code = "G19")
}

lstf01_make_goes_prefix <- function(time_utc, product = LSTF01_PRODUCT) {
  time_utc <- lubridate::with_tz(time_utc, "UTC")

  year <- format(time_utc, "%Y")
  doy  <- format(time_utc, "%j")
  hour <- format(time_utc, "%H")

  paste0(product, "/", year, "/", doy, "/", hour, "/")
}

lstf01_list_s3_keys <- function(bucket, prefix) {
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

lstf01_get_online_file_size <- function(bucket, key) {
  url <- paste0("https://", bucket, ".s3.amazonaws.com/", key)
  res <- httr::HEAD(url)

  if (httr::status_code(res) != 200) {
    warning("No se pudo consultar el tamaño online. HTTP: ", httr::status_code(res))
    return(NA_real_)
  }

  size <- httr::headers(res)[["content-length"]]
  if (is.null(size)) return(NA_real_)
  as.numeric(size)
}

lstf01_download_s3_object <- function(bucket, key, dest_dir, status_fun = lstf01_default_status_fun) {
  filename <- basename(key)
  dest <- file.path(dest_dir, filename)
  url <- paste0("https://", bucket, ".s3.amazonaws.com/", key)

  status_fun("Consultando tamaño remoto...")
  online_size <- lstf01_get_online_file_size(bucket, key)

  if (!is.na(online_size)) {
    status_fun(paste("Peso online:", round(online_size / 1024^2, 2), "MB"))
  }

  if (file.exists(dest)) {
    local_size <- file.info(dest)$size
    if (!is.na(online_size) && !is.na(local_size) && online_size == local_size) {
      status_fun("El archivo local coincide con el remoto. Se reutiliza.")
      return(lstf01_norm_path(dest, mustWork = TRUE))
    }
    status_fun("El archivo local no coincide. Se descarga nuevamente.")
    unlink(dest)
  }

  status_fun("Descargando NetCDF...")

  ok <- tryCatch({
    utils::download.file(url = url, destfile = dest, mode = "wb", quiet = FALSE)
    TRUE
  }, error = function(e) {
    warning("Error descargando archivo: ", e$message)
    FALSE
  })

  if (!ok || !file.exists(dest)) return(NA_character_)

  local_size <- file.info(dest)$size

  if (!is.na(online_size) && !is.na(local_size) && online_size != local_size) {
    unlink(dest)
    stop("La descarga quedó incompleta. Online: ", online_size, " bytes; local: ", local_size, " bytes.")
  }

  status_fun(paste("Descarga terminada:", round(local_size / 1024^2, 2), "MB"))
  lstf01_norm_path(dest, mustWork = TRUE)
}

lstf01_parse_goes_start_time_from_file <- function(file) {
  stamp <- sub("^.*_s([0-9]{13,14}).*$", "\\1", basename(file))

  out <- rep(as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"), length(file))
  ok <- grepl("^[0-9]{13,14}$", stamp)
  if (!any(ok)) return(out)

  stamp_ok <- stamp[ok]

  year <- as.integer(substr(stamp_ok, 1, 4))
  jday <- as.integer(substr(stamp_ok, 5, 7))
  hour <- as.integer(substr(stamp_ok, 8, 9))
  minute <- as.integer(substr(stamp_ok, 10, 11))
  second <- as.integer(substr(stamp_ok, 12, 13))

  day <- as.Date(jday - 1, origin = sprintf("%04d-01-01", year))

  out[ok] <- as.POSIXct(
    paste(day, sprintf("%02d:%02d:%02d", hour, minute, second)),
    tz = "UTC"
  )

  out
}

lstf01_list_local_nc_files <- function(download_dir) {
  download_dir <- normalizePath(download_dir, winslash = "/", mustWork = TRUE)

  paths <- list.files(
    download_dir,
    pattern = "\\.nc$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(paths) == 0) {
    return(data.frame(path = character(), file = character(), size_mb = numeric(), modified = as.POSIXct(character()), stringsAsFactors = FALSE))
  }

  paths <- normalizePath(paths, winslash = "/", mustWork = FALSE)
  is_lstf <- grepl("ABI-L2-LSTF|LSTF", basename(paths), ignore.case = TRUE) |
    grepl("ABI-L2-LSTF", paths, ignore.case = TRUE)
  paths <- paths[is_lstf]

  if (length(paths) == 0) {
    return(data.frame(path = character(), file = character(), size_mb = numeric(), modified = as.POSIXct(character()), stringsAsFactors = FALSE))
  }

  info <- file.info(paths)

  out <- data.frame(
    path = paths,
    file = basename(paths),
    size_mb = round(info$size / 1024^2, 3),
    modified = info$mtime,
    stringsAsFactors = FALSE
  )

  out <- out[order(out$modified, decreasing = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}

lstf01_make_date_sequence <- function(date_mode, single_date, date_range) {
  date_mode <- as.character(if (is.null(date_mode) || length(date_mode) == 0) "single" else date_mode[[1]])

  if (identical(date_mode, "single")) {
    d <- as.Date(single_date)
    if (is.na(d)) stop("Fecha UTC inválida.")
    return(d)
  }

  dr <- as.Date(date_range)
  if (length(dr) < 2 || any(is.na(dr))) stop("Rango UTC inválido.")
  if (dr[[2]] < dr[[1]]) stop("El fin del rango UTC no puede ser anterior al inicio.")

  seq.Date(from = dr[[1]], to = dr[[2]], by = "day")
}

lstf01_make_requested_slots <- function(dates_utc, hour_utc = "ALL") {
  dates_utc <- as.Date(dates_utc)
  dates_utc <- dates_utc[!is.na(dates_utc)]
  if (length(dates_utc) == 0) stop("No hay fechas UTC válidas.")

  hour_utc <- as.character((hour_utc %||% "ALL")[[1]])

  hours <- if (identical(hour_utc, "ALL")) {
    sprintf("%02d", 0:23)
  } else {
    hh <- as.integer(hour_utc)
    if (is.na(hh) || hh < 0 || hh > 23) stop("Hora UTC inválida.")
    sprintf("%02d", hh)
  }

  grid <- expand.grid(date_utc = as.character(dates_utc), hour_utc = hours, stringsAsFactors = FALSE)
  grid$slot_key <- paste(grid$date_utc, grid$hour_utc, sep = "|")
  grid
}

lstf01_candidate_row_from_expected <- function(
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
    start_time_utc <- lstf01_parse_goes_start_time_from_file(file_name)
  }

  if (is.null(key) || length(key) == 0 || is.na(key[[1]]) || !nzchar(key[[1]])) {
    key <- file_name
  }

  date_utc <- if (!is.na(start_time_utc[[1]])) as.character(as.Date(start_time_utc[[1]], tz = "UTC")) else NA_character_
  hour_utc <- if (!is.na(start_time_utc[[1]])) format(start_time_utc[[1]], "%H", tz = "UTC") else NA_character_

  short_label <- if (!is.na(start_time_utc[[1]])) {
    paste0(format(start_time_utc[[1]], "%Y-%m-%d %H:%M UTC", tz = "UTC"), " | ", ifelse(is.na(size_mb), "no local", paste0(size_mb, " MB")))
  } else {
    paste0(file_name, " | ", ifelse(is.na(size_mb), "no local", paste0(size_mb, " MB")))
  }

  data.frame(
    path = path,
    file = file_name,
    is_local = exists_local,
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
    stringsAsFactors = FALSE
  )
}

lstf01_filter_local_candidates <- function(download_dir, position = "EAST", dates_utc, hour_utc = "ALL") {
  files <- lstf01_list_local_nc_files(download_dir)
  if (is.null(files) || nrow(files) == 0) return(data.frame())

  dates_utc <- as.Date(dates_utc)
  dates_utc <- dates_utc[!is.na(dates_utc)]
  if (length(dates_utc) == 0) stop("Selección de fecha UTC inválida.")

  hour_utc <- as.character((hour_utc %||% "ALL")[[1]])
  if (!identical(hour_utc, "ALL")) {
    hh <- as.integer(hour_utc)
    if (is.na(hh) || hh < 0 || hh > 23) stop("Hora UTC inválida.")
    hour_utc <- sprintf("%02d", hh)
  }

  start_time <- lstf01_parse_goes_start_time_from_file(files$file)
  file_date <- as.Date(start_time, tz = "UTC")
  file_hour <- format(start_time, "%H", tz = "UTC")

  keep_date <- !is.na(start_time) & file_date %in% dates_utc
  keep_hour <- if (identical(hour_utc, "ALL")) rep(TRUE, length(start_time)) else file_hour == hour_utc
  keep_sat <- rep(FALSE, length(start_time))

  valid_dates <- unique(file_date[keep_date & !is.na(file_date)])
  for (d_chr in as.character(valid_dates)) {
    sat <- lstf01_resolve_satellite(position, as.Date(d_chr))
    idx <- which(file_date == as.Date(d_chr))
    keep_sat[idx] <- grepl(paste0("_", sat$code, "_s"), files$file[idx], fixed = TRUE)
  }

  keep <- keep_date & keep_hour & keep_sat
  local <- files[keep, , drop = FALSE]
  if (nrow(local) == 0) return(data.frame())

  rows <- lapply(seq_len(nrow(local)), function(i) {
    sat <- lstf01_resolve_satellite(position, as.Date(start_time[keep][i], tz = "UTC"))
    lstf01_candidate_row_from_expected(
      path = local$path[[i]],
      position = position,
      bucket = sat$bucket,
      satellite = sat$satellite,
      key = basename(local$path[[i]]),
      start_time_utc = start_time[keep][i]
    )
  })

  out <- do.call(rbind, rows)
  out <- out[order(out$start_time_utc, out$file), , drop = FALSE]
  rownames(out) <- NULL
  out
}

lstf01_find_latest_candidate_for_position <- function(
    position = "EAST",
    download_dir,
    hours_back = LSTF01_LATEST_LOOKBACK_HOURS,
    status_fun = lstf01_default_status_fun
) {
  position <- toupper(as.character(position[[1]]))
  hours_back <- suppressWarnings(as.integer(hours_back[[1]]))
  if (is.na(hours_back) || hours_back < 1) hours_back <- LSTF01_LATEST_LOOKBACK_HOURS
  hours_back <- min(hours_back, 72L)

  download_dir <- lstf01_normalize_download_dir(download_dir)

  now_utc <- lubridate::with_tz(Sys.time(), "UTC")
  times <- seq(from = now_utc - lubridate::hours(hours_back), to = now_utc, by = "1 hour")
  times <- sort(times)

  status_fun("Buscando último archivo LSTF disponible sin descargar...")

  candidates <- list()

  for (tt in times) {
    tt <- lubridate::with_tz(tt, "UTC")
    sat <- lstf01_resolve_satellite(position, as.Date(tt, tz = "UTC"))
    px <- lstf01_make_goes_prefix(tt)

    status_fun(paste("Listando:", sat$bucket, "/", px))

    keys <- tryCatch(lstf01_list_s3_keys(sat$bucket, px), error = function(e) character())
    keys <- keys[stringr::str_detect(keys, "\\.nc$")]
    keys <- keys[grepl(paste0("_", sat$code, "_s"), basename(keys), fixed = TRUE)]

    if (length(keys) > 0) {
      for (key_now in keys) {
        candidates[[length(candidates) + 1L]] <- data.frame(
          bucket = sat$bucket,
          key = key_now,
          satellite = sat$satellite,
          file = basename(key_now),
          stringsAsFactors = FALSE
        )
      }
    }
  }

  if (length(candidates) == 0) stop("No se encontró ningún archivo LSTF disponible.")

  candidates <- do.call(rbind, candidates)
  candidates$start_time_utc <- lstf01_parse_goes_start_time_from_file(candidates$file)
  candidates <- candidates[!is.na(candidates$start_time_utc), , drop = FALSE]
  if (nrow(candidates) == 0) stop("Se encontraron archivos, pero no se pudo parsear la fecha/hora desde el nombre.")

  candidates <- candidates[order(candidates$start_time_utc, candidates$key, decreasing = TRUE), , drop = FALSE]
  latest <- candidates[1, , drop = FALSE]

  local_path <- file.path(download_dir, latest$file[[1]])

  status_fun(paste("Último archivo online:", latest$file[[1]]))
  status_fun(paste("Hora UTC:", format(latest$start_time_utc[[1]], "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")))

  lstf01_candidate_row_from_expected(
    path = local_path,
    position = position,
    bucket = latest$bucket[[1]],
    satellite = latest$satellite[[1]],
    key = latest$key[[1]],
    start_time_utc = latest$start_time_utc[[1]]
  )
}

lstf01_list_candidates_online_local <- function(
    download_dir,
    position = "EAST",
    date_mode = "single",
    single_date_utc,
    date_range_utc,
    hour_utc = "ALL",
    include_online = TRUE,
    status_fun = lstf01_default_status_fun
) {
  download_dir <- lstf01_normalize_download_dir(download_dir)

  dates_utc <- lstf01_make_date_sequence(
    date_mode = date_mode,
    single_date = single_date_utc,
    date_range = date_range_utc
  )

  requested_slots <- lstf01_make_requested_slots(dates_utc = dates_utc, hour_utc = hour_utc)

  status_fun("Listando archivos LSTF locales/online. Todavía no se descarga nada.")
  status_fun(paste("Días UTC:", paste(as.character(dates_utc), collapse = ", ")))
  status_fun(paste("Hora UTC:", as.character(hour_utc)))

  local_candidates <- tryCatch({
    lstf01_filter_local_candidates(
      download_dir = download_dir,
      position = position,
      dates_utc = dates_utc,
      hour_utc = hour_utc
    )
  }, error = function(e) {
    status_fun(paste("Advertencia listando local:", e$message))
    data.frame()
  })

  online_rows <- list()

  if (isTRUE(include_online)) {
    for (i in seq_len(nrow(requested_slots))) {
      slot_date <- as.Date(requested_slots$date_utc[[i]])
      slot_hour <- requested_slots$hour_utc[[i]]

      tt <- as.POSIXct(paste0(as.character(slot_date), " ", slot_hour, ":00:00"), tz = "UTC")
      sat <- lstf01_resolve_satellite(position, slot_date)
      px <- lstf01_make_goes_prefix(tt)

      status_fun(paste("Listando online:", sat$bucket, "/", px))

      keys <- tryCatch(lstf01_list_s3_keys(sat$bucket, px), error = function(e) {
        status_fun(paste("Advertencia online:", e$message))
        character()
      })

      keys <- keys[stringr::str_detect(keys, "\\.nc$")]
      keys <- keys[grepl(paste0("_", sat$code, "_s"), basename(keys), fixed = TRUE)]

      if (length(keys) == 0) next

      for (key_now in keys) {
        file_now <- basename(key_now)
        local_path <- file.path(download_dir, file_now)
        start_time_utc <- lstf01_parse_goes_start_time_from_file(file_now)

        online_rows[[length(online_rows) + 1L]] <- lstf01_candidate_row_from_expected(
          path = local_path,
          position = position,
          bucket = sat$bucket,
          satellite = sat$satellite,
          key = key_now,
          start_time_utc = start_time_utc
        )
      }
    }
  }

  pieces <- list()
  if (!is.null(local_candidates) && nrow(local_candidates) > 0) pieces[[length(pieces) + 1L]] <- local_candidates
  if (length(online_rows) > 0) pieces[[length(pieces) + 1L]] <- do.call(rbind, online_rows)

  if (length(pieces) == 0) return(data.frame())

  all_cols <- unique(unlist(lapply(pieces, names)))
  pieces <- lapply(pieces, function(df) {
    missing_cols <- setdiff(all_cols, names(df))
    for (mc in missing_cols) df[[mc]] <- NA
    df[, all_cols, drop = FALSE]
  })

  out <- do.call(rbind, pieces)
  out$file_key <- ifelse(!is.na(out$file) & nzchar(out$file), out$file, basename(out$path))
  out <- out[!duplicated(out$file_key), , drop = FALSE]
  out$file_key <- NULL

  if ("start_time_utc" %in% names(out)) out <- out[order(out$start_time_utc, out$file), , drop = FALSE]
  rownames(out) <- NULL

  out
}

lstf01_download_candidate <- function(candidate_row, download_dir, status_fun = lstf01_default_status_fun) {
  if (!is.data.frame(candidate_row) || nrow(candidate_row) != 1) {
    stop("Se esperaba una sola fila candidata.")
  }

  path_now <- candidate_row$path[[1]]

  if (!is.na(path_now) && nzchar(path_now) && file.exists(path_now)) {
    status_fun("El NetCDF ya existe localmente. Se reutiliza.")
    return(lstf01_norm_path(path_now, mustWork = TRUE))
  }

  bucket_now <- candidate_row$bucket[[1]]
  key_now <- candidate_row$key[[1]]

  if (is.na(bucket_now) || !nzchar(bucket_now) || is.na(key_now) || !nzchar(key_now)) {
    stop("El candidato no está local y no tiene bucket/key para descargar.")
  }

  lstf01_download_s3_object(
    bucket = bucket_now,
    key = key_now,
    dest_dir = download_dir,
    status_fun = status_fun
  )
}

# ============================================================
# 3) UI DEL MÓDULO
# ============================================================

mod_goes_lstf_desktop01_ui <- function(id) {
  ns <- NS(id)

  tagList(
    tags$head(
      tags$style(HTML("\n        .lstf01-wrap {\n          font-family: Arial, sans-serif;\n          padding: 14px;\n          background: #0b1117;\n          color: #eef7fb;\n          min-height: 100vh;\n        }\n        .lstf01-title {\n          display: flex;\n          justify-content: space-between;\n          gap: 12px;\n          align-items: baseline;\n          margin-bottom: 12px;\n        }\n        .lstf01-title h2 { margin: 0; font-weight: 800; }\n        .lstf01-subtitle { color: #9cc8d3; font-size: 13px; }\n        .lstf01-grid {\n          display: grid;\n          grid-template-columns: 360px minmax(0, 1fr);\n          gap: 12px;\n          align-items: start;\n        }\n        .lstf01-card {\n          border: 1px solid rgba(104, 211, 230, 0.35);\n          background: rgba(255,255,255,0.055);\n          border-radius: 12px;\n          padding: 12px;\n          box-shadow: 0 8px 24px rgba(0,0,0,0.22);\n        }\n        .lstf01-card h3, .lstf01-card h4 {\n          margin-top: 0;\n          color: #ffffff;\n        }\n        .lstf01-card label, .lstf01-card .control-label { color: #d7f7ff; }\n        .lstf01-card select, .lstf01-card input { color: #111; }\n        .lstf01-actions {\n          display: grid;\n          grid-template-columns: 1fr;\n          gap: 8px;\n          margin-top: 10px;\n        }\n        .lstf01-actions .btn {\n          font-weight: 700;\n          border-radius: 999px;\n        }\n        .lstf01-meta {\n          font-family: Consolas, monospace;\n          font-size: 12px;\n          color: #c5f3ff;\n          white-space: pre-wrap;\n        }\n        .lstf01-console pre {\n          min-height: 230px;\n          max-height: 360px;\n          overflow-y: auto;\n          background: #05080c;\n          color: #dcfbff;\n          border: 1px solid rgba(104, 211, 230, 0.28);\n          border-radius: 10px;\n        }\n        .lstf01-table-card { margin-bottom: 12px; }\n        @media (max-width: 980px) {\n          .lstf01-grid { grid-template-columns: 1fr; }\n        }\n      "))
    ),
    div(
      class = "lstf01-wrap",
      div(
        class = "lstf01-title",
        div(
          h2("GOES LSTF · Escritorio 01"),
          div(class = "lstf01-subtitle", "Tiempo + archivos + descarga + pipeline Python. Sin mapas ni paneles visuales.")
        ),
        div(class = "lstf01-subtitle", textOutput(ns("clock_utc"), inline = TRUE))
      ),
      div(
        class = "lstf01-grid",
        div(
          class = "lstf01-card",
          h3("1. Selección"),
          selectInput(
            ns("selection_mode"),
            "Modo",
            choices = c(
              "Último disponible" = "latest",
              "Fecha UTC puntual" = "single",
              "Rango UTC" = "range"
            ),
            selected = "latest",
            selectize = FALSE
          ),
          selectInput(
            ns("position"),
            "Posición",
            choices = c("EAST", "WEST"),
            selected = "EAST",
            selectize = FALSE
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'latest'", ns("selection_mode")),
            numericInput(ns("latest_lookback_hours"), "Buscar último en las últimas N horas", value = 24, min = 1, max = 72, step = 1)
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'single'", ns("selection_mode")),
            dateInput(ns("single_date_utc"), "Fecha UTC", value = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC")))
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'range'", ns("selection_mode")),
            dateRangeInput(
              ns("date_range_utc"),
              "Rango UTC",
              start = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC")),
              end = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))
            )
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] != 'latest'", ns("selection_mode")),
            selectInput(ns("hour_utc"), "Hora UTC", choices = c("ALL", sprintf("%02d", 0:23)), selected = "ALL", selectize = FALSE),
            selectInput(
              ns("source_mode"),
              "Fuente al listar",
              choices = c(
                "Local + online" = "local_online",
                "Sólo local" = "local_only"
              ),
              selected = "local_online",
              selectize = FALSE
            )
          ),
          div(class = "lstf01-actions",
              actionButton(ns("list_files"), "2. Listar archivos", class = "btn-info"),
              actionButton(ns("process_selected"), "3. Procesar seleccionado", class = "btn-success"),
              actionButton(ns("process_all"), "Procesar todos los listados", class = "btn-warning"),
              actionButton(ns("clear_state"), "Limpiar estado", class = "btn-secondary")
          ),
          hr(),
          h4("Carpetas"),
          div(class = "lstf01-meta", textOutput(ns("folders")))
        ),
        div(
          div(
            class = "lstf01-card lstf01-table-card",
            h3("Archivos candidatos"),
            uiOutput(ns("candidate_summary")),
            DT::DTOutput(ns("candidate_table"))
          ),
          div(
            class = "lstf01-card lstf01-table-card",
            h3("Outputs procesados"),
            uiOutput(ns("processed_summary")),
            DT::DTOutput(ns("outputs_table"))
          ),
          div(
            class = "lstf01-card lstf01-console",
            h3("Consola"),
            verbatimTextOutput(ns("status_log"))
          )
        )
      )
    )
  )
}

# ============================================================
# 4) SERVER DEL MÓDULO
# ============================================================

mod_goes_lstf_desktop01_server <- function(id, str_folder_path_data_raw) {
  download_dir <- lstf01_normalize_download_dir(str_folder_path_data_raw)
  data_proc_dir <- lstf01_data_proc_from_data_raw(download_dir)

  moduleServer(id, function(input, output, session) {
    instance_key <- lstf01_make_instance_key(session$ns("lstf01"))
    data_proc_resource_path <- paste0(LSTF01_DATA_PROC_RESOURCE_BASE, "_", instance_key)

    lstf01_set_data_proc_resource_path(data_proc_dir, resource_path = data_proc_resource_path)

    candidates <- reactiveVal(data.frame())
    processed_info_by_key <- reactiveVal(list())
    last_processed <- reactiveVal(NULL)
    log_lines <- reactiveVal(c(
      paste0(lstf01_timestamp(), " - Módulo iniciado."),
      paste0(lstf01_timestamp(), " - Elegí tiempo, listá archivos y luego procesá.")
    ))

    add_log <- function(txt) {
      txt <- as.character(txt)
      log_lines(c(log_lines(), paste0(lstf01_timestamp(), " - ", txt)))
      try(session$flushReact(), silent = TRUE)
      message(txt)
    }

    status_fun <- function(txt) add_log(txt)

    selected_candidate <- reactive({
      df <- candidates()
      if (is.null(df) || nrow(df) == 0) return(NULL)

      sel <- input$candidate_table_rows_selected
      if (is.null(sel) || length(sel) == 0) sel <- 1L

      sel <- sel[[1]]
      if (is.na(sel) || sel < 1 || sel > nrow(df)) return(NULL)

      df[sel, , drop = FALSE]
    })

    output$clock_utc <- renderText({
      invalidateLater(1000, session)
      paste0("UTC: ", format(lubridate::with_tz(Sys.time(), "UTC"), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"))
    })

    output$folders <- renderText({
      paste(
        "data_raw:", download_dir,
        "data_proc:", data_proc_dir,
        sep = "\n"
      )
    })

    output$status_log <- renderText({
      paste(log_lines(), collapse = "\n")
    })

    output$candidate_summary <- renderUI({
      df <- candidates()
      if (is.null(df) || nrow(df) == 0) {
        return(div(class = "lstf01-subtitle", "Sin candidatos listados."))
      }

      n_local <- sum(isTRUE(df$is_local) | (!is.na(df$is_local) & df$is_local))
      n_online <- nrow(df) - n_local

      div(
        class = "lstf01-subtitle",
        paste0("Total: ", nrow(df), " | locales: ", n_local, " | sólo online: ", n_online, ". Seleccioná una fila para procesar.")
      )
    })

    output$candidate_table <- DT::renderDT({
      df <- candidates()
      if (is.null(df) || nrow(df) == 0) {
        df <- data.frame(mensaje = "Todavía no hay archivos listados.")
        return(DT::datatable(df, rownames = FALSE, options = list(dom = "t")))
      }

      show <- df[, intersect(c(
        "file", "is_local", "size_mb", "start_time_utc", "position", "satellite", "bucket", "key", "path"
      ), names(df)), drop = FALSE]

      DT::datatable(
        show,
        rownames = FALSE,
        selection = "single",
        filter = "top",
        options = list(pageLength = 8, scrollX = TRUE)
      )
    })

    output$processed_summary <- renderUI({
      infos <- processed_info_by_key()
      if (length(infos) == 0) return(div(class = "lstf01-subtitle", "Sin archivos procesados."))

      div(class = "lstf01-subtitle", paste0("Archivos procesados: ", length(infos)))
    })

    output$outputs_table <- DT::renderDT({
      infos <- processed_info_by_key()

      if (length(infos) == 0) {
        df <- data.frame(mensaje = "Todavía no hay outputs.")
        return(DT::datatable(df, rownames = FALSE, options = list(dom = "t")))
      }

      pieces <- lapply(infos, function(info) {
        df <- info$processed$outputs_df
        if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(NULL)
        df$source_nc <- basename(info$path)
        df
      })

      pieces <- pieces[!vapply(pieces, is.null, logical(1))]

      if (length(pieces) == 0) {
        df <- data.frame(mensaje = "El pipeline corrió, pero no se encontraron outputs en el manifest.")
        return(DT::datatable(df, rownames = FALSE, options = list(dom = "t")))
      }

      out <- do.call(rbind, pieces)
      cols <- intersect(c("source_nc", "fnp_id", "key", "file_name", "extension", "size_mb", "url", "path"), names(out))
      out <- out[, cols, drop = FALSE]

      DT::datatable(out, rownames = FALSE, filter = "top", options = list(pageLength = 10, scrollX = TRUE))
    })

    observeEvent(input$clear_state, {
      candidates(data.frame())
      processed_info_by_key(list())
      last_processed(NULL)
      log_lines(c(
        paste0(lstf01_timestamp(), " - Estado limpiado."),
        paste0(lstf01_timestamp(), " - Elegí tiempo, listá archivos y luego procesá.")
      ))
    })

    observeEvent(input$list_files, {
      processed_info_by_key(list())
      last_processed(NULL)

      withProgress(message = "Listando archivos LSTF", value = 0, {
        incProgress(0.1)

        tryCatch({
          mode_now <- input$selection_mode %||% "latest"
          mode_now <- mode_now[[1]]
          position_now <- input$position %||% "EAST"
          position_now <- position_now[[1]]

          add_log(paste("Modo:", mode_now, "| Posición:", position_now))

          if (identical(mode_now, "latest")) {
            df <- lstf01_find_latest_candidate_for_position(
              position = position_now,
              download_dir = download_dir,
              hours_back = input$latest_lookback_hours %||% LSTF01_LATEST_LOOKBACK_HOURS,
              status_fun = status_fun
            )
          } else {
            df <- lstf01_list_candidates_online_local(
              download_dir = download_dir,
              position = position_now,
              date_mode = mode_now,
              single_date_utc = input$single_date_utc,
              date_range_utc = input$date_range_utc,
              hour_utc = input$hour_utc %||% "ALL",
              include_online = identical(input$source_mode %||% "local_online", "local_online"),
              status_fun = status_fun
            )
          }

          if (is.null(df) || nrow(df) == 0) {
            add_log("No se encontraron candidatos.")
            candidates(data.frame())
          } else {
            candidates(df)
            add_log(paste("Listado terminado. Candidatos:", nrow(df)))
          }

          incProgress(1)
        }, error = function(e) {
          add_log(paste("ERROR listando archivos:", e$message))
          showNotification(paste("Error listando archivos:", e$message), type = "error", duration = 10)
        })
      })
    })

    process_candidate_row <- function(row, idx_label = "seleccionado") {
      if (is.null(row) || !is.data.frame(row) || nrow(row) != 1) {
        stop("No hay un candidato válido para procesar.")
      }

      add_log(paste("Procesando candidato", idx_label, ":", row$file[[1]]))

      nc_path <- lstf01_download_candidate(
        candidate_row = row,
        download_dir = download_dir,
        status_fun = status_fun
      )

      # Actualizar tabla de candidatos si se descargó recién.
      df <- candidates()
      if (!is.null(df) && nrow(df) > 0 && "file" %in% names(df)) {
        hit <- which(df$file == basename(nc_path))
        if (length(hit) > 0) {
          df$path[hit] <- nc_path
          df$is_local[hit] <- TRUE
          df$size_mb[hit] <- round(file.info(nc_path)$size / 1024^2, 3)
          candidates(df)
        }
      }

      info <- lstf01_process_existing_nc(
        nc_file = nc_path,
        source_label = row$file[[1]],
        status_fun = status_fun,
        data_proc_resource_path = data_proc_resource_path
      )

      key <- lstf01_make_instance_key(info$key, fallback = basename(nc_path))
      infos <- processed_info_by_key()
      infos[[key]] <- info
      processed_info_by_key(infos)
      last_processed(info)

      add_log(paste("OK procesado:", basename(nc_path)))
      info
    }

    observeEvent(input$process_selected, {
      row <- selected_candidate()

      if (is.null(row)) {
        showNotification("Primero listá archivos y seleccioná una fila.", type = "warning")
        return()
      }

      withProgress(message = "Descargando/procesando LSTF", value = 0, {
        incProgress(0.15)
        tryCatch({
          process_candidate_row(row, idx_label = "seleccionado")
          incProgress(1)
          showNotification("Procesamiento terminado.", type = "message")
        }, error = function(e) {
          add_log(paste("ERROR procesando:", e$message))
          showNotification(paste("Error procesando:", e$message), type = "error", duration = 10)
        })
      })
    })

    observeEvent(input$process_all, {
      df <- candidates()

      if (is.null(df) || nrow(df) == 0) {
        showNotification("Primero listá archivos.", type = "warning")
        return()
      }

      withProgress(message = "Procesando todos los candidatos", value = 0, {
        total <- nrow(df)
        ok <- 0L
        fail <- 0L

        for (i in seq_len(total)) {
          incProgress(1 / total, detail = paste("Archivo", i, "de", total))
          tryCatch({
            process_candidate_row(df[i, , drop = FALSE], idx_label = paste0(i, "/", total))
            ok <- ok + 1L
          }, error = function(e) {
            fail <- fail + 1L
            add_log(paste("ERROR candidato", i, ":", e$message))
          })
        }

        add_log(paste("Procesamiento masivo terminado. OK:", ok, "| fallidos:", fail))
        showNotification(paste("Procesamiento terminado. OK:", ok, "| fallidos:", fail), type = ifelse(fail > 0, "warning", "message"), duration = 8)
      })
    })

    return(list(
      candidates = reactive(candidates()),
      processed_info_by_key = reactive(processed_info_by_key()),
      last_processed = reactive(last_processed()),
      status_log = reactive(paste(log_lines(), collapse = "\n")),
      download_dir = download_dir,
      data_proc_dir = data_proc_dir
    ))
  })
}


# ============================================================
# APP STANDALONE DE PRUEBA
# ============================================================
# Para usar otra carpeta:
# Sys.setenv(LSTF_DATA_RAW = "C:/ruta/a/data_raw")

.data_raw_dir <- Sys.getenv("LSTF_DATA_RAW", unset = file.path(tempdir(), "data_raw"))
dir.create(.data_raw_dir, recursive = TRUE, showWarnings = FALSE)

ui <- shiny::fluidPage(
  mod_goes_lstf_desktop01_ui("lstf01")
)

server <- function(input, output, session) {
  mod_goes_lstf_desktop01_server(
    id = "lstf01",
    str_folder_path_data_raw = .data_raw_dir
  )
}

shiny::shinyApp(ui, server)
