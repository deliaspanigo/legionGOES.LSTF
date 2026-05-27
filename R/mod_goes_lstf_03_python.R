# ============================================================
# app_lstf_shiny_python_portable.R
#
# Shiny para ABI-L2-LSTF:
# - Selecciona un archivo .nc LSTF.
# - Pregunta a Python cuáles son los nombres esperados con gen_dict_output_file_name().
# - Busca esos outputs dentro de data_proc.
# - Si todos existen y overwrite = FALSE, no procesa.
# - Si falta al menos uno, ejecuta el runner Python con Python portable.
# - Vuelve a buscar los outputs y muestra los PNG disponibles.
#
# Requisitos R:
# install.packages(c("shiny", "processx", "jsonlite"))
#
# Ejecutar:
# shiny::runApp("app_lstf_shiny_python_portable.R")
# ============================================================

library(shiny)
library(processx)
library(jsonlite)

# ============================================================
# Defaults portables
# ============================================================

normalize_path2 <- function(x) {
  normalizePath(x, winslash = "/", mustWork = FALSE)
}

guess_paths <- function() {

  r_home <- normalize_path2(R.home())
  app_folder <- dirname(r_home)

  # Si R.home() = .../f01_installer_legion/App/R-Portable
  # app_folder = .../f01_installer_legion/App
  # base_dir   = .../f01_installer_legion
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

  candidates_data_proc <- c(
    file.path(base_dir, "data_proc"),
    file.path(python_code, "data_proc"),
    file.path(base_dir, "python_code", "data_proc")
  )

  data_proc <- candidates_data_proc[file.exists(candidates_data_proc)][1]

  if (is.na(data_proc)) {
    data_proc <- file.path(base_dir, "data_proc")
  }

  list(
    base_dir = normalize_path2(base_dir),
    python_exe = normalize_path2(python_exe),
    python_code = normalize_path2(python_code),
    data_proc = normalize_path2(data_proc)
  )
}

DEFAULTS <- guess_paths()

# ============================================================
# Python bridge script
# ============================================================

write_lstf_bridge <- function() {

  bridge_code <- '
import argparse
import importlib
import json
import os
import sys
import traceback
from pathlib import Path


JSON_START = "__LEGION_LSTF_JSON_START__"
JSON_END = "__LEGION_LSTF_JSON_END__"


PROC_MODULE = "legion_goes.pycode_actions.pack01.a03_processing.sp001_single.f01_code.ABI_L2_LSTF.proc_ABI_L2_LSTF_fnp01"

RUNNER_MODULE_CANDIDATES = [
    "legion_goes.pycode_actions.pack01.a03_processing.sp001_single.f02_runners.ABI_L2_LSTF.runner_ABI_L2_LSTF_fnp01",
    "legion_goes.pycode_actions.pack01.a03_processing.sp001_single.f02_runners.ABI_L2_LSTF.runner_ABI_L2_LSTF",
]


def emit(payload):
    print(JSON_START)
    print(json.dumps(payload, ensure_ascii=False, indent=2))
    print(JSON_END)


def str_to_bool(x):
    return str(x).strip().lower() in ("1", "true", "yes", "y", "si", "sí")


def import_first_module(candidates):
    errors = []
    for module_name in candidates:
        try:
            return importlib.import_module(module_name), module_name
        except Exception as exc:
            errors.append(f"{module_name}: {repr(exc)}")
    raise ImportError("Could not import any runner module:\\n" + "\\n".join(errors))


def find_output_file(root_dir, file_name):
    root = Path(root_dir)

    if not root.exists():
        return None

    matches = [p for p in root.rglob(file_name) if p.is_file()]

    if not matches:
        return None

    # Preferimos archivos no vacíos y más nuevos.
    matches_non_empty = [p for p in matches if p.stat().st_size > 0]

    if matches_non_empty:
        matches = matches_non_empty

    matches = sorted(matches, key=lambda p: p.stat().st_mtime, reverse=True)

    return matches[0]


def build_outputs_status(expected_names, data_proc_dir):
    rows = {}

    for key, file_name in expected_names.items():
        p = find_output_file(data_proc_dir, file_name)

        if p is None:
            rows[key] = {
                "file_name": file_name,
                "path": None,
                "exists": False,
                "size_bytes": None,
                "mtime": None
            }
        else:
            st = p.stat()
            rows[key] = {
                "file_name": file_name,
                "path": str(p),
                "exists": True,
                "size_bytes": st.st_size,
                "mtime": st.st_mtime
            }

    return rows


def is_complete(outputs_status):
    if not outputs_status:
        return False
    return all(v.get("exists", False) and (v.get("size_bytes") or 0) > 0 for v in outputs_status.values())


def main():
    parser = argparse.ArgumentParser()

    parser.add_argument("--nc-path", required=True)
    parser.add_argument("--python-code", required=True)
    parser.add_argument("--data-proc-dir", required=True)
    parser.add_argument("--work-dir", required=True)
    parser.add_argument("--overwrite", default="false")
    parser.add_argument("--run-processing", default="true")

    args = parser.parse_args()

    nc_path = Path(args.nc_path)
    python_code = Path(args.python_code)
    data_proc_dir = Path(args.data_proc_dir)
    work_dir = Path(args.work_dir)

    overwrite = str_to_bool(args.overwrite)
    run_processing = str_to_bool(args.run_processing)

    if not nc_path.exists():
        raise FileNotFoundError(f"NC file not found: {nc_path}")

    if not python_code.exists():
        raise FileNotFoundError(f"python_code folder not found: {python_code}")

    if not data_proc_dir.exists():
        data_proc_dir.mkdir(parents=True, exist_ok=True)

    if not work_dir.exists():
        work_dir.mkdir(parents=True, exist_ok=True)

    # Importante para imports tipo from legion_goes...
    sys.path.insert(0, str(python_code))

    # Importante: el usuario pidió ejecutar Python con cd en data_proc.
    # De todos modos, esto es configurable desde Shiny.
    os.chdir(str(work_dir))

    proc_mod = importlib.import_module(PROC_MODULE)
    expected_names = proc_mod.gen_dict_output_file_name(nc_path=str(nc_path))

    before = build_outputs_status(expected_names, data_proc_dir)
    complete_before = is_complete(before)

    should_process = overwrite or (not complete_before)

    runner_module_name = None
    runner_return = None
    processing_exception = None

    if run_processing and should_process:
        try:
            runner_mod, runner_module_name = import_first_module(RUNNER_MODULE_CANDIDATES)

            run_fun = getattr(runner_mod, "run_runner_ABI_L2_LSTF_fnp01")

            runner_return = run_fun(
                nc_path=str(nc_path),
                overwrite=overwrite
            )

        except Exception:
            processing_exception = traceback.format_exc()

    after = build_outputs_status(expected_names, data_proc_dir)
    complete_after = is_complete(after)

    if complete_before and not overwrite:
        status = "skipped_existing_outputs"
    elif processing_exception is not None:
        status = "processing_error"
    elif complete_after:
        if should_process and run_processing:
            status = "processed_complete"
        else:
            status = "complete_without_processing"
    else:
        if should_process and run_processing:
            status = "processed_but_incomplete"
        else:
            status = "incomplete_without_processing"

    payload = {
        "status": status,
        "nc_path": str(nc_path),
        "python_executable": sys.executable,
        "python_version": sys.version.replace("\\n", " "),
        "cwd": str(Path.cwd()),
        "python_code": str(python_code),
        "data_proc_dir": str(data_proc_dir),
        "work_dir": str(work_dir),
        "overwrite": overwrite,
        "run_processing": run_processing,
        "expected_names": expected_names,
        "complete_before": complete_before,
        "complete_after": complete_after,
        "should_process": should_process,
        "runner_module": runner_module_name,
        "runner_return": str(runner_return),
        "processing_exception": processing_exception,
        "outputs_before": before,
        "outputs_after": after
    }

    emit(payload)

    if status in ("processing_error", "processed_but_incomplete", "incomplete_without_processing"):
        sys.exit(2)

    sys.exit(0)


if __name__ == "__main__":
    try:
        main()
    except Exception:
        emit({
            "status": "bridge_error",
            "exception": traceback.format_exc(),
            "python_executable": sys.executable,
            "python_version": sys.version.replace("\\n", " "),
            "cwd": str(Path.cwd())
        })
        sys.exit(1)
'

bridge_file <- tempfile(pattern = "legion_lstf_bridge_", fileext = ".py")
writeLines(bridge_code, bridge_file, useBytes = TRUE)
normalize_path2(bridge_file)
}

# ============================================================
# Helpers
# ============================================================

extract_bridge_json <- function(stdout) {

  start <- "__LEGION_LSTF_JSON_START__"
  end <- "__LEGION_LSTF_JSON_END__"

  txt <- paste(stdout, collapse = "\n")

  pattern <- paste0(start, "\\s*(.*?)\\s*", end)
  m <- regexec(pattern, txt, perl = TRUE)
  hit <- regmatches(txt, m)[[1]]

  if (length(hit) < 2) {
    stop("No se encontró el bloque JSON del bridge Python en stdout.")
  }

  jsonlite::fromJSON(hit[[2]], simplifyVector = FALSE)
}

outputs_to_df <- function(outputs_list) {

  if (is.null(outputs_list) || length(outputs_list) == 0) {
    return(data.frame())
  }

  rows <- lapply(names(outputs_list), function(k) {
    x <- outputs_list[[k]]

    data.frame(
      key = k,
      file_name = ifelse(is.null(x$file_name), NA_character_, x$file_name),
      path = ifelse(is.null(x$path), NA_character_, normalize_path2(x$path)),
      exists = isTRUE(x$exists),
      size_bytes = ifelse(is.null(x$size_bytes), NA_real_, as.numeric(x$size_bytes)),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, rows)
}

list_lstf_nc_files <- function(data_proc_dir) {

  if (!dir.exists(data_proc_dir)) {
    return(character())
  }

  files <- list.files(
    data_proc_dir,
    pattern = "\\.nc$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  files <- files[grepl("LSTF", basename(files), ignore.case = TRUE)]

  normalize_path2(files)
}

run_lstf_bridge <- function(python_exe,
                            python_code,
                            data_proc_dir,
                            work_dir,
                            nc_path,
                            overwrite = FALSE,
                            run_processing = TRUE) {

  if (!file.exists(python_exe)) {
    stop("No existe python.exe: ", python_exe)
  }

  if (!dir.exists(python_code)) {
    stop("No existe python_code: ", python_code)
  }

  if (!file.exists(nc_path)) {
    stop("No existe el archivo NC: ", nc_path)
  }

  bridge_file <- write_lstf_bridge()

  env <- c(
    PYTHONPATH = python_code,
    PATH = paste(
      dirname(python_exe),
      file.path(dirname(python_exe), "Scripts"),
      Sys.getenv("PATH"),
      sep = .Platform$path.sep
    )
  )

  res <- processx::run(
    command = python_exe,
    args = c(
      bridge_file,
      "--nc-path", nc_path,
      "--python-code", python_code,
      "--data-proc-dir", data_proc_dir,
      "--work-dir", work_dir,
      "--overwrite", ifelse(overwrite, "true", "false"),
      "--run-processing", ifelse(run_processing, "true", "false")
    ),
    wd = work_dir,
    env = env,
    error_on_status = FALSE,
    echo_cmd = FALSE,
    echo = FALSE
  )

  parsed <- NULL
  parse_error <- NULL

  parsed <- tryCatch(
    extract_bridge_json(res$stdout),
    error = function(e) {
      parse_error <<- conditionMessage(e)
      NULL
    }
  )

  list(
    process = res,
    parsed = parsed,
    parse_error = parse_error
  )
}

# ============================================================
# UI
# ============================================================

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        background: #f8fafc;
      }
      .well {
        background: #ffffff;
        border: 1px solid #e2e8f0;
        border-radius: 12px;
      }
      .note-box {
        background: #f1f5f9;
        border: 1px solid #cbd5e1;
        border-radius: 10px;
        padding: 10px;
        color: #334155;
        font-size: 13px;
        margin-bottom: 10px;
      }
      .status-ok {
        color: #15803d;
        font-weight: bold;
      }
      .status-bad {
        color: #b91c1c;
        font-weight: bold;
      }
      .img-box {
        background: #111827;
        border-radius: 12px;
        padding: 10px;
        text-align: center;
      }
      .img-box img {
        max-width: 100%;
        max-height: 760px;
      }
    "))
  ),

  titlePanel("LegionGOES - Procesamiento ABI-L2-LSTF con Python portable"),

  sidebarLayout(
    sidebarPanel(
      h4("Rutas"),

      textInput(
        "python_exe",
        "Python portable",
        value = DEFAULTS$python_exe
      ),

      textInput(
        "python_code",
        "Carpeta python_code",
        value = DEFAULTS$python_code
      ),

      textInput(
        "data_proc_dir",
        "Carpeta data_proc donde buscar outputs",
        value = DEFAULTS$data_proc
      ),

      textInput(
        "work_dir",
        "Working directory del proceso Python",
        value = DEFAULTS$data_proc
      ),

      div(
        class = "note-box",
        "Por defecto el proceso Python arranca con cwd = data_proc, como pediste.
        Si tu runner genera una carpeta data_proc duplicada, cambiá work_dir a la carpeta raíz del instalador o a python_code."
      ),

      hr(),

      h4("Archivo NC LSTF"),

      actionButton("scan_nc", "Buscar .nc LSTF en data_proc"),

      br(), br(),

      selectInput(
        "nc_select",
        "Archivos encontrados",
        choices = character(0)
      ),

      textInput(
        "nc_path",
        "O pegar path del .nc",
        value = ""
      ),

      hr(),

      checkboxInput(
        "overwrite",
        "Forzar overwrite aunque existan todos los outputs",
        value = FALSE
      ),

      checkboxInput(
        "run_processing",
        "Ejecutar procesamiento si faltan outputs",
        value = TRUE
      ),

      actionButton(
        "run",
        "Verificar / Procesar / Mostrar",
        class = "btn-primary"
      ),

      br(), br(),

      downloadButton(
        "download_selected",
        "Descargar output seleccionado"
      )
    ),

    mainPanel(
      tabsetPanel(
        tabPanel(
          "Imagen",
          br(),
          uiOutput("status_ui"),
          selectInput(
            "output_image_key",
            "PNG para mostrar",
            choices = character(0)
          ),
          div(
            class = "img-box",
            imageOutput("selected_image", height = "auto")
          )
        ),

        tabPanel(
          "Outputs",
          br(),
          tableOutput("outputs_table")
        ),

        tabPanel(
          "Log Python",
          br(),
          h4("STDOUT"),
          verbatimTextOutput("stdout"),
          h4("STDERR"),
          verbatimTextOutput("stderr")
        ),

        tabPanel(
          "Diagnóstico",
          br(),
          verbatimTextOutput("diagnostic")
        )
      )
    )
  )
)

# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {

  observeEvent(input$scan_nc, {

    files <- list_lstf_nc_files(input$data_proc_dir)

    if (length(files) == 0) {
      showNotification("No encontré archivos .nc con LSTF dentro de data_proc.", type = "warning")
    } else {
      showNotification(paste("Encontré", length(files), "archivo(s) LSTF."), type = "message")
    }

    choices <- stats::setNames(files, basename(files))

    updateSelectInput(
      session,
      "nc_select",
      choices = choices,
      selected = if (length(files) > 0) files[[1]] else character(0)
    )

    if (length(files) > 0) {
      updateTextInput(session, "nc_path", value = files[[1]])
    }
  })

  observeEvent(input$nc_select, {
    if (nzchar(input$nc_select)) {
      updateTextInput(session, "nc_path", value = input$nc_select)
    }
  }, ignoreInit = TRUE)

  run_result <- eventReactive(input$run, {

    validate(
      need(nzchar(input$python_exe), "Falta python.exe"),
      need(nzchar(input$python_code), "Falta python_code"),
      need(nzchar(input$data_proc_dir), "Falta data_proc"),
      need(nzchar(input$work_dir), "Falta work_dir"),
      need(nzchar(input$nc_path), "Falta archivo NC")
    )

    withProgress(message = "Verificando/procesando LSTF con Python portable...", value = 0, {

      incProgress(0.2, detail = "Llamando bridge Python")

      res <- run_lstf_bridge(
        python_exe = normalize_path2(input$python_exe),
        python_code = normalize_path2(input$python_code),
        data_proc_dir = normalize_path2(input$data_proc_dir),
        work_dir = normalize_path2(input$work_dir),
        nc_path = normalize_path2(input$nc_path),
        overwrite = isTRUE(input$overwrite),
        run_processing = isTRUE(input$run_processing)
      )

      incProgress(0.8, detail = "Finalizado")

      res
    })
  })

  outputs_df <- reactive({
    req(run_result())

    parsed <- run_result()$parsed

    if (is.null(parsed)) {
      return(data.frame())
    }

    outputs_to_df(parsed$outputs_after)
  })

  observeEvent(outputs_df(), {

    df <- outputs_df()

    png_df <- df[
      df$exists &
        !is.na(df$path) &
        grepl("\\.png$", df$path, ignore.case = TRUE),
      ,
      drop = FALSE
    ]

    choices <- png_df$path
    names(choices) <- paste0(png_df$key, " | ", basename(png_df$path))

    selected <- character(0)

    preferred <- c(
      "wgs84_color_png",
      "wgs84_grey_png",
      "goes_native_color_png",
      "goes_native_grey_png"
    )

    for (p in preferred) {
      idx <- which(png_df$key == p)
      if (length(idx) > 0) {
        selected <- png_df$path[idx[[1]]]
        break
      }
    }

    if (length(selected) == 0 && length(choices) > 0) {
      selected <- choices[[1]]
    }

    updateSelectInput(
      session,
      "output_image_key",
      choices = choices,
      selected = selected
    )
  })

  output$status_ui <- renderUI({
    req(run_result())

    parsed <- run_result()$parsed
    proc <- run_result()$process

    if (is.null(parsed)) {
      return(tags$div(
        class = "status-bad",
        paste("No pude parsear JSON del bridge:", run_result()$parse_error)
      ))
    }

    ok_status <- parsed$status %in% c(
      "skipped_existing_outputs",
      "processed_complete",
      "complete_without_processing"
    )

    cls <- if (ok_status && proc$status == 0) "status-ok" else "status-bad"

    msg <- paste0(
      "Estado: ", parsed$status,
      " | Complete before: ", parsed$complete_before,
      " | Complete after: ", parsed$complete_after,
      " | Python: ", parsed$python_executable
    )

    tags$div(class = cls, msg)
  })

  output$selected_image <- renderImage({
    req(input$output_image_key)

    img_path <- input$output_image_key

    validate(
      need(file.exists(img_path), paste("No existe imagen:", img_path))
    )

    list(
      src = img_path,
      contentType = "image/png",
      alt = basename(img_path)
    )
  }, deleteFile = FALSE)

  output$outputs_table <- renderTable({
    outputs_df()
  })

  output$stdout <- renderText({
    req(run_result())
    paste(run_result()$process$stdout, collapse = "\n")
  })

  output$stderr <- renderText({
    req(run_result())
    paste(run_result()$process$stderr, collapse = "\n")
  })

  output$diagnostic <- renderText({
    req(run_result())

    parsed <- run_result()$parsed

    if (is.null(parsed)) {
      return(paste(
        "Process status:", run_result()$process$status,
        "\nParse error:", run_result()$parse_error
      ))
    }

    jsonlite::toJSON(parsed, auto_unbox = TRUE, pretty = TRUE)
  })

  output$download_selected <- downloadHandler(
    filename = function() {
      req(input$output_image_key)
      basename(input$output_image_key)
    },
    content = function(file) {
      req(input$output_image_key)
      file.copy(input$output_image_key, file, overwrite = TRUE)
    }
  )
}

shinyApp(ui, server)
