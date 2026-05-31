`%||%` <- function(x, y) {
  if (base::is.null(x) || base::length(x) == 0) y else x
}

# ==============================================================================
# MODULE: RUN LSTF PYTHON
# File: R/mod_run_python.R
# ==============================================================================

#' UI for running the LSTF Python pipeline
#'
#' @param id Shiny module ID.
#'
#' @return Shiny UI.
#'
#' @export
# ==============================================================================
# UI
# ==============================================================================

#' UI for running the LSTF Python pipeline
#'
#' @param id Shiny module ID.
#'
#' @return Shiny UI.
#'
#' @export
# ==============================================================================
# UI
# ==============================================================================

#' UI for running the LSTF Python pipeline
#'
#' @param id Shiny module ID.
#'
#' @return Shiny UI.
#'
#' @export
mod_goes_03_run_python_ui <- function(id) {

  ns <- shiny::NS(id)

  shiny::tagList(

    shiny::tags$style(
      shiny::HTML(
        sprintf(
          "
          #%s {
            background: #071018 !important;
            color: #b8f7c1 !important;
          }

          #%s pre {
            background: transparent !important;
            color: #b8f7c1 !important;
            border: none !important;
            box-shadow: none !important;
            margin: 0 !important;
            padding: 0 !important;
            white-space: pre-wrap !important;
            font-family: Consolas, monospace !important;
            font-size: 12px !important;
            line-height: 1.15 !important;
          }

          #%s .dataTables_wrapper,
          #%s .dataTables_wrapper {
            width: 100%% !important;
            overflow-x: auto !important;
            font-size: 12px !important;
          }

          #%s .form-check {
            margin-bottom: 0 !important;
          }

          #%s .card-body {
            padding: 0 !important;
          }
          ",
          ns("python_console"),
          ns("python_console"),
          ns("files_table"),
          ns("results_table"),
          ns("overwrite"),
          ns("run_python_card")
        )
      )
    ),

    shiny::tags$script(
      shiny::HTML(
        sprintf(
          "
          (function() {

            var followLog = true;
            var lastScrollHeight = 0;
            var consoleId = '%s';

            function getConsole() {
              return document.getElementById(consoleId);
            }

            function isNearBottom(el) {
              var distanceFromBottom = el.scrollHeight - el.scrollTop - el.clientHeight;
              return distanceFromBottom < 40;
            }

            function scrollToBottomIfFollowing() {
              var el = getConsole();

              if (!el) {
                return;
              }

              if (followLog) {
                el.scrollTop = el.scrollHeight;
              }

              lastScrollHeight = el.scrollHeight;
            }

            document.addEventListener('DOMContentLoaded', function() {

              var el = getConsole();

              if (!el) {
                return;
              }

              el.addEventListener('scroll', function() {
                followLog = isNearBottom(el);
              });
            });

            setInterval(function() {

              var el = getConsole();

              if (!el) {
                return;
              }

              if (el.scrollHeight !== lastScrollHeight) {
                scrollToBottomIfFollowing();
              }

            }, 500);

          })();
          ",
          ns("python_console")
        )
      )
    ),

    bslib::card(
      id = ns("run_python_card"),
      class = "h-100",
      style = "height: 100%; overflow: hidden;",

      bslib::card_header(
        shiny::div(
          class = "d-flex justify-content-between align-items-center",
          shiny::strong("Run Python pipeline"),
          shiny::span(
            class = "text-muted",
            style = "font-size: 12px;",
            "Process downloaded LSTF NetCDF files"
          )
        )
      ),

      shiny::div(
        class = "container-fluid h-100",
        style = "height: calc(100vh - 150px); overflow: hidden; padding: 8px;",

        shiny::div(
          class = "row g-2 h-100",
          style = "overflow: hidden;",

          # --------------------------------------------------------------------
          # LEFT COLUMN: Actions and status
          # --------------------------------------------------------------------
          shiny::div(
            class = "col-3 h-100",
            style = "overflow: hidden;",

            shiny::div(
              class = "border rounded bg-light h-100 p-2 d-flex flex-column",
              style = "overflow: hidden;",

              shiny::h5(
                "Actions",
                style = "margin-top: 0; margin-bottom: 8px;"
              ),

              shiny::checkboxInput(
                inputId = ns("overwrite"),
                label = "Overwrite existing outputs",
                value = FALSE
              ),

              shiny::actionButton(
                inputId = ns("refresh"),
                label = "Refresh file list",
                class = "btn btn-info w-100 btn-sm"
              ),

              shiny::div(style = "height: 6px;"),

              shiny::actionButton(
                inputId = ns("run_all"),
                label = "Run all listed files",
                class = "btn btn-success w-100 btn-sm"
              ),

              shiny::div(style = "height: 6px;"),

              shiny::actionButton(
                inputId = ns("stop"),
                label = "Stop",
                class = "btn btn-danger w-100 btn-sm"
              ),

              shiny::hr(style = "margin: 10px 0;"),

              shiny::h6(
                "Current status",
                style = "margin-bottom: 6px;"
              ),

              shiny::div(
                class = "border rounded p-2 bg-white",
                style = paste(
                  "font-size: 12px;",
                  "line-height: 1.2;",
                  "min-height: 70px;",
                  "max-height: 120px;",
                  "overflow-y: auto;"
                ),
                shiny::textOutput(ns("run_status"))
              ),

              shiny::hr(style = "margin: 10px 0;"),

              shiny::div(
                class = "text-muted",
                style = "font-size: 11px; line-height: 1.2;",
                shiny::strong("Workflow"),
                shiny::br(),
                "1. Build/download files in Download.",
                shiny::br(),
                "2. Refresh this list.",
                shiny::br(),
                "3. Run Python for all listed files."
              ),

              shiny::div(class = "flex-grow-1")
            )
          ),

          # --------------------------------------------------------------------
          # RIGHT COLUMN: tabs
          # --------------------------------------------------------------------
          shiny::div(
            class = "col-9 h-100",
            style = "overflow: hidden;",

            bslib::navset_tab(
              id = ns("run_tabs"),

              # --------------------------------------------------------------
              # First tab: Console
              # --------------------------------------------------------------
              bslib::nav_panel(
                title = "Console",

                shiny::div(
                  class = "d-flex flex-column",
                  style = "height: calc(100vh - 205px); overflow: hidden; padding-top: 6px;",

                  shiny::div(
                    class = "d-flex justify-content-between align-items-center",
                    style = "height: 24px;",
                    shiny::h5(
                      "Console",
                      style = "margin: 0;"
                    ),
                    shiny::span(
                      class = "text-muted",
                      style = "font-size: 11px;",
                      "Auto-scrolls while near the bottom"
                    )
                  ),

                  shiny::div(style = "height: 6px;"),

                  shiny::div(
                    id = ns("python_console"),
                    class = "flex-grow-1",
                    style = paste(
                      "background: #071018;",
                      "color: #b8f7c1;",
                      "font-family: Consolas, monospace;",
                      "white-space: pre-wrap;",
                      "overflow-y: auto;",
                      "border-radius: 4px;",
                      "padding: 10px;",
                      "border: 1px solid #ddd;",
                      "min-height: 0;"
                    ),
                    shiny::verbatimTextOutput(ns("console"))
                  )
                )
              ),

              # --------------------------------------------------------------
              # Second tab: Files
              # --------------------------------------------------------------
              bslib::nav_panel(
                title = "Files to process",

                shiny::div(
                  style = "height: calc(100vh - 205px); overflow: hidden; padding-top: 6px;",
                  DT::DTOutput(ns("files_table"), width = "100%")
                )
              ),

              # --------------------------------------------------------------
              # Third tab: Results
              # --------------------------------------------------------------
              bslib::nav_panel(
                title = "Results",

                shiny::div(
                  style = "height: calc(100vh - 205px); overflow: hidden; padding-top: 6px;",
                  DT::DTOutput(ns("results_table"), width = "100%")
                )
              )
            )
          )
        )
      )
    )
  )
}


#' Server for running the LSTF Python pipeline
#'
#' @param id Shiny module ID.
#' @param files_r Reactive returning LSTF NetCDF paths.
#' @param data_proc_dir data_proc directory.
#' @param python_exe Python executable path.
#' @param python_code Python code root directory. This must contain `legion_goes`.
#' @param auto_refresh_ms Silent file-list refresh interval. Use NULL to disable.
#'
#' @return A list of reactives.
#'
#' @export
mod_goes_03_run_python_server <- function(
    id,
    files_r,
    data_proc_dir,
    python_exe,
    python_code,
    auto_refresh_ms = 5000
) {

  shiny::moduleServer(id, function(input, output, session) {

    files_cache <- shiny::reactiveVal(base::data.frame())
    results_cache <- shiny::reactiveVal(base::data.frame())
    log_text <- shiny::reactiveVal("Waiting.")

    queue <- shiny::reactiveVal(base::character())
    active_process <- shiny::reactiveVal(NULL)
    active_file <- shiny::reactiveVal(NULL)
    active_json <- shiny::reactiveVal(NULL)
    running <- shiny::reactiveVal(FALSE)

    add_log <- function(...) {
      txt <- base::paste(...)
      old <- shiny::isolate(log_text())

      if (base::identical(old, "Waiting.")) {
        old <- ""
      }

      stamp <- base::format(base::Sys.time(), "%H:%M:%S")
      line <- base::paste0(stamp, " - ", txt)

      log_text(base::paste(base::c(old, line), collapse = "\n"))
      base::message(txt)
    }

    get_lstf_files <- function() {

      files <- files_r()

      files <- base::as.character(files)
      files <- files[base::nzchar(files)]
      files <- files[base::file.exists(files)]

      files <- files[
        base::grepl(
          pattern = "ABI-L2-LSTF.*\\.nc$",
          x = base::basename(files),
          ignore.case = TRUE
        )
      ]

      if (base::length(files) == 0) {
        return(base::character())
      }

      files <- base::unique(
        base::normalizePath(
          files,
          winslash = "/",
          mustWork = TRUE
        )
      )

      info <- base::file.info(files)
      files <- files[base::order(info$mtime, decreasing = TRUE)]

      files
    }

    make_files_table <- function(files) {

      if (base::length(files) == 0) {
        return(
          base::data.frame(
            file = base::character(),
            path = base::character(),
            size_mb = base::numeric(),
            modified = base::as.POSIXct(base::character()),
            stringsAsFactors = FALSE
          )
        )
      }

      info <- base::file.info(files)

      out <- base::data.frame(
        file = base::basename(files),
        path = files,
        size_mb = base::round(info$size / 1024^2, 3),
        modified = info$mtime,
        stringsAsFactors = FALSE
      )

      base::rownames(out) <- NULL
      out
    }

    refresh_files <- function(log_it = FALSE) {

      files <- get_lstf_files()
      df <- make_files_table(files)

      files_cache(df)

      if (base::isTRUE(log_it)) {
        add_log("LSTF files found:", base::nrow(df))
      }

      invisible(df)
    }

    count_manifest_outputs <- function(manifest) {

      if (base::is.null(manifest$outputs)) {
        return(0L)
      }

      base::sum(
        base::vapply(
          manifest$outputs,
          base::length,
          integer(1)
        )
      )
    }

    add_result_row <- function(file, manifest = NULL, process_status = NA_integer_) {

      if (base::is.null(manifest)) {
        row <- base::data.frame(
          file = base::basename(file),
          success = FALSE,
          status = "no_manifest",
          process_status = process_status,
          outputs = 0L,
          error = "No manifest was created.",
          path = file,
          stringsAsFactors = FALSE
        )
      } else {
        row <- base::data.frame(
          file = base::basename(file),
          success = base::isTRUE(manifest$success),
          status = manifest$status %||% NA_character_,
          process_status = process_status,
          outputs = count_manifest_outputs(manifest),
          error = manifest$error %||% NA_character_,
          path = file,
          stringsAsFactors = FALSE
        )
      }

      old <- shiny::isolate(results_cache())

      if (base::nrow(old) == 0) {
        results_cache(row)
      } else {
        results_cache(base::rbind(old, row))
      }
    }

    validate_runtime <- function() {

      python_script_dir <- base::file.path(python_code, "zzz_R_run")
      python_script <- base::file.path(python_script_dir, "run_lstf_pipeline.py")

      if (!base::file.exists(python_exe)) {
        add_log("ERROR: Python executable does not exist:", python_exe)
        return(FALSE)
      }

      if (!base::dir.exists(python_code)) {
        add_log("ERROR: Python code root does not exist:", python_code)
        return(FALSE)
      }

      if (!base::dir.exists(base::file.path(python_code, "legion_goes"))) {
        add_log("ERROR: Missing legion_goes folder inside:", python_code)
        return(FALSE)
      }

      if (!base::file.exists(python_script)) {
        add_log("ERROR: Missing Python script:", python_script)
        return(FALSE)
      }

      TRUE
    }

    start_next_file <- function() {

      q <- shiny::isolate(queue())

      if (base::length(q) == 0) {
        active_process(NULL)
        active_file(NULL)
        active_json(NULL)
        running(FALSE)
        add_log("All files finished.")
        shiny::showNotification("Python batch finished.", type = "message")
        return()
      }

      nc_file <- q[[1]]
      queue(q[-1])

      python_script_dir <- base::file.path(python_code, "zzz_R_run")
      python_script <- base::file.path(python_script_dir, "run_lstf_pipeline.py")
      json_out <- base::tempfile(fileext = ".json")

      active_file(nc_file)
      active_json(json_out)

      add_log("")
      add_log("Starting file:")
      add_log(nc_file)
      add_log("Remaining after this:", base::length(q) - 1L)

      p <- processx::process$new(
        command = python_exe,
        args = base::c(
          "-u",
          python_script,
          "--nc-path", nc_file,
          "--data-proc-dir", data_proc_dir,
          "--json-out", json_out,
          "--overwrite", if (base::isTRUE(input$overwrite)) "true" else "false"
        ),
        wd = python_script_dir,
        env = base::c(
          PYTHONUNBUFFERED = "1",
          PYTHONPATH = python_code,
          PATH = base::paste(
            base::dirname(python_exe),
            base::file.path(base::dirname(python_exe), "Scripts"),
            base::Sys.getenv("PATH"),
            sep = .Platform$path.sep
          )
        ),
        stdout = "|",
        stderr = "|",
        cleanup = TRUE
      )

      active_process(p)
      running(TRUE)
    }

    finish_active_file <- function() {

      p <- shiny::isolate(active_process())
      nc_file <- shiny::isolate(active_file())
      json_out <- shiny::isolate(active_json())

      if (base::is.null(p) || base::is.null(nc_file)) {
        return()
      }

      status <- p$get_exit_status()

      add_log("Process finished with status:", status)

      manifest <- NULL

      if (base::file.exists(json_out)) {
        manifest <- base::tryCatch(
          jsonlite::fromJSON(json_out, simplifyVector = FALSE),
          error = function(e) {
            add_log("ERROR reading manifest:", e$message)
            NULL
          }
        )
      } else {
        add_log("ERROR: JSON output was not created.")
      }

      add_result_row(
        file = nc_file,
        manifest = manifest,
        process_status = status
      )

      if (!base::is.null(manifest)) {
        if (base::isTRUE(manifest$success)) {
          add_log("SUCCESS:", manifest$status %||% "ok")
        } else {
          add_log("FAILED:", manifest$status %||% "unknown")
          add_log(manifest$error %||% "No Python error message.")
        }
      }

      active_process(NULL)
      active_file(NULL)
      active_json(NULL)

      start_next_file()
    }

    # --------------------------------------------------------------------------
    # Initial and silent auto-refresh
    # --------------------------------------------------------------------------

    shiny::observeEvent(
      TRUE,
      {
        refresh_files(log_it = FALSE)
      },
      once = TRUE
    )

    shiny::observe({
      if (base::is.null(auto_refresh_ms)) {
        return()
      }

      shiny::invalidateLater(auto_refresh_ms, session)

      if (!base::isTRUE(running())) {
        refresh_files(log_it = FALSE)
      }
    })

    # --------------------------------------------------------------------------
    # Manual buttons
    # --------------------------------------------------------------------------

    shiny::observeEvent(input$refresh, {
      refresh_files(log_it = TRUE)
    })

    shiny::observeEvent(input$run_all, {

      if (!validate_runtime()) {
        shiny::showNotification("Python runtime is not ready.", type = "error")
        return()
      }

      df <- refresh_files(log_it = TRUE)

      if (base::nrow(df) == 0) {
        shiny::showNotification("No LSTF files found.", type = "warning")
        return()
      }

      log_text("")
      results_cache(base::data.frame())

      queue(df$path)

      add_log("Batch started.")
      add_log("Files to process:", base::nrow(df))

      start_next_file()
    })

    shiny::observeEvent(input$stop, {

      p <- active_process()

      if (!base::is.null(p) && p$is_alive()) {
        p$kill()
        add_log("Active Python process killed.")
      }

      queue(base::character())
      active_process(NULL)
      active_file(NULL)
      active_json(NULL)
      running(FALSE)

      shiny::showNotification("Python batch stopped.", type = "warning")
    })

    # --------------------------------------------------------------------------
    # Poll Python process every second
    # --------------------------------------------------------------------------

    shiny::observe({

      shiny::invalidateLater(1000, session)

      p <- active_process()

      if (base::is.null(p)) {
        return()
      }

      out <- p$read_output_lines()
      err <- p$read_error_lines()

      if (base::length(out) > 0) {
        for (line in out) {
          add_log(line)
        }
      }

      if (base::length(err) > 0) {
        for (line in err) {
          add_log(base::paste("STDERR:", line))
        }
      }

      if (!p$is_alive()) {

        out2 <- p$read_output_lines()
        err2 <- p$read_error_lines()

        if (base::length(out2) > 0) {
          for (line in out2) {
            add_log(line)
          }
        }

        if (base::length(err2) > 0) {
          for (line in err2) {
            add_log(base::paste("STDERR:", line))
          }
        }

        finish_active_file()
      }
    })

    # --------------------------------------------------------------------------
    # Outputs
    # --------------------------------------------------------------------------

    output$run_status <- shiny::renderText({

      if (base::isTRUE(running())) {
        q <- queue()
        f <- active_file()

        return(
          base::paste0(
            "Running: ",
            base::basename(f),
            " | queued: ",
            base::length(q)
          )
        )
      }

      df <- files_cache()
      base::paste0("Files listed: ", base::nrow(df))
    })

    output$files_table <- DT::renderDT({

      df <- files_cache()

      if (base::is.null(df) || base::nrow(df) == 0) {
        return(
          DT::datatable(
            base::data.frame(
              message = "No LSTF NetCDF files found yet."
            ),
            rownames = FALSE,
            options = base::list(dom = "t")
          )
        )
      }

      DT::datatable(
        df,
        rownames = FALSE,
        filter = "top",
        options = base::list(
          pageLength = 6,
          scrollX = TRUE
        )
      )
    })

    output$results_table <- DT::renderDT({

      df <- results_cache()

      if (base::is.null(df) || base::nrow(df) == 0) {
        return(
          DT::datatable(
            base::data.frame(message = "No results yet."),
            rownames = FALSE,
            options = base::list(dom = "t")
          )
        )
      }

      DT::datatable(
        df,
        rownames = FALSE,
        filter = "top",
        options = base::list(
          pageLength = 8,
          scrollX = TRUE
        )
      )
    })

    output$console <- shiny::renderText({
      log_text()
    })

    base::list(
      files = shiny::reactive({
        files_cache()
      }),

      results = shiny::reactive({
        results_cache()
      }),

      running = shiny::reactive({
        running()
      }),

      refresh = refresh_files
    )
  })
}
