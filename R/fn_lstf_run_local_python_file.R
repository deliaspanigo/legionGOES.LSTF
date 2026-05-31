#' Run local Python LSTF pipeline file
#'
#' Run the local Python script `run_lstf_pipeline.py` for one GOES LSTF NetCDF
#' file. The script is expected at:
#'
#' `file.path(python_code, "zzz_R_run", "run_lstf_pipeline.py")`
#'
#' This function streams Python stdout/stderr through `status_fun`, writes a
#' temporary JSON manifest, reads it after the process finishes, and returns a
#' structured list with process status and manifest content.
#'
#' @param nc_file Character. Path to one GOES LSTF NetCDF file.
#' @param data_proc_dir Character. Directory where processed outputs will be
#'   written.
#' @param python_exe Character. Path to the Python executable.
#' @param python_code Character. Root directory of the local Python code. This
#'   directory must contain the `legion_goes` folder and the `zzz_R_run`
#'   folder.
#' @param overwrite Logical. If `TRUE`, overwrite existing processed outputs.
#'   Defaults to `FALSE`.
#' @param status_fun Function used to report progress messages. Defaults to
#'   `message`.
#'
#' @return A list with `nc_file`, `data_proc_dir`, `python_exe`,
#'   `python_code`, `python_script`, `json_out`, `process_status`, `manifest`,
#'   `success`, `status`, and `error`.
#'
#' @export
fn_lstf_run_local_python_file <- function(
    nc_file,
    data_proc_dir,
    python_exe,
    python_code,
    overwrite = FALSE,
    status_fun = base::message
) {

  `%||%` <- function(x, y) {
    if (base::is.null(x) || base::length(x) == 0) {
      y
    } else {
      x
    }
  }

  if (!base::requireNamespace("processx", quietly = TRUE)) {
    base::stop("Package 'processx' is required.")
  }

  if (!base::requireNamespace("jsonlite", quietly = TRUE)) {
    base::stop("Package 'jsonlite' is required.")
  }

  nc_file <- base::normalizePath(nc_file, winslash = "/", mustWork = TRUE)
  data_proc_dir <- base::normalizePath(data_proc_dir, winslash = "/", mustWork = FALSE)
  python_exe <- base::normalizePath(python_exe, winslash = "/", mustWork = TRUE)
  python_code <- base::normalizePath(python_code, winslash = "/", mustWork = TRUE)

  python_script_dir <- base::file.path(python_code, "zzz_R_run")
  python_script <- base::file.path(python_script_dir, "run_lstf_pipeline.py")

  if (!base::dir.exists(python_script_dir)) {
    base::stop("Python script folder does not exist: ", python_script_dir)
  }

  if (!base::file.exists(python_script)) {
    base::stop("Python script does not exist: ", python_script)
  }

  if (!base::dir.exists(base::file.path(python_code, "legion_goes"))) {
    base::stop("Missing 'legion_goes' folder inside python_code: ", python_code)
  }

  base::dir.create(data_proc_dir, recursive = TRUE, showWarnings = FALSE)

  json_out <- base::tempfile(
    pattern = "lstf_pipeline_manifest_",
    fileext = ".json"
  )

  status_fun("Starting local Python LSTF pipeline.")
  status_fun(base::paste("NC file:", nc_file))
  status_fun(base::paste("Python exe:", python_exe))
  status_fun(base::paste("Python script:", python_script))
  status_fun(base::paste("data_proc:", data_proc_dir))
  status_fun(base::paste("JSON out:", json_out))

  p <- processx::process$new(
    command = python_exe,
    args = base::c(
      "-u",
      python_script,
      "--nc-path", nc_file,
      "--data-proc-dir", data_proc_dir,
      "--json-out", json_out,
      "--overwrite", if (base::isTRUE(overwrite)) "true" else "false"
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

  while (p$is_alive()) {
    out <- p$read_output_lines()
    err <- p$read_error_lines()

    if (base::length(out) > 0) {
      base::invisible(
        base::lapply(
          out,
          function(line) {
            status_fun(line)
          }
        )
      )
    }

    if (base::length(err) > 0) {
      base::invisible(
        base::lapply(
          err,
          function(line) {
            status_fun(base::paste("STDERR:", line))
          }
        )
      )
    }

    base::Sys.sleep(0.5)
  }

  out <- p$read_output_lines()
  err <- p$read_error_lines()

  if (base::length(out) > 0) {
    base::invisible(
      base::lapply(
        out,
        function(line) {
          status_fun(line)
        }
      )
    )
  }

  if (base::length(err) > 0) {
    base::invisible(
      base::lapply(
        err,
        function(line) {
          status_fun(base::paste("STDERR:", line))
        }
      )
    )
  }

  process_status <- p$get_exit_status()

  status_fun(base::paste("Process finished with status:", process_status))

  manifest <- NULL

  if (base::file.exists(json_out)) {
    manifest <- base::tryCatch(
      {
        jsonlite::fromJSON(json_out, simplifyVector = FALSE)
      },
      error = function(e) {
        status_fun(base::paste("ERROR reading manifest:", e$message))
        NULL
      }
    )
  } else {
    status_fun("ERROR: Python did not create the JSON output.")
  }

  success <- FALSE
  manifest_status <- NA_character_
  manifest_error <- NA_character_

  if (!base::is.null(manifest)) {
    success <- base::isTRUE(manifest$success)
    manifest_status <- manifest$status %||% NA_character_
    manifest_error <- manifest$error %||% NA_character_

    if (base::isTRUE(success)) {
      status_fun(base::paste("SUCCESS:", manifest_status))
    } else {
      status_fun(base::paste("FAILED:", manifest_status))
      status_fun(manifest_error %||% "No Python error message.")
    }
  }

  base::list(
    nc_file = nc_file,
    data_proc_dir = data_proc_dir,
    python_exe = python_exe,
    python_code = python_code,
    python_script = python_script,
    json_out = json_out,
    process_status = process_status,
    manifest = manifest,
    success = success,
    status = manifest_status,
    error = manifest_error
  )
}
