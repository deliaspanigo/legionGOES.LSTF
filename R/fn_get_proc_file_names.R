# fn_get_proc_file_names.R

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}


lstf_sat_to_position <- function(sat) {

  sat <- toupper(as.character(sat))

  switch(
    sat,
    "G16" = "EAST",
    "G19" = "EAST",
    "G17" = "WEST",
    "G18" = "WEST",
    NA_character_
  )
}


lstf_parse_nc_info <- function(nc_path) {

  b <- basename(nc_path)

  pattern <- paste0(
    "^OR_",
    "(ABI-L2-[A-Za-z0-9]+)",
    "(?:-[^_]+)?",
    "_",
    "(G[0-9]{2})",
    "_",
    "(s[0-9]{13,14})",
    "_e[0-9]{13,14}",
    "_c[0-9]{13,14}",
    "\\.nc$"
  )

  m <- regexec(pattern, b, ignore.case = TRUE, perl = TRUE)
  hit <- regmatches(b, m)[[1]]

  if (length(hit) == 0) {
    stop("Could not parse NetCDF filename: ", b)
  }

  product <- hit[[2]]
  sat <- toupper(hit[[3]])
  stamp <- hit[[4]]

  token <- sub("^s", "", stamp)

  year <- substr(token, 1, 4)
  day <- substr(token, 5, 7)
  hour <- substr(token, 8, 9)

  position <- lstf_sat_to_position(sat)

  if (is.na(position)) {
    stop("Could not infer GOES position from satellite: ", sat)
  }

  data.frame(
    nc_path = as.character(nc_path),
    nc_file = b,
    product = product,
    satellite = sat,
    satellite_number = sub("^G", "", sat),
    position = position,
    timestamp_start = stamp,
    year = year,
    day = day,
    hour = hour,
    stringsAsFactors = FALSE
  )
}


lstf_manifest_path_from_nc <- function(nc_path, data_proc_dir) {

  info <- lstf_parse_nc_info(nc_path)

  file.path(
    data_proc_dir,
    "sp01_single",
    paste0("noaa-goes", info$satellite_number, "-", info$position),
    info$product,
    info$year,
    info$day,
    info$hour,
    info$timestamp_start,
    "_control",
    "manifest.json"
  )
}


fn_get_proc_outputs <- function(nc_files, data_proc_dir) {

  nc_files <- unique(as.character(nc_files))
  nc_files <- nc_files[nzchar(nc_files)]

  if (length(nc_files) == 0) {
    return(data.frame())
  }

  out <- lapply(nc_files, function(nc) {

    manifest <- tryCatch(
      lstf_manifest_path_from_nc(nc, data_proc_dir),
      error = function(e) NA_character_
    )

    if (is.na(manifest) || !file.exists(manifest)) {
      return(NULL)
    }

    x <- jsonlite::fromJSON(manifest, simplifyVector = FALSE)

    if (is.null(x$outputs) || length(x$outputs) == 0) {
      return(NULL)
    }

    rows <- list()

    for (fnp in names(x$outputs)) {
      for (alias in names(x$outputs[[fnp]])) {

        item <- x$outputs[[fnp]][[alias]]

        path <- item$path %||% NA_character_

        file_name <- item$file_name %||% {
          if (!is.na(path) && nzchar(path)) basename(path) else NA_character_
        }

        rows[[length(rows) + 1]] <- data.frame(
          nc_file = x$nc_file_name %||% basename(nc),
          fnp = fnp,
          alias = alias,
          path = path,
          file_name = file_name,
          exists = isTRUE(item$exists) || (!is.na(path) && nzchar(path) && file.exists(path)),
          stringsAsFactors = FALSE
        )
      }
    }

    if (length(rows) == 0) {
      return(NULL)
    }

    do.call(rbind, rows)
  })

  out <- out[!vapply(out, is.null, logical(1))]

  if (length(out) == 0) {
    return(data.frame())
  }

  do.call(rbind, out)
}
