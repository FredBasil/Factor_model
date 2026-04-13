timestamp_utc <- function() {
  format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

log_message <- function(message) {
  cat(sprintf("[%s] %s\n", timestamp_utc(), message))
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

assert_packages <- function(packages) {
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    stop(sprintf(
      "Missing packages: %s. Install them first.",
      paste(missing, collapse = ", ")
    ))
  }
}

ensure_dirs <- function(paths) {
  for (path in paths) {
    if (!dir.exists(path)) {
      dir.create(path, recursive = TRUE, showWarnings = FALSE)
    }
  }
}

month_end <- function(x) {
  as.Date(lubridate::ceiling_date(as.Date(x), unit = "month") - lubridate::days(1))
}

read_yaml_file <- function(path) {
  yaml::read_yaml(path)
}

safe_write_csv <- function(df, path) {
  ensure_dirs(dirname(path))
  readr::write_csv(df, path, na = "")
}

safe_read_csv <- function(path, col_types = readr::cols()) {
  if (!file.exists(path)) {
    return(data.frame())
  }
  readr::read_csv(path, col_types = col_types, show_col_types = FALSE)
}

to_numeric <- function(x) {
  suppressWarnings(as.numeric(x))
}

coalesce_num <- function(x, y) {
  ifelse(is.na(x), y, x)
}
