source("R/00_utils.R")
assert_packages(c("dplyr", "purrr", "readr", "tibble", "eurostat", "yaml", "lubridate"))

cfg <- read_yaml_file("config/macro_series.yml")
ensure_dirs(c("data_raw/eurostat"))

series_cfg <- cfg$eurostat$datasets
if (is.null(series_cfg) || length(series_cfg) == 0) {
  stop("No Eurostat datasets configured in config/macro_series.yml")
}

fetch_one <- function(item) {
  sid <- item$series_id
  sname <- item$series_name
  filters <- item$filters
  log_message(sprintf("Downloading Eurostat dataset %s", sid))

  out <- tryCatch(
    eurostat::get_eurostat(
      id = sid,
      filters = filters,
      time_format = "date",
      cache = TRUE
    ),
    error = function(e) {
      log_message(sprintf("Failed Eurostat dataset %s: %s", sid, e$message))
      NULL
    }
  )

  if (is.null(out) || nrow(out) == 0) {
    return(tibble::tibble())
  }

  if (!"geo" %in% names(out)) {
    out$geo <- NA_character_
  }

  out <- tryCatch(
    eurostat::label_eurostat(out, code = "geo", fix_duplicated = TRUE),
    error = function(e) out
  )

  date_candidates <- c("TIME_PERIOD", "time", "date")
  date_col <- date_candidates[date_candidates %in% names(out)]
  date_col <- if (length(date_col) > 0) date_col[1] else NA_character_

  value_candidates <- c("values", "value", "OBS_VALUE", "obs_value", "obsValue")
  value_col <- value_candidates[value_candidates %in% names(out)]
  if (length(value_col) == 0) {
    # Fallback: pick the first numeric column not clearly dimensional metadata.
    metadata_cols <- c(
      "geo", "geo_label", "unit", "s_adj", "coicop", "freq", "indic", "nace_r2",
      "currency", "na_item", "nst07", "stk_flow", "partner", "source", "series_id", "series_name"
    )
    numeric_cols <- names(out)[vapply(out, is.numeric, logical(1))]
    numeric_cols <- setdiff(numeric_cols, metadata_cols)
    value_col <- if (length(numeric_cols) > 0) numeric_cols[1] else NA_character_
  } else {
    value_col <- value_col[1]
  }

  if (is.na(date_col) || is.na(value_col)) {
    log_message(sprintf("Eurostat dataset %s missing date/value columns after download", sid))
    return(tibble::tibble())
  }

  geo_name <- as.character(out$geo)
  if ("geo_label" %in% names(out)) {
    geo_name <- as.character(out$geo_label)
  }

  dplyr::transmute(
    out,
    date = as.Date(.data[[date_col]]),
    geo = as.character(geo),
    geo_name = geo_name,
    series_id = sid,
    series_name = sname,
    value = as.numeric(.data[[value_col]]),
    source = "eurostat",
    download_timestamp = timestamp_utc()
  ) |>
    dplyr::filter(!is.na(date), !is.na(value))
}

eurostat_raw <- purrr::map_dfr(series_cfg, fetch_one)
safe_write_csv(eurostat_raw, "data_raw/eurostat/macro_raw_eurostat.csv")
log_message(sprintf("Saved %s rows to data_raw/eurostat/macro_raw_eurostat.csv", nrow(eurostat_raw)))
