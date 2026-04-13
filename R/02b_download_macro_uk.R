source("R/00_utils.R")
assert_packages(c("dplyr", "purrr", "readr", "tibble", "yaml", "lubridate", "httr2", "jsonlite"))

cfg <- read_yaml_file("config/macro_series.yml")
ensure_dirs(c("data_raw/uk"))

ons_series <- cfg$ons$series %||% list()
boe_series <- cfg$boe$series %||% list()

parse_ons_period <- function(period) {
  p <- as.character(period)
  if (grepl("^\\d{4}$", p)) {
    return(as.Date(paste0(p, "-12-31")))
  }
  if (grepl("^\\d{4}-(Q[1-4]|q[1-4])$", p)) {
    year <- substr(p, 1, 4)
    q <- toupper(substr(p, 6, 7))
    month <- c(Q1 = "03", Q2 = "06", Q3 = "09", Q4 = "12")[[q]]
    return(as.Date(sprintf("%s-%s-01", year, month)))
  }
  if (grepl("^\\d{4}-[A-Za-z]{3}$", p)) {
    return(as.Date(paste0(p, "-01"), format = "%Y-%b-%d"))
  }
  if (grepl("^\\d{4}-\\d{2}$", p)) {
    return(as.Date(paste0(p, "-01")))
  }
  if (grepl("^\\d{4}-\\d{2}-\\d{2}$", p)) {
    return(as.Date(p))
  }
  as.Date(NA)
}

extract_ons_observations <- function(payload) {
  if (is.null(payload)) {
    return(tibble::tibble())
  }

  # Common ONS payload collections by frequency.
  for (key in c("months", "quarters", "years")) {
    if (!is.null(payload[[key]]) && is.data.frame(payload[[key]])) {
      df <- payload[[key]]
      if (all(c("date", "value") %in% names(df))) {
        return(tibble::tibble(date = df$date, value = df$value))
      }
    }
  }

  # Generic fallback for nested observations collections.
  if (!is.null(payload$observations)) {
    obs <- payload$observations
    if (is.data.frame(obs) && all(c("date", "value") %in% names(obs))) {
      return(tibble::tibble(date = obs$date, value = obs$value))
    }
    if (is.list(obs) && !is.null(obs$observations) && is.data.frame(obs$observations)) {
      obs_df <- obs$observations
      if (all(c("date", "value") %in% names(obs_df))) {
        return(tibble::tibble(date = obs_df$date, value = obs_df$value))
      }
    }
  }

  tibble::tibble()
}

download_ons_one <- function(item) {
  dataset_id <- item$dataset_id %||% ""
  timeseries_id <- item$timeseries_id %||% ""

  if (dataset_id == "" || timeseries_id == "") {
    log_message(sprintf("Skipping ONS series %s due to missing dataset/timeseries id", item$series_id))
    return(tibble::tibble())
  }

  candidate_urls <- c(
    sprintf("https://api.beta.ons.gov.uk/v1/timeseries/%s/dataset/%s/data", timeseries_id, dataset_id),
    sprintf("https://api.beta.ons.gov.uk/v1/datasets/%s/timeseries/%s/data", dataset_id, timeseries_id),
    sprintf("https://api.beta.ons.gov.uk/v1/timeseries/%s", timeseries_id)
  )

  payload <- NULL
  for (url in candidate_urls) {
    log_message(sprintf("Downloading ONS %s from %s", item$series_id, url))

    resp <- tryCatch(
      httr2::request(url) |>
        httr2::req_error(is_error = function(resp) FALSE) |>
        httr2::req_perform(),
      error = function(e) NULL
    )

    if (is.null(resp)) {
      next
    }

    status <- httr2::resp_status(resp)
    if (status >= 400) {
      log_message(sprintf("ONS series %s URL returned HTTP %s", item$series_id, status))
      next
    }

    txt <- httr2::resp_body_string(resp)
    payload_try <- tryCatch(jsonlite::fromJSON(txt), error = function(e) NULL)
    obs_try <- extract_ons_observations(payload_try)
    if (nrow(obs_try) > 0) {
      payload <- payload_try
      break
    }
  }

  if (is.null(payload)) {
    log_message(sprintf("ONS series %s returned no usable observations from known endpoints", item$series_id))
    return(tibble::tibble())
  }

  obs <- extract_ons_observations(payload)
  if (nrow(obs) == 0) {
    log_message(sprintf("ONS series %s payload missing parseable date/value observations", item$series_id))
    return(tibble::tibble())
  }

  tibble::tibble(
    date = vapply(obs$date, parse_ons_period, FUN.VALUE = as.Date(NA)),
    series_id = as.character(item$series_id),
    series_name = as.character(item$series_name),
    value = to_numeric(obs$value),
    frequency = as.character(item$frequency %||% "monthly"),
    source = "ons",
    download_timestamp = timestamp_utc()
  ) |>
    dplyr::filter(!is.na(date), !is.na(value))
}

download_boe_one <- function(item) {
  csv_url <- as.character(item$csv_url %||% "")
  if (csv_url == "") {
    log_message(sprintf("Skipping BoE series %s because csv_url is empty", item$series_id))
    return(tibble::tibble())
  }

  log_message(sprintf("Downloading BoE %s", item$series_id))

  df <- tryCatch(
    readr::read_csv(csv_url, show_col_types = FALSE, guess_max = 5000),
    error = function(e) {
      log_message(sprintf("Failed BoE series %s: %s", item$series_id, e$message))
      NULL
    }
  )

  if (is.null(df) || nrow(df) == 0) {
    return(tibble::tibble())
  }

  name_lc <- tolower(names(df))
  date_idx <- match(TRUE, name_lc %in% c("date", "day", "time", "period"), nomatch = 0)
  value_idx <- match(TRUE, !(name_lc %in% c("date", "day", "time", "period")), nomatch = 0)

  if (date_idx == 0 || value_idx == 0) {
    log_message(sprintf("BoE series %s CSV format not recognized", item$series_id))
    return(tibble::tibble())
  }

  dvec <- as.Date(df[[date_idx]])
  if (all(is.na(dvec))) {
    dvec <- suppressWarnings(as.Date(df[[date_idx]], format = "%d/%m/%Y"))
  }

  tibble::tibble(
    date = dvec,
    series_id = as.character(item$series_id),
    series_name = as.character(item$series_name),
    value = to_numeric(df[[value_idx]]),
    frequency = as.character(item$frequency %||% "monthly"),
    source = "boe",
    download_timestamp = timestamp_utc()
  ) |>
    dplyr::filter(!is.na(date), !is.na(value))
}

ons_raw <- purrr::map_dfr(ons_series, download_ons_one)
boe_raw <- purrr::map_dfr(boe_series, download_boe_one)
uk_raw <- dplyr::bind_rows(ons_raw, boe_raw)

safe_write_csv(ons_raw, "data_raw/uk/macro_raw_ons.csv")
safe_write_csv(boe_raw, "data_raw/uk/macro_raw_boe.csv")
safe_write_csv(uk_raw, "data_raw/uk/macro_raw_uk.csv")

log_message(sprintf("Saved %s ONS rows and %s BoE rows", nrow(ons_raw), nrow(boe_raw)))
