source("R/00_utils.R")
assert_packages(c("dplyr", "purrr", "readr", "tibble", "fredr", "yaml", "lubridate"))

cfg <- read_yaml_file("config/macro_series.yml")
ensure_dirs(c("data_raw/fred"))

api_key <- Sys.getenv("FRED_API_KEY")
series_cfg <- cfg$fred$series

if (is.null(series_cfg) || length(series_cfg) == 0) {
  stop("No FRED series configured in config/macro_series.yml")
}

start_date <- as.Date("1990-01-01")
end_date <- Sys.Date()

if (nchar(api_key) == 0) {
  log_message("FRED_API_KEY is not set; writing empty macro_raw_fred dataset.")
  fred_raw <- tibble::tibble(
    date = as.Date(character()),
    series_id = character(),
    series_name = character(),
    value = numeric(),
    frequency = character(),
    units = character(),
    source = character(),
    download_timestamp = character()
  )
} else {
  fredr::fredr_set_key(api_key)

  fetch_one <- function(item) {
    sid <- item$series_id
    sname <- item$series_name
    sfreq <- item$frequency

    log_message(sprintf("Downloading FRED series %s (%s)", sid, sfreq))

    out <- tryCatch(
      fredr::fredr(
        series_id = sid,
        observation_start = start_date,
        observation_end = end_date
      ),
      error = function(e) {
        log_message(sprintf("Failed FRED series %s: %s", sid, e$message))
        NULL
      }
    )

    if (is.null(out) || nrow(out) == 0) {
      return(tibble::tibble())
    }

    result <- dplyr::transmute(
      out,
      date = as.Date(date),
      series_id = sid,
      series_name = sname,
      value = as.numeric(value),
      frequency = sfreq,
      source = "fred",
      download_timestamp = timestamp_utc()
    )

    # For daily/weekly series, aggregate to monthly (last value in month)
    if (sfreq %in% c("daily", "weekly")) {
      result <- result |>
        dplyr::filter(!is.na(value)) |>
        dplyr::mutate(month_end = month_end(date)) |>
        dplyr::group_by(month_end) |>
        dplyr::summarise(
          date = dplyr::last(month_end),
          series_id = dplyr::first(series_id),
          series_name = dplyr::first(series_name),
          value = dplyr::last(value),
          frequency = "monthly",
          source = dplyr::first(source),
          download_timestamp = dplyr::first(download_timestamp),
          .groups = "drop"
        )
    }

    result
  }

  fred_raw <- purrr::map_dfr(series_cfg, fetch_one)
}

safe_write_csv(fred_raw, "data_raw/fred/macro_raw_fred.csv")
log_message(sprintf("Saved %s rows to data_raw/fred/macro_raw_fred.csv", nrow(fred_raw)))
