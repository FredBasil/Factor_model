source("R/00_utils.R")
assert_packages(c("dplyr", "purrr", "readr", "tibble", "yaml", "quantmod", "lubridate", "zoo"))

cfg <- read_yaml_file("config/model.yml")
pairs <- cfg$fx$pairs

if (is.null(pairs) || length(pairs) == 0) {
  stop("No FX pairs configured in config/model.yml")
}

ensure_dirs(c("data_raw/fx", "data_processed/returns"))

fetch_fx <- function(item) {
  pair <- item$pair
  symbol <- item$ticker_yahoo
  log_message(sprintf("Downloading FX %s (%s)", pair, symbol))

  xt <- tryCatch(
    quantmod::getSymbols(symbol, src = "yahoo", auto.assign = FALSE, warnings = FALSE),
    error = function(e) {
      log_message(sprintf("Failed FX download for %s: %s", symbol, e$message))
      NULL
    }
  )

  if (is.null(xt) || NROW(xt) == 0) {
    return(tibble::tibble())
  }

  px <- data.frame(date = as.Date(zoo::index(xt)), zoo::coredata(xt), row.names = NULL)
  names(px) <- c("date", "open", "high", "low", "close", "volume", "adjusted_close")

  dplyr::transmute(
    px,
    date = as.Date(date),
    pair = pair,
    rate = as.numeric(close),
    source = "yahoo",
    download_timestamp = timestamp_utc()
  )
}

fx_daily <- purrr::map_dfr(pairs, fetch_fx)
safe_write_csv(fx_daily, "data_raw/fx/fx_daily.csv")

fx_monthly <- fx_daily |>
  dplyr::mutate(month_end = month_end(date)) |>
  dplyr::group_by(month_end, pair) |>
  dplyr::summarise(
    rate = dplyr::last(rate),
    source = dplyr::last(source),
    download_timestamp = dplyr::last(download_timestamp),
    .groups = "drop"
  )

safe_write_csv(fx_monthly, "data_processed/returns/fx_monthly.csv")
log_message(sprintf("Saved %s daily FX rows and %s monthly FX rows", nrow(fx_daily), nrow(fx_monthly)))
