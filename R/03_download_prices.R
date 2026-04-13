source("R/00_utils.R")
assert_packages(c("dplyr", "purrr", "readr", "tibble", "yaml", "quantmod", "lubridate"))

cfg <- read_yaml_file("config/asset_universe.yml")
assets <- cfg$assets

if (is.null(assets) || length(assets) == 0) {
  stop("No assets configured in config/asset_universe.yml")
}

ensure_dirs(c("data_raw/prices", "data_processed/modeling", "data_raw/distributions"))

asset_master <- purrr::map_dfr(assets, function(x) {
  tibble::tibble(
    asset_id = as.character(x$asset_id),
    ticker = as.character(x$ticker),
    name = as.character(x$name),
    isin = as.character(x$isin),
    exchange = as.character(x$exchange),
    vehicle_type = as.character(x$vehicle_type),
    listing_currency = as.character(x$listing_currency),
    base_region = as.character(x$base_region),
    base_country = as.character(x$base_country),
    sector = as.character(x$sector),
    broad_bucket = as.character(x$broad_bucket),
    benchmark_symbol = as.character(x$benchmark_symbol),
    hedged_flag = as.logical(x$hedged_flag),
    active_flag = as.logical(x$active_flag),
    start_date = as.Date(x$start_date),
    end_date = ifelse(is.null(x$end_date) || x$end_date == "", NA_character_, as.character(x$end_date)),
    notes = as.character(x$notes),
    ticker_yahoo = as.character(x$ticker_yahoo)
  )
})

safe_write_csv(asset_master, "data_processed/modeling/asset_master.csv")

fetch_price <- function(row) {
  symbol <- row$ticker_yahoo
  log_message(sprintf("Downloading prices for %s", symbol))

  xt <- tryCatch(
    quantmod::getSymbols(symbol, src = "yahoo", auto.assign = FALSE, warnings = FALSE),
    error = function(e) {
      log_message(sprintf("Failed price download for %s: %s", symbol, e$message))
      NULL
    }
  )

  if (is.null(xt) || NROW(xt) == 0) {
    return(tibble::tibble())
  }

  px <- data.frame(date = as.Date(zoo::index(xt)), zoo::coredata(xt), row.names = NULL)
  names(px) <- c("date", "open", "high", "low", "close", "volume", "adjusted_close")

  dplyr::mutate(
    px,
    asset_id = row$asset_id,
    ticker = row$ticker,
    source = "yahoo",
    download_timestamp = timestamp_utc()
  ) |>
    dplyr::select(
      date,
      asset_id,
      ticker,
      open,
      high,
      low,
      close,
      adjusted_close,
      volume,
      source,
      download_timestamp
    )
}

price_raw <- purrr::map_dfr(split(asset_master, seq_len(nrow(asset_master))), function(x) fetch_price(x[1, ]))
safe_write_csv(price_raw, "data_raw/prices/asset_prices_daily.csv")

dist_path <- "data_raw/distributions/asset_distributions.csv"
if (!file.exists(dist_path)) {
  empty_dist <- tibble::tibble(
    ex_date = as.Date(character()),
    pay_date = as.Date(character()),
    asset_id = character(),
    ticker = character(),
    distribution_amount = numeric(),
    distribution_currency = character(),
    distribution_type = character(),
    source = character(),
    download_timestamp = character()
  )
  safe_write_csv(empty_dist, dist_path)
}

log_message(sprintf("Saved %s rows to data_raw/prices/asset_prices_daily.csv", nrow(price_raw)))
