source("R/00_utils.R")
assert_packages(c("dplyr", "tidyr", "readr", "tibble", "lubridate", "zoo"))

ensure_dirs(c("data_processed/returns"))

prices <- safe_read_csv("data_raw/prices/asset_prices_daily.csv")
asset_master <- safe_read_csv("data_processed/modeling/asset_master.csv")
fx_monthly <- safe_read_csv("data_processed/returns/fx_monthly.csv")

if (nrow(prices) == 0 || nrow(asset_master) == 0) {
  stop("Missing price data or asset master. Run 03_download_prices.R first.")
}

fx_ret_tbl <- fx_monthly |>
  dplyr::mutate(
    month_end = as.Date(month_end),
    pair = as.character(pair),
    rate = as.numeric(rate)
  ) |>
  dplyr::arrange(pair, month_end) |>
  dplyr::group_by(pair) |>
  dplyr::mutate(fx_return = (rate / dplyr::lag(rate)) - 1) |>
  dplyr::ungroup()

get_fx_return <- function(month_end_value, from_ccy, to_ccy, fx_lookup) {
  if (is.na(from_ccy) || is.na(to_ccy) || from_ccy == to_ccy) {
    return(0)
  }

  from_ccy <- toupper(from_ccy)
  to_ccy <- toupper(to_ccy)

  row_pick <- function(pair_name) {
    dplyr::filter(fx_lookup, month_end == month_end_value, pair == pair_name)
  }

  direct <- row_pick(paste0(from_ccy, to_ccy))
  if (nrow(direct) == 1 && is.finite(direct$fx_return)) {
    return(direct$fx_return)
  }

  inverse <- row_pick(paste0(to_ccy, from_ccy))
  if (nrow(inverse) == 1 && is.finite(inverse$fx_return)) {
    inv_rate_ratio <- 1 / (1 + inverse$fx_return)
    return(inv_rate_ratio - 1)
  }

  # Fallback via USD cross where possible.
  if (from_ccy != "USD" && to_ccy != "USD") {
    r_from_usd <- get_fx_return(month_end_value, from_ccy, "USD", fx_lookup)
    r_usd_to <- get_fx_return(month_end_value, "USD", to_ccy, fx_lookup)
    if (is.finite(r_from_usd) && is.finite(r_usd_to)) {
      return((1 + r_from_usd) * (1 + r_usd_to) - 1)
    }
  }

  NA_real_
}

monthly <- prices |>
  dplyr::mutate(
    date = as.Date(date),
    month_end = month_end(date)
  ) |>
  dplyr::arrange(asset_id, date) |>
  dplyr::group_by(asset_id, ticker, month_end) |>
  dplyr::summarise(
    close = dplyr::last(as.numeric(close)),
    adjusted_close = dplyr::last(as.numeric(adjusted_close)),
    .groups = "drop"
  ) |>
  dplyr::arrange(asset_id, month_end) |>
  dplyr::group_by(asset_id, ticker) |>
  dplyr::mutate(
    local_total_return_1m = (adjusted_close / dplyr::lag(adjusted_close)) - 1,
    price_return_1m = (close / dplyr::lag(close)) - 1,
    realized_vol_3m = zoo::rollapplyr(local_total_return_1m, 3, sd, fill = NA, partial = FALSE) * sqrt(12),
    momentum_3m = zoo::rollapplyr(
      local_total_return_1m,
      3,
      function(x) prod(1 + x, na.rm = FALSE) - 1,
      fill = NA,
      partial = FALSE
    ),
    momentum_6m = zoo::rollapplyr(
      local_total_return_1m,
      6,
      function(x) prod(1 + x, na.rm = FALSE) - 1,
      fill = NA,
      partial = FALSE
    ),
    momentum_12m = zoo::rollapplyr(
      local_total_return_1m,
      12,
      function(x) prod(1 + x, na.rm = FALSE) - 1,
      fill = NA,
      partial = FALSE
    )
  ) |>
  dplyr::ungroup() |>
  dplyr::left_join(
    dplyr::select(asset_master, asset_id, listing_currency, active_flag),
    by = "asset_id"
  )

monthly <- monthly |>
  dplyr::rowwise() |>
  dplyr::mutate(
    fx_to_gbp = get_fx_return(month_end, listing_currency, "GBP", fx_ret_tbl),
    fx_to_usd = get_fx_return(month_end, listing_currency, "USD", fx_ret_tbl),
    fx_to_eur = get_fx_return(month_end, listing_currency, "EUR", fx_ret_tbl),
    gbp_total_return_1m = ifelse(is.na(local_total_return_1m), NA_real_, (1 + local_total_return_1m) * (1 + coalesce_num(fx_to_gbp, 0)) - 1),
    usd_total_return_1m = ifelse(is.na(local_total_return_1m), NA_real_, (1 + local_total_return_1m) * (1 + coalesce_num(fx_to_usd, 0)) - 1),
    eur_total_return_1m = ifelse(is.na(local_total_return_1m), NA_real_, (1 + local_total_return_1m) * (1 + coalesce_num(fx_to_eur, 0)) - 1),
    eligible_flag = as.logical(active_flag) && !is.na(momentum_6m)
  ) |>
  dplyr::ungroup() |>
  dplyr::select(
    month_end,
    asset_id,
    ticker,
    local_total_return_1m,
    gbp_total_return_1m,
    usd_total_return_1m,
    eur_total_return_1m,
    price_return_1m,
    realized_vol_3m,
    momentum_3m,
    momentum_6m,
    momentum_12m,
    eligible_flag
  )

safe_write_csv(monthly, "data_processed/returns/asset_returns_monthly.csv")
log_message(sprintf("Saved %s rows to data_processed/returns/asset_returns_monthly.csv", nrow(monthly)))
