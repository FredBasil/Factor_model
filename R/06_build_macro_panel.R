source("R/00_utils.R")
assert_packages(c("dplyr", "tidyr", "readr", "tibble", "lubridate"))

ensure_dirs(c("data_processed/macro_monthly", "data_processed/modeling"))

fred <- safe_read_csv("data_raw/fred/macro_raw_fred.csv")
euro <- safe_read_csv("data_raw/eurostat/macro_raw_eurostat.csv")
uk <- safe_read_csv("data_raw/uk/macro_raw_uk.csv")

fred_monthly <- tibble::tibble(month_end = as.Date(character()))
if (nrow(fred) > 0) {
  fred_monthly <- fred |>
    dplyr::mutate(
      date = as.Date(date),
      month_end = month_end(date)
    ) |>
    dplyr::group_by(month_end, series_id) |>
    dplyr::summarise(value = dplyr::last(as.numeric(value)), .groups = "drop") |>
    tidyr::pivot_wider(names_from = series_id, values_from = value) |>
    dplyr::arrange(month_end)

  if ("BAA" %in% names(fred_monthly) && "AAA" %in% names(fred_monthly)) {
    fred_monthly <- dplyr::mutate(fred_monthly, BAA_AAA_SPREAD = BAA - AAA)
  }
  if ("GS10" %in% names(fred_monthly) && "TB3MS" %in% names(fred_monthly)) {
    fred_monthly <- dplyr::mutate(fred_monthly, TERM_SPREAD_US = GS10 - TB3MS)
  }
}

euro_monthly <- tibble::tibble(month_end = as.Date(character()))
if (nrow(euro) > 0) {
  euro_monthly <- euro |>
    dplyr::mutate(
      date = as.Date(date),
      month_end = month_end(date),
      series_geo = paste0(series_id, "__", geo)
    ) |>
    dplyr::group_by(month_end, series_geo) |>
    dplyr::summarise(value = dplyr::last(as.numeric(value)), .groups = "drop") |>
    tidyr::pivot_wider(names_from = series_geo, values_from = value) |>
    dplyr::arrange(month_end)
}

uk_monthly <- tibble::tibble(month_end = as.Date(character()))
if (nrow(uk) > 0) {
  uk_monthly <- uk |>
    dplyr::mutate(
      date = as.Date(date),
      month_end = month_end(date),
      series_uk = paste0("UK__", series_id)
    ) |>
    dplyr::group_by(month_end, series_uk) |>
    dplyr::summarise(value = dplyr::last(as.numeric(value)), .groups = "drop") |>
    tidyr::pivot_wider(names_from = series_uk, values_from = value) |>
    dplyr::arrange(month_end)
}

if (nrow(fred_monthly) == 0 && nrow(euro_monthly) == 0 && nrow(uk_monthly) == 0) {
  panel <- tibble::tibble(month_end = as.Date(character()))
} else if (nrow(fred_monthly) == 0 && nrow(uk_monthly) == 0) {
  panel <- euro_monthly
} else if (nrow(euro_monthly) == 0 && nrow(uk_monthly) == 0) {
  panel <- fred_monthly
} else {
  panel <- dplyr::full_join(fred_monthly, euro_monthly, by = "month_end")
  panel <- dplyr::full_join(panel, uk_monthly, by = "month_end")
}

# Conservative anti-look-ahead alignment: lag macro columns by one rebalance month.
if (nrow(panel) > 0) {
  macro_cols <- setdiff(names(panel), "month_end")
  panel <- panel |>
    dplyr::arrange(month_end) |>
    dplyr::mutate(dplyr::across(dplyr::all_of(macro_cols), dplyr::lag, n = 1))
}

safe_write_csv(panel, "data_processed/macro_monthly/macro_panel_monthly.csv")
safe_write_csv(panel, "data_processed/modeling/macro_panel_monthly.csv")
log_message(sprintf("Saved macro panel with %s rows and %s columns", nrow(panel), ncol(panel)))
