source("R/00_utils.R")
assert_packages(c("dplyr", "readr", "tibble", "lubridate", "zoo"))

ensure_dirs(c("data_processed/features", "data_processed/modeling"))

returns <- safe_read_csv("data_processed/returns/asset_returns_monthly.csv")
macro <- safe_read_csv("data_processed/modeling/macro_panel_monthly.csv")

if (nrow(returns) == 0) {
  stop("No monthly return dataset. Run 05_build_total_returns.R first.")
}

features <- returns |>
  dplyr::mutate(month_end = as.Date(month_end)) |>
  dplyr::left_join(macro |> dplyr::mutate(month_end = as.Date(month_end)), by = "month_end") |>
  dplyr::arrange(asset_id, month_end) |>
  dplyr::group_by(asset_id) |>
  dplyr::mutate(
    fwd_return_1m = dplyr::lead(gbp_total_return_1m, 1),
    fwd_return_3m = zoo::rollapply(
      gbp_total_return_1m,
      width = 3,
      FUN = function(x) prod(1 + x) - 1,
      align = "left",
      fill = NA
    )
  ) |>
  dplyr::ungroup()

safe_write_csv(features, "data_processed/features/model_features.csv")
safe_write_csv(features, "data_processed/modeling/model_features.csv")
log_message(sprintf("Saved model features with %s rows", nrow(features)))
