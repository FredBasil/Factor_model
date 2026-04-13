source("R/00_utils.R")
assert_packages(c("dplyr", "readr", "tibble", "glue", "lubridate"))

ensure_dirs(c("output/reports", "output/diagnostics"))

weights <- safe_read_csv("output/weights/target_weights.csv")
rankings <- safe_read_csv("output/weights/asset_rankings.csv")
forecasts <- safe_read_csv("output/forecasts/asset_forecasts.csv")
returns <- safe_read_csv("data_processed/returns/asset_returns_monthly.csv")

if (nrow(weights) == 0) {
  stop("No weights found. Run 09_build_portfolio.R first.")
}

last_complete_month_end <- lubridate::floor_date(Sys.Date(), unit = "month") - lubridate::days(1)

weights <- weights |>
  dplyr::mutate(month_end = as.Date(month_end)) |>
  dplyr::filter(month_end <= last_complete_month_end)
rankings <- rankings |>
  dplyr::mutate(month_end = as.Date(month_end)) |>
  dplyr::filter(month_end <= last_complete_month_end)

if (nrow(weights) == 0) {
  stop("No weights available up to last completed month.")
}

latest_date <- max(weights$month_end, na.rm = TRUE)

latest_weights <- weights |>
  dplyr::filter(month_end == latest_date) |>
  dplyr::arrange(dplyr::desc(target_weight))

latest_rank <- rankings |>
  dplyr::filter(month_end == latest_date) |>
  dplyr::arrange(rank) |>
  dplyr::slice_head(n = 10)

hit_rate <- forecasts |>
  dplyr::mutate(month_end = as.Date(month_end)) |>
  dplyr::left_join(
    returns |>
      dplyr::mutate(month_end = as.Date(month_end)) |>
      dplyr::select(month_end, asset_id, gbp_total_return_1m),
    by = c("month_end", "asset_id")
  ) |>
  dplyr::filter(!is.na(forecast_1m), !is.na(gbp_total_return_1m)) |>
  dplyr::summarise(hit_rate = mean(sign(forecast_1m) == sign(gbp_total_return_1m))) |>
  dplyr::pull(hit_rate)

diag <- tibble::tibble(
  metric = c("latest_rebalance", "nonzero_positions", "cash_weight", "forecast_sign_hit_rate"),
  value = c(
    as.character(latest_date),
    as.character(sum(latest_weights$target_weight > 0, na.rm = TRUE)),
    as.character(max(latest_weights$cash_weight, na.rm = TRUE)),
    as.character(round(hit_rate, 4))
  )
)

safe_write_csv(diag, "output/diagnostics/pipeline_diagnostics.csv")

report_lines <- c(
  paste0("# Monthly Macro ETF Report - ", latest_date),
  "",
  "## Summary",
  paste0("- Rebalance date: ", latest_date),
  paste0("- Non-zero positions: ", sum(latest_weights$target_weight > 0, na.rm = TRUE)),
  paste0("- Cash weight: ", round(max(latest_weights$cash_weight, na.rm = TRUE), 4)),
  paste0("- Forecast sign hit rate (in-sample diagnostic): ", round(hit_rate, 4)),
  "",
  "## Top Ranked Assets",
  paste0("- ", latest_rank$ticker, " (rank ", latest_rank$rank, ", score ", round(latest_rank$score, 5), ")"),
  "",
  "## Target Weights",
  paste0("- ", latest_weights$ticker, ": ", round(latest_weights$target_weight, 4))
)

report_path <- sprintf("output/reports/monthly_report_%s.md", format(latest_date, "%Y%m"))
writeLines(report_lines, con = report_path, useBytes = TRUE)

log_message(sprintf("Saved report to %s", report_path))
