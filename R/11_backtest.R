source("R/00_utils.R")
assert_packages(c(
  "dplyr", "readr", "tibble", "lubridate", "quantmod", "ggplot2", "tidyr", "scales"
))

ensure_dirs(c("data_processed/backtest", "output/diagnostics", "output/reports"))

cfg <- read_yaml_file("config/model.yml")
cfg_start_raw <- cfg$backtest$comparison_start_date %||% "2016-01-01"
env_start_raw <- Sys.getenv("BACKTEST_START_DATE", unset = "")
start_raw <- if (nchar(env_start_raw) > 0) env_start_raw else as.character(cfg_start_raw)

requested_start <- suppressWarnings(as.Date(start_raw))
if (is.na(requested_start)) {
  stop("Invalid backtest start date. Set config/backtest/comparison_start_date as YYYY-MM-DD or BACKTEST_START_DATE.")
}

weights <- safe_read_csv("output/weights/target_weights.csv")
prices <- safe_read_csv("data_raw/prices/asset_prices_daily.csv")

if (nrow(weights) == 0) {
  stop("No weights found. Run 09_build_portfolio.R first.")
}
if (nrow(prices) == 0) {
  stop("No daily prices found. Run 03_download_prices.R first.")
}

last_complete_month_end <- lubridate::floor_date(Sys.Date(), unit = "month") - lubridate::days(1)

weights <- weights |>
  dplyr::mutate(month_end = as.Date(month_end)) |>
  dplyr::filter(month_end <= last_complete_month_end)

if (nrow(weights) == 0) {
  stop("No weights available up to the last completed month.")
}

asset_daily <- prices |>
  dplyr::mutate(
    date = as.Date(date),
    adjusted_close = as.numeric(adjusted_close)
  ) |>
  dplyr::arrange(asset_id, date) |>
  dplyr::group_by(asset_id) |>
  dplyr::mutate(daily_return = (adjusted_close / dplyr::lag(adjusted_close)) - 1) |>
  dplyr::ungroup() |>
  dplyr::select(date, asset_id, daily_return)

rebalance_dates <- weights |>
  dplyr::distinct(month_end) |>
  dplyr::arrange(month_end) |>
  dplyr::mutate(next_rebalance = dplyr::lead(month_end))

# Hold each month's weights from the next day until next rebalance date (inclusive).
period_returns <- rebalance_dates |>
  dplyr::rowwise() |>
  dplyr::do({
    rebal_date <- .$month_end
    next_rebal <- .$next_rebalance
    start_date <- rebal_date + 1
    end_date <- ifelse(is.na(next_rebal), as.character(last_complete_month_end), as.character(next_rebal))
    end_date <- as.Date(end_date)

    w <- weights |>
      dplyr::filter(month_end == rebal_date) |>
      dplyr::select(asset_id, target_weight, cash_weight)

    if (nrow(w) == 0 || start_date > end_date) {
      tibble::tibble()
    } else {
      period_asset_returns <- asset_daily |>
        dplyr::filter(date >= start_date, date <= end_date) |>
        dplyr::left_join(w, by = "asset_id") |>
        dplyr::filter(!is.na(target_weight)) |>
        dplyr::mutate(contrib = dplyr::coalesce(daily_return, 0) * target_weight)

      if (nrow(period_asset_returns) == 0) {
        tibble::tibble()
      } else {
        period_asset_returns |>
          dplyr::group_by(date) |>
          dplyr::summarise(
            strategy_daily_return = sum(contrib, na.rm = TRUE),
            rebalance_month_end = rebal_date,
            .groups = "drop"
          )
      }
    }
  }) |>
  dplyr::ungroup() |>
  dplyr::arrange(date) |>
  dplyr::distinct(date, .keep_all = TRUE)

if (nrow(period_returns) == 0) {
  stop("No strategy daily returns were generated from monthly weights.")
}

fetch_benchmark <- function(symbol, label) {
  xt <- tryCatch(
    quantmod::getSymbols(symbol, src = "yahoo", auto.assign = FALSE, warnings = FALSE),
    error = function(e) NULL
  )

  if (is.null(xt) || NROW(xt) == 0) {
    return(tibble::tibble())
  }

  px <- data.frame(date = as.Date(zoo::index(xt)), zoo::coredata(xt), row.names = NULL)
  names(px) <- c("date", "open", "high", "low", "close", "volume", "adjusted_close")

  px |>
    dplyr::transmute(
      date = as.Date(date),
      benchmark = label,
      daily_return = (as.numeric(adjusted_close) / dplyr::lag(as.numeric(adjusted_close))) - 1
    )
}

bench_spx <- fetch_benchmark("^GSPC", "S&P 500")
bench_ftse <- fetch_benchmark("^FTSE", "FTSE 100")
benchmarks <- dplyr::bind_rows(bench_spx, bench_ftse)

if (nrow(benchmarks) == 0) {
  stop("Failed to download benchmark data (^GSPC and ^FTSE).")
}

strategy_series <- period_returns |>
  dplyr::transmute(date, series = "Strategy", daily_return = strategy_daily_return)

available_start <- min(strategy_series$date, na.rm = TRUE)
start_bt <- max(requested_start, available_start)
end_bt <- max(strategy_series$date, na.rm = TRUE)

if (!is.finite(as.numeric(start_bt)) || !is.finite(as.numeric(end_bt)) || start_bt > end_bt) {
  stop("Backtest comparison window is invalid after applying start date filter.")
}

strategy_series <- strategy_series |>
  dplyr::filter(date >= start_bt, date <= end_bt)

benchmarks <- benchmarks |>
  dplyr::filter(date >= start_bt, date <= end_bt)

benchmark_series <- benchmarks |>
  dplyr::transmute(date, series = benchmark, daily_return)

all_series <- dplyr::bind_rows(strategy_series, benchmark_series) |>
  dplyr::filter(!is.na(daily_return)) |>
  dplyr::arrange(series, date) |>
  dplyr::group_by(series) |>
  dplyr::mutate(cum_index = cumprod(1 + daily_return)) |>
  dplyr::ungroup()

perf_stats <- function(df) {
  n <- nrow(df)
  if (n == 0) {
    return(tibble::tibble(
      total_return = NA_real_,
      annualized_return = NA_real_,
      annualized_vol = NA_real_,
      sharpe = NA_real_,
      max_drawdown = NA_real_
    ))
  }

  total_return <- tail(df$cum_index, 1) - 1
  ann_return <- (tail(df$cum_index, 1))^(252 / n) - 1
  ann_vol <- stats::sd(df$daily_return, na.rm = TRUE) * sqrt(252)
  sharpe <- ifelse(is.na(ann_vol) || ann_vol == 0, NA_real_, ann_return / ann_vol)

  running_max <- cummax(df$cum_index)
  drawdown <- (df$cum_index / running_max) - 1
  max_dd <- min(drawdown, na.rm = TRUE)

  tibble::tibble(
    total_return = total_return,
    annualized_return = ann_return,
    annualized_vol = ann_vol,
    sharpe = sharpe,
    max_drawdown = max_dd
  )
}

summary_tbl <- all_series |>
  dplyr::group_by(series) |>
  dplyr::group_modify(~ perf_stats(.x)) |>
  dplyr::ungroup()

safe_write_csv(period_returns, "data_processed/backtest/strategy_daily_returns.csv")
safe_write_csv(benchmarks, "data_processed/backtest/benchmark_daily_returns.csv")
safe_write_csv(all_series, "data_processed/backtest/all_series_daily_returns.csv")
safe_write_csv(summary_tbl, "output/diagnostics/backtest_summary.csv")

equity_plot <- ggplot2::ggplot(all_series, ggplot2::aes(x = date, y = cum_index, color = series)) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::scale_y_continuous(labels = scales::label_number(accuracy = 0.01)) +
  ggplot2::labs(
    title = "Walk-Forward Monthly Rebalanced Strategy vs Benchmarks",
    subtitle = "Weights fixed monthly; returns computed daily between rebalances",
    x = NULL,
    y = "Growth of 1",
    color = NULL
  ) +
  ggplot2::theme_minimal(base_size = 12)

ggplot2::ggsave(
  filename = "output/reports/backtest_equity_curves.png",
  plot = equity_plot,
  width = 11,
  height = 6,
  dpi = 120
)

daily_plot <- ggplot2::ggplot(all_series, ggplot2::aes(x = date, y = daily_return, color = series)) +
  ggplot2::geom_line(alpha = 0.7, linewidth = 0.45) +
  ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 0.1)) +
  ggplot2::labs(
    title = "Daily Return Comparison",
    subtitle = "Strategy vs S&P 500 vs FTSE 100",
    x = NULL,
    y = "Daily return",
    color = NULL
  ) +
  ggplot2::theme_minimal(base_size = 12)

ggplot2::ggsave(
  filename = "output/reports/backtest_daily_returns.png",
  plot = daily_plot,
  width = 11,
  height = 6,
  dpi = 120
)

summary_lines <- summary_tbl |>
  dplyr::mutate(
    line = sprintf(
      "- %s: total %.2f%% | ann %.2f%% | vol %.2f%% | Sharpe %.2f | max DD %.2f%%",
      series,
      100 * total_return,
      100 * annualized_return,
      100 * annualized_vol,
      sharpe,
      100 * max_drawdown
    )
  ) |>
  dplyr::pull(line)

report_lines <- c(
  "# Backtest Report",
  "",
  sprintf("- Backtest window: %s to %s", start_bt, end_bt),
  "- Method: walk-forward monthly rebalance, daily P&L between rebalances",
  "",
  "## Performance Summary",
  summary_lines,
  "",
  "## Charts",
  "- output/reports/backtest_equity_curves.png",
  "- output/reports/backtest_daily_returns.png"
)

writeLines(report_lines, con = "output/reports/backtest_report.md", useBytes = TRUE)

log_message(sprintf("Saved backtest outputs for %s daily observations", nrow(period_returns)))
