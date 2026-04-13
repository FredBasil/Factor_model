source("R/00_utils.R")

scripts <- c(
  "R/01_download_macro_fred.R",
  "R/02_download_macro_eurostat.R",
  "R/02b_download_macro_uk.R",
  "R/03_download_prices.R",
  "R/04_download_fx.R",
  "R/05_build_total_returns.R",
  "R/06_build_macro_panel.R",
  "R/07_build_features.R",
  "R/08_fit_models.R",
  "R/09_build_portfolio.R",
  "R/10_generate_report.R",
  "R/11_backtest.R"
)

log_message("Starting monthly macro ETF pipeline")

for (script in scripts) {
  log_message(sprintf("Running %s", script))
  source(script)
}

log_message("Pipeline completed successfully")
