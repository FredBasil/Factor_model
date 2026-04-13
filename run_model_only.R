source("R/00_utils.R")

scripts <- c(
  "R/08_fit_models.R",
  "R/09_build_portfolio.R",
  "R/10_generate_report.R",
  "R/11_backtest.R"
)

log_message("Starting model-only pipeline")
log_message("Assumes data imports, returns, macro panel, and features are already built")
log_message("Model stage uses Kalman latent factors and constrained mean-variance allocation")

for (script in scripts) {
  log_message(sprintf("Running %s", script))
  source(script)
}

log_message("Model-only pipeline completed successfully")
