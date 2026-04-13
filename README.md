# Macro ETF Factor Model (R)

This repository implements a monthly, long-only macro-driven allocation pipeline across US sector ETFs (11 sectors + size/style/bonds), regional/country ETFs (UK, Europe, Japan, Canada, Emerging Markets), and UK investment trusts.

The pipeline is designed to be simple, transparent, and reproducible for monthly live use.

## Project Layout

```text
config/
	asset_universe.yml
	macro_series.yml
	model.yml
data_raw/
	fred/
	eurostat/
	prices/
	fx/
	distributions/
data_processed/
	macro_monthly/
	returns/
	features/
	modeling/
output/
	forecasts/
	weights/
	diagnostics/
	reports/
R/
	00_utils.R
	01_download_macro_fred.R
	02_download_macro_eurostat.R
	02b_download_macro_uk.R
	03_download_prices.R
	04_download_fx.R
	05_build_total_returns.R
	06_build_macro_panel.R
	07_build_features.R
	08_fit_models.R
	09_build_portfolio.R
	10_generate_report.R
run_monthly.R
```

## Setup

1. Install R package dependencies:

```r
install.packages(c(
	"dplyr", "tidyr", "purrr", "readr", "tibble", "yaml", "lubridate", "zoo",
	"quantmod", "fredr", "eurostat", "glue", "httr2", "jsonlite", "ggplot2", "scales",
	"KFAS", "Matrix", "quadprog"
))
```

2. Set your FRED API key (required for FRED macro download):

```bash
export FRED_API_KEY="your_api_key_here"
```

3. Review and edit configuration files:

- `config/asset_universe.yml`: tradable instrument universe and metadata.
- `config/macro_series.yml`: FRED and Eurostat series definitions.
- `config/model.yml`: modeling and portfolio constraints.

4. Configure UK supplemental sources in `config/macro_series.yml`:

- ONS rows require valid `dataset_id` and `timeseries_id` values.
- BoE rows require a direct CSV download URL in `csv_url`.

If BoE `csv_url` values are left blank, BoE series are skipped (pipeline still runs).

## Run The Full Monthly Pipeline

```bash
Rscript run_monthly.R
```

## Run Model Only

If you have already imported and constructed the data layers, you can rerun just the modeling and allocation stages with:

```bash
Rscript run_model_only.R
```

This skips the data download and construction steps and starts from the processed feature table.

Backtest comparison start date is configurable in `config/model.yml`:

```yaml
backtest:
	comparison_start_date: 2016-01-01
```

You can override at runtime without editing config:

```bash
BACKTEST_START_DATE=2018-01-01 Rscript R/11_backtest.R
```

The pipeline performs:

1. Macro download from FRED, Eurostat, and UK supplemental ONS/BoE sources.
2. Price and FX download from Yahoo via `quantmod`.
3. Monthly total return construction in local and GBP/USD/EUR terms.
4. Monthly macro panel build with one-month publication lag to reduce look-ahead risk.
5. Feature engineering and forward return target creation (1m, 3m).
6. Global 3-factor state-space forecasts estimated by Kalman filter maximum likelihood.
7. Long-only constrained mean-variance portfolio weights with factor exposure controls and cash override.
8. Diagnostics and markdown report generation.
9. Walk-forward monthly rebalanced backtest with daily strategy returns and benchmark comparison versus S&P 500 and FTSE 100.

## Key Output Files

- `data_processed/modeling/asset_master.csv`
- `data_raw/prices/asset_prices_daily.csv`
- `data_raw/distributions/asset_distributions.csv`
- `data_processed/returns/asset_returns_monthly.csv`
- `data_processed/returns/fx_monthly.csv`
- `data_raw/fred/macro_raw_fred.csv`
- `data_raw/eurostat/macro_raw_eurostat.csv`
- `data_processed/modeling/macro_panel_monthly.csv`
- `data_processed/features/model_features.csv`
- `output/forecasts/asset_forecasts.csv`
- `output/forecasts/asset_covariance_1m.csv`
- `output/forecasts/factor_loadings.csv`
- `output/weights/target_weights.csv`
- `output/weights/asset_rankings.csv`
- `output/diagnostics/model_diagnostics.csv`
- `output/diagnostics/model_fit_trace.csv`
- `output/diagnostics/model_fit_summary.csv`
- `output/diagnostics/pipeline_diagnostics.csv`
- `output/diagnostics/backtest_summary.csv`
- `output/reports/monthly_report_YYYYMM.md`
- `output/reports/backtest_report.md`
- `output/reports/backtest_equity_curves.png`
- `output/reports/backtest_daily_returns.png`
- `data_processed/backtest/strategy_daily_returns.csv`
- `data_processed/backtest/benchmark_daily_returns.csv`

## Notes

- If adjusted closes are not reliable for certain instruments, augment `data_raw/distributions/asset_distributions.csv` manually and extend `R/05_build_total_returns.R` with explicit distribution reinvestment logic.
- UK macro is supplemented via `R/02b_download_macro_uk.R` using ONS API and optional BoE CSV URLs.
- **Expanded tradeable universe** (now 32+ assets) includes:
  - **US Sectors** (22 ETFs): All 11 SPDR sectors + Vanguard alternatives + size diversification (small/mid-cap) + QQQ (Nasdaq) + dividend focus (SCHD) + bonds (TLT, LQD) + REITs (VNQ) + clean energy (PBW, ICLN).
  - **International** (5 ETFs): Japan (EWJ), Canada (EWC), Emerging Markets (EEM), plus Europe (VGK, EWU).
  - **UK Trusts** (4 funds): F&C, Bankers Trust, British Empire, Capital Gearing Trust for diversified access.
- **Expanded macro series** now include:
  - **Energy costs** (primary): WTI crude oil, Henry Hub natural gas, gasoline, diesel spot prices from FRED.
  - **US indicators**: Jobless claims, housing starts, building permits, consumer sentiment, ISM PMI.
  - **Financial conditions**: VIX, ICE BofA MOVE index for bond volatility.
  - **Credit spreads**: HY OAS, HY BB spread for risk appetite.
  - **Europe**: Energy HICP, construction output, retail trade volume, business confidence from Eurostat.
  - **UK**: Retail sales, house prices, employment rate, retail price index from ONS.
  - Daily and weekly FRED series are automatically aggregated to monthly (last observation in month).
- The modeling layer now uses a latent-factor Kalman framework focused on econometric efficiency while preserving the existing data import/construction stages.

## Execution Verification Checklist

To let the pipeline run fully and verify output end-to-end, ensure all items below are done:

1. Install all listed R packages.
2. Set `FRED_API_KEY`.
3. Confirm internet access from your environment to:
	- FRED API
	- Eurostat API
	- ONS API
	- Yahoo Finance endpoints used by `quantmod`
4. Fill in at least one valid BoE `csv_url` in `config/macro_series.yml` if you want BoE series included in verification.
5. Run:

```bash
Rscript run_monthly.R
```