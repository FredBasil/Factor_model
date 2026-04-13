source("R/00_utils.R")
assert_packages(c(
  "dplyr", "readr", "tibble", "purrr", "yaml", "lubridate", "tidyr", "KFAS", "Matrix"
))

ensure_dirs(c("output/forecasts", "output/diagnostics"))

cfg <- read_yaml_file("config/model.yml")
min_history <- as.integer(cfg$model$min_history_months %||% 18)

kalman_cfg <- cfg$kalman %||% list()
n_factors <- as.integer(kalman_cfg$n_latent_factors %||% 3)
reestimate_every <- as.integer(kalman_cfg$reestimate_every_n_months %||% 6)
min_obs_per_asset <- as.integer(kalman_cfg$min_obs_per_asset %||% 18)
optim_maxit <- as.integer(kalman_cfg$optim_maxit %||% 300)

features <- safe_read_csv("data_processed/features/model_features.csv")
if (nrow(features) == 0) {
  stop("No model features available. Run 07_build_features.R first.")
}

last_complete_month_end <- lubridate::floor_date(Sys.Date(), unit = "month") - lubridate::days(1)

features <- features |>
  dplyr::mutate(
    month_end = as.Date(month_end),
    gbp_total_return_1m = as.numeric(gbp_total_return_1m)
  ) |>
  dplyr::filter(month_end <= last_complete_month_end) |>
  dplyr::arrange(month_end, asset_id)

if (nrow(features) == 0) {
  stop("No feature rows available up to last completed month.")
}

prepare_training_panel <- function(train_returns, k_target, min_obs_asset) {
  wide <- train_returns |>
    tidyr::pivot_wider(names_from = asset_id, values_from = gbp_total_return_1m) |>
    dplyr::arrange(month_end)

  if (nrow(wide) == 0) {
    return(NULL)
  }

  y <- as.matrix(wide[, setdiff(names(wide), "month_end"), drop = FALSE])
  colnames(y) <- setdiff(names(wide), "month_end")

  obs_count <- colSums(!is.na(y))
  valid_asset <- obs_count >= min_obs_asset
  if (!any(valid_asset)) {
    return(NULL)
  }

  y <- y[, valid_asset, drop = FALSE]
  asset_ids <- colnames(y)
  if (ncol(y) < 2 || nrow(y) < 2) {
    return(NULL)
  }

  means <- colMeans(y, na.rm = TRUE)
  sds <- apply(y, 2, stats::sd, na.rm = TRUE)
  sds[!is.finite(sds) | sds <= 1e-8] <- 1

  y_std <- sweep(y, 2, means, "-")
  y_std <- sweep(y_std, 2, sds, "/")

  keep_sd <- apply(y_std, 2, function(v) stats::var(v, na.rm = TRUE) > 1e-8)
  y_std <- y_std[, keep_sd, drop = FALSE]
  asset_ids <- asset_ids[keep_sd]
  means <- means[keep_sd]
  sds <- sds[keep_sd]

  if (ncol(y_std) < 2 || nrow(y_std) < 2) {
    return(NULL)
  }

  k_use <- min(k_target, ncol(y_std) - 1, nrow(y_std) - 1)
  if (k_use < 1) {
    return(NULL)
  }

  y_fill <- y_std
  for (j in seq_len(ncol(y_fill))) {
    missing <- is.na(y_fill[, j])
    if (all(missing)) {
      y_fill[, j] <- 0
    } else {
      y_fill[missing, j] <- mean(y_fill[, j], na.rm = TRUE)
    }
  }

  pca <- stats::prcomp(y_fill, center = FALSE, scale. = FALSE, rank. = k_use)
  z_init <- pca$rotation[, seq_len(k_use), drop = FALSE]
  factor_hist <- pca$x[, seq_len(k_use), drop = FALSE]
  resid <- y_fill - factor_hist %*% t(z_init)
  idio_var <- apply(resid, 2, stats::var, na.rm = TRUE)
  idio_var[!is.finite(idio_var) | idio_var <= 1e-8] <- 1e-4

  list(
    y_std = y_std,
    asset_ids = asset_ids,
    means = means,
    sds = sds,
    z_init = z_init,
    idio_var = idio_var,
    k_use = k_use
  )
}

fit_kalman_global <- function(train_returns, k_target, min_obs_asset, maxit) {
  prep <- prepare_training_panel(train_returns, k_target, min_obs_asset)
  if (is.null(prep)) {
    return(NULL)
  }

  y_std <- prep$y_std
  y_std <- unname(as.matrix(y_std))
  storage.mode(y_std) <- "double"
  m <- ncol(y_std)
  k <- prep$k_use

  z_init_mat <- unname(as.matrix(prep$z_init))
  storage.mode(z_init_mat) <- "double"

  z_arr_init <- array(z_init_mat, dim = c(m, k, 1))
  t_arr_init <- array(diag(0.35, k), dim = c(k, k, 1))
  r_arr_init <- array(diag(k), dim = c(k, k, 1))
  q_arr_init <- array(diag(0.05, k), dim = c(k, k, 1))
  h_arr_init <- array(diag(prep$idio_var), dim = c(m, m, 1))

  storage.mode(z_arr_init) <- "double"
  storage.mode(t_arr_init) <- "double"
  storage.mode(r_arr_init) <- "double"
  storage.mode(q_arr_init) <- "double"
  storage.mode(h_arr_init) <- "double"

  log_message(sprintf(
    "Kalman fit: n_obs=%d, m_assets=%d, k_factors=%d",
    nrow(y_std), m, k
  ))

  model <- tryCatch(
    KFAS::SSModel(
      y_std ~ -1 + KFAS::SSMcustom(
        Z = z_arr_init,
        T = t_arr_init,
        R = r_arr_init,
        Q = q_arr_init,
        a1 = rep(0, k),
        P1 = diag(2, k),
        P1inf = matrix(0, k, k)
      ),
      H = h_arr_init
    ),
    error = function(e) {
      log_message(sprintf("SSModel construction failed: %s", conditionMessage(e)))
      log_message(sprintf(
        "  Matrix dims — Z: %s, T: %s, R: %s, Q: %s, H: %s, a1 len: %d, P1: %s",
        paste(dim(z_arr_init), collapse = "x"),
        paste(dim(t_arr_init), collapse = "x"),
        paste(dim(r_arr_init), collapse = "x"),
        paste(dim(q_arr_init), collapse = "x"),
        paste(dim(h_arr_init), collapse = "x"),
        k,
        paste(dim(diag(2, k)), collapse = "x")
      ))
      NULL
    }
  )

  if (is.null(model)) {
    return(NULL)
  }

  idio_var_local <- prep$idio_var
  z_init_local   <- z_init_mat

  update_fn <- function(pars, model_obj) {
    phi     <- tanh(pars[seq_len(k)])
    q_diag  <- exp(pars[k + seq_len(k)])
    h_scale <- exp(pars[2 * k + 1])
    z_scale <- exp(pars[(2 * k + 1) + seq_len(k)])

    T_new <- diag(phi, k)
    Q_new <- diag(pmax(q_diag, 1e-8), k)
    Z_new <- sweep(z_init_local, 2, z_scale, "*")
    H_new <- diag(pmax(idio_var_local * h_scale, 1e-8))

    model_obj$T[] <- T_new
    model_obj$Q[] <- Q_new
    model_obj$Z[] <- Z_new
    model_obj$H[] <- H_new

    model_obj
  }

  init_par <- c(
    rep(0.2, k),
    rep(log(0.05), k),
    log(1.0),
    rep(log(1.0), k)
  )

  fit <- tryCatch(
    KFAS::fitSSM(
      inits = init_par,
      model = model,
      updatefn = update_fn,
      method = "BFGS",
      control = list(maxit = maxit, reltol = 1e-8)
    ),
    error = function(e) {
      log_message(sprintf("fitSSM failed: %s", conditionMessage(e)))
      NULL
    }
  )

  if (is.null(fit)) {
    return(NULL)
  }

  kfs <- tryCatch(
    KFAS::KFS(fit$model, filtering = "state", smoothing = "none"),
    error = function(e) {
      log_message(sprintf("KFS failed: %s", conditionMessage(e)))
      NULL
    }
  )
  if (is.null(kfs)) {
    return(NULL)
  }

  last_t <- nrow(y_std)
  a_t <- matrix(kfs$att[last_t, ], ncol = 1)
  p_t <- as.matrix(kfs$Ptt[, , last_t])

  t_slice <- dim(fit$model$T)[3]
  q_slice <- dim(fit$model$Q)[3]
  z_slice <- dim(fit$model$Z)[3]
  h_slice <- dim(fit$model$H)[3]

  t_mat <- fit$model$T[, , t_slice]
  q_mat <- fit$model$Q[, , q_slice]
  z_mat <- fit$model$Z[, , z_slice]
  h_mat <- fit$model$H[, , h_slice]

  a_pred <- t_mat %*% a_t
  p_pred <- t_mat %*% p_t %*% t(t_mat) + q_mat

  mu_std <- as.numeric(z_mat %*% a_pred)
  cov_std <- z_mat %*% p_pred %*% t(z_mat) + h_mat
  cov_std <- (cov_std + t(cov_std)) / 2

  scale_mat <- diag(prep$sds)
  mu_ret <- prep$means + prep$sds * mu_std
  cov_ret <- scale_mat %*% cov_std %*% scale_mat
  cov_ret <- as.matrix(Matrix::nearPD((cov_ret + t(cov_ret)) / 2, keepDiag = TRUE)$mat)

  rownames(cov_ret) <- prep$asset_ids
  colnames(cov_ret) <- prep$asset_ids

  list(
    assets = prep$asset_ids,
    mu = mu_ret,
    cov = cov_ret,
    loadings = z_mat,
    k_use = k,
    convergence = fit$optim.out$convergence %||% NA_integer_,
    value = fit$optim.out$value %||% NA_real_
  )
}

dates <- sort(unique(features$month_end))

forecast_rows <- vector("list", length(dates))
cov_rows <- vector("list", length(dates))
loading_rows <- vector("list", length(dates))
fit_rows <- vector("list", length(dates))

fit_cache <- NULL
last_fit_idx <- NA_integer_

for (i in seq_along(dates)) {
  dt <- dates[i]

  meta <- features |>
    dplyr::filter(month_end == dt) |>
    dplyr::distinct(asset_id, ticker, eligible_flag)

  train_returns <- features |>
    dplyr::filter(month_end < dt) |>
    dplyr::distinct(month_end, asset_id, gbp_total_return_1m)

  n_train_months <- dplyr::n_distinct(train_returns$month_end)
  need_refit <- is.null(fit_cache) || ((i - last_fit_idx) >= reestimate_every)

  if (n_train_months >= min_history && need_refit) {
    fit_cache <- fit_kalman_global(
      train_returns = train_returns,
      k_target = n_factors,
      min_obs_asset = min_obs_per_asset,
      maxit = optim_maxit
    )
    last_fit_idx <- i
  }

  pred_tbl <- tibble::tibble(asset_id = character(), forecast_1m = numeric())
  if (!is.null(fit_cache)) {
    pred_tbl <- tibble::tibble(
      asset_id = fit_cache$assets,
      forecast_1m = as.numeric(fit_cache$mu)
    )

    cov_long <- as.data.frame(as.table(fit_cache$cov), stringsAsFactors = FALSE)
    names(cov_long) <- c("asset_id_i", "asset_id_j", "cov_1m")
    cov_rows[[i]] <- cov_long |>
      dplyr::mutate(month_end = dt) |>
      dplyr::select(month_end, asset_id_i, asset_id_j, cov_1m)

    load_tbl <- as.data.frame(fit_cache$loadings)
    names(load_tbl) <- paste0("factor_", seq_len(ncol(load_tbl)))
    load_tbl$asset_id <- fit_cache$assets
    load_tbl <- tibble::as_tibble(load_tbl)
    loading_rows[[i]] <- load_tbl |>
      dplyr::mutate(month_end = dt) |>
      dplyr::select(month_end, asset_id, dplyr::everything())
  }

  forecast_rows[[i]] <- meta |>
    dplyr::left_join(pred_tbl, by = "asset_id") |>
    dplyr::mutate(month_end = dt) |>
    dplyr::transmute(
      month_end,
      asset_id,
      ticker,
      forecast_1m = as.numeric(forecast_1m),
      eligible_flag = as.logical(eligible_flag)
    )

  fit_rows[[i]] <- tibble::tibble(
    month_end = dt,
    n_train_months = n_train_months,
    refit_executed = need_refit && n_train_months >= min_history,
    model_ready = !is.null(fit_cache),
    n_assets_modeled = if (is.null(fit_cache)) 0L else length(fit_cache$assets),
    n_factors_used = if (is.null(fit_cache)) 0L else fit_cache$k_use,
    optim_convergence = if (is.null(fit_cache)) NA_integer_ else fit_cache$convergence,
    neg_loglik = if (is.null(fit_cache)) NA_real_ else fit_cache$value
  )
}

forecasts <- dplyr::bind_rows(forecast_rows) |>
  dplyr::arrange(month_end, asset_id)

covariance_tbl <- dplyr::bind_rows(cov_rows) |>
  dplyr::arrange(month_end, asset_id_i, asset_id_j)

loadings_tbl <- dplyr::bind_rows(loading_rows) |>
  dplyr::arrange(month_end, asset_id)

diag_asset <- forecasts |>
  dplyr::group_by(asset_id) |>
  dplyr::summarise(
    n_forecasts = sum(!is.na(forecast_1m)),
    mean_forecast_1m = mean(forecast_1m, na.rm = TRUE),
    .groups = "drop"
  )

diag_fit <- dplyr::bind_rows(fit_rows)
diag_summary <- tibble::tibble(
  metric = c("kalman_refits", "successful_refit_rate", "latest_assets_modeled"),
  value = c(
    as.character(sum(diag_fit$refit_executed, na.rm = TRUE)),
    as.character(round(mean(diag_fit$model_ready, na.rm = TRUE), 4)),
    as.character(dplyr::last(diag_fit$n_assets_modeled))
  )
)

safe_write_csv(forecasts, "output/forecasts/asset_forecasts.csv")
safe_write_csv(covariance_tbl, "output/forecasts/asset_covariance_1m.csv")
safe_write_csv(loadings_tbl, "output/forecasts/factor_loadings.csv")
safe_write_csv(diag_asset, "output/diagnostics/model_diagnostics.csv")
safe_write_csv(diag_fit, "output/diagnostics/model_fit_trace.csv")
safe_write_csv(diag_summary, "output/diagnostics/model_fit_summary.csv")

log_message(sprintf(
  "Saved Kalman forecasts (%s rows), covariance (%s rows), loadings (%s rows)",
  nrow(forecasts), nrow(covariance_tbl), nrow(loadings_tbl)
))
