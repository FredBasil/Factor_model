source("R/00_utils.R")
assert_packages(c("dplyr", "readr", "tibble", "yaml", "lubridate", "quadprog", "tidyr"))

ensure_dirs(c("output/weights", "output/diagnostics"))

cfg <- read_yaml_file("config/model.yml")
cash_threshold <- as.numeric(cfg$model$cash_threshold_1m %||% 0)
max_weight <- as.numeric(cfg$model$max_weight %||% 0.20)
min_weight_active <- as.numeric(cfg$model$min_weight_active %||% 0.01)
risk_cfg <- cfg$portfolio_risk %||% list()
risk_aversion <- as.numeric(risk_cfg$risk_aversion %||% 8)
factor_exposure_cap <- as.numeric(risk_cfg$factor_exposure_cap %||% 0.35)
covariance_ridge <- as.numeric(risk_cfg$covariance_ridge %||% 1e-6)

forecasts <- safe_read_csv("output/forecasts/asset_forecasts.csv")
covariance_long <- safe_read_csv("output/forecasts/asset_covariance_1m.csv")
factor_loadings <- safe_read_csv("output/forecasts/factor_loadings.csv")
if (nrow(forecasts) == 0) {
  stop("No forecasts found. Run 08_fit_models.R first.")
}
if (nrow(covariance_long) == 0) {
  stop("No covariance forecast found. Run 08_fit_models.R first.")
}

last_complete_month_end <- lubridate::floor_date(Sys.Date(), unit = "month") - lubridate::days(1)
forecasts <- forecasts |>
  dplyr::mutate(month_end = as.Date(month_end)) |>
  dplyr::filter(month_end <= last_complete_month_end)
covariance_long <- covariance_long |>
  dplyr::mutate(month_end = as.Date(month_end)) |>
  dplyr::filter(month_end <= last_complete_month_end)
factor_loadings <- factor_loadings |>
  dplyr::mutate(month_end = as.Date(month_end)) |>
  dplyr::filter(month_end <= last_complete_month_end)

if (nrow(forecasts) == 0) {
  stop("No forecasts available up to the last completed month.")
}

col_name <- "forecast_1m"

cap_weights <- function(w, cap) {
  if (all(is.na(w)) || sum(w, na.rm = TRUE) <= 0) {
    return(w)
  }
  w <- w / sum(w, na.rm = TRUE)
  for (i in seq_len(20)) {
    over <- which(w > cap)
    if (length(over) == 0) {
      break
    }
    excess <- sum(w[over] - cap)
    w[over] <- cap
    under <- which(w < cap)
    if (length(under) == 0 || excess <= 0) {
      break
    }
    w[under] <- w[under] + excess * (w[under] / sum(w[under]))
  }
  w / sum(w)
}

score_weights <- function(scores, cap, min_active) {
  raw <- pmax(scores, 0)
  if (sum(raw, na.rm = TRUE) <= 0) {
    return(rep(0, length(scores)))
  }
  w <- raw / sum(raw)
  w <- cap_weights(w, cap)
  w[w < min_active] <- 0
  if (sum(w, na.rm = TRUE) > 0) {
    w <- w / sum(w)
    w <- cap_weights(w, cap)
  }
  w
}

build_cov_matrix <- function(cov_month, asset_ids, ridge) {
  cov_f <- cov_month |>
    dplyr::filter(asset_id_i %in% asset_ids, asset_id_j %in% asset_ids)

  if (nrow(cov_f) == 0) {
    return(NULL)
  }

  cov_wide <- cov_f |>
    dplyr::select(asset_id_i, asset_id_j, cov_1m) |>
    tidyr::pivot_wider(names_from = asset_id_j, values_from = cov_1m)

  row_ids <- cov_wide$asset_id_i
  cov_mat <- as.matrix(cov_wide[, setdiff(names(cov_wide), "asset_id_i"), drop = FALSE])
  rownames(cov_mat) <- row_ids
  col_ids <- colnames(cov_mat)

  aligned <- matrix(NA_real_, nrow = length(asset_ids), ncol = length(asset_ids))
  rownames(aligned) <- asset_ids
  colnames(aligned) <- asset_ids

  row_map <- intersect(asset_ids, row_ids)
  col_map <- intersect(asset_ids, col_ids)
  aligned[row_map, col_map] <- cov_mat[row_map, col_map, drop = FALSE]

  diag_fallback <- median(diag(cov_mat), na.rm = TRUE)
  if (!is.finite(diag_fallback) || diag_fallback <= 0) {
    diag_fallback <- 1e-4
  }

  for (j in seq_len(ncol(aligned))) {
    col_j <- aligned[, j]
    col_fill <- mean(col_j, na.rm = TRUE)
    if (!is.finite(col_fill)) {
      col_fill <- 0
    }
    col_j[is.na(col_j)] <- col_fill
    aligned[, j] <- col_j
  }
  aligned[is.na(aligned)] <- 0
  diag(aligned) <- pmax(diag(aligned), diag_fallback)
  aligned <- (aligned + t(aligned)) / 2
  aligned + diag(ridge, nrow(aligned))
}

build_factor_matrix <- function(loadings_month, asset_ids) {
  if (nrow(loadings_month) == 0) {
    return(matrix(0, nrow = length(asset_ids), ncol = 0))
  }

  factor_cols <- grep("^factor_", names(loadings_month), value = TRUE)
  if (length(factor_cols) == 0) {
    return(matrix(0, nrow = length(asset_ids), ncol = 0))
  }

  b <- loadings_month |>
    dplyr::filter(asset_id %in% asset_ids) |>
    dplyr::select(asset_id, dplyr::all_of(factor_cols))

  out <- matrix(0, nrow = length(asset_ids), ncol = length(factor_cols))
  rownames(out) <- asset_ids
  colnames(out) <- factor_cols
  if (nrow(b) > 0) {
    out[b$asset_id, ] <- as.matrix(b[, factor_cols, drop = FALSE])
  }
  out
}

solve_mvo_weights <- function(mu, sigma, b_mat, cap, risk_lambda, factor_cap) {
  n <- length(mu)
  if (n == 0) {
    return(NULL)
  }

  dmat <- risk_lambda * sigma
  dmat <- (dmat + t(dmat)) / 2 + diag(1e-8, n)
  dvec <- mu

  amat <- t(diag(n))
  bvec <- rep(0, n)

  amat <- cbind(amat, t(-diag(n)))
  bvec <- c(bvec, rep(-cap, n))

  amat <- cbind(amat, -rep(1, n))
  bvec <- c(bvec, -1)

  if (ncol(b_mat) > 0 && is.finite(factor_cap) && factor_cap > 0) {
    for (k in seq_len(ncol(b_mat))) {
      exposure <- b_mat[, k]
      amat <- cbind(amat, -exposure)
      bvec <- c(bvec, -factor_cap)
      amat <- cbind(amat, exposure)
      bvec <- c(bvec, -factor_cap)
    }
  }

  qp <- tryCatch(
    quadprog::solve.QP(Dmat = dmat, dvec = dvec, Amat = amat, bvec = bvec, meq = 0),
    error = function(e) NULL
  )
  if (is.null(qp)) {
    return(NULL)
  }

  w <- as.numeric(qp$solution)
  w[!is.finite(w)] <- 0
  w[w < 0] <- 0
  w[w > cap] <- cap
  if (sum(w) > 1) {
    w <- w / sum(w)
  }
  w
}

portfolio <- forecasts |>
  dplyr::arrange(month_end, asset_id) |>
  dplyr::group_by(month_end) |>
  dplyr::group_modify(function(.x, .y) {
    month_key <- .y$month_end[[1]]
    eligible <- .x |>
      dplyr::filter(eligible_flag) |>
      dplyr::mutate(score = as.numeric(.data[[col_name]]))

    if (nrow(eligible) == 0 || all(is.na(eligible$score))) {
      out <- .x |>
        dplyr::mutate(target_weight = 0, cash_weight = 1, reason = "no_eligible_assets")
      return(out)
    }

    mean_score <- mean(eligible$score, na.rm = TRUE)
    if (!is.finite(mean_score) || mean_score <= cash_threshold) {
      out <- .x |>
        dplyr::mutate(target_weight = 0, cash_weight = 1, reason = "cash_threshold_triggered")
      return(out)
    }

    if (all(eligible$score <= 0, na.rm = TRUE)) {
      out <- .x |>
        dplyr::mutate(target_weight = 0, cash_weight = 1, reason = "all_scores_negative")
      return(out)
    }

    asset_ids <- eligible$asset_id
    cov_month <- covariance_long |>
      dplyr::filter(month_end == month_key)
    sigma <- build_cov_matrix(cov_month, asset_ids, covariance_ridge)

    load_month <- factor_loadings |>
      dplyr::filter(month_end == month_key)
    b_mat <- build_factor_matrix(load_month, asset_ids)

    use_mvo <- !is.null(sigma) && all(is.finite(sigma))
    weights <- NULL
    if (use_mvo) {
      weights <- solve_mvo_weights(
        mu = eligible$score,
        sigma = sigma,
        b_mat = b_mat,
        cap = max_weight,
        risk_lambda = risk_aversion,
        factor_cap = factor_exposure_cap
      )
    }

    if (is.null(weights)) {
      weights <- score_weights(eligible$score, cap = max_weight, min_active = min_weight_active)
      reason <- "mvo_fallback"
    } else {
      reason <- "mvo_risk_on"
    }

    weights[weights < min_weight_active] <- 0
    if (sum(weights, na.rm = TRUE) > 0) {
      weights <- weights / sum(weights)
      weights <- cap_weights(weights, max_weight)
    }

    eligible$target_weight <- weights

    out <- .x |>
      dplyr::left_join(
        eligible |> dplyr::select(asset_id, target_weight),
        by = "asset_id"
      ) |>
      dplyr::mutate(
        target_weight = dplyr::coalesce(target_weight, 0),
        cash_weight = pmax(1 - sum(target_weight, na.rm = TRUE), 0),
        reason = reason
      )
    out
  }) |>
  dplyr::ungroup()

weights <- portfolio |>
  dplyr::select(month_end, asset_id, ticker, target_weight, cash_weight, reason)

rankings <- forecasts |>
  dplyr::mutate(month_end = as.Date(month_end), score = .data[[col_name]]) |>
  dplyr::group_by(month_end) |>
  dplyr::arrange(dplyr::desc(score), .by_group = TRUE) |>
  dplyr::mutate(rank = dplyr::row_number()) |>
  dplyr::ungroup() |>
  dplyr::select(month_end, asset_id, ticker, score, rank, eligible_flag)

safe_write_csv(weights, "output/weights/target_weights.csv")
safe_write_csv(rankings, "output/weights/asset_rankings.csv")
log_message(sprintf("Saved %s monthly weight rows", nrow(weights)))
