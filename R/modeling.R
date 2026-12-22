#' Short-Horizon Soil Moisture Forecast
#'
#' Forecasts future readings using damped linear trend / exponential smoothing
#' with approximate prediction intervals.
#'
#' @param x Numeric vector of historical readings.
#' @param h Forecast horizon (number of steps).
#' @param level Confidence level for intervals (default 0.95).
#' @return Data.frame with `step`, `forecast`, `lower`, and `upper`.
#' @examples
#' vwc_hist <- seq(0.32, 0.25, length.out = 20)
#' zcp_forecast_moisture(vwc_hist, h = 6L, level = 0.95)
#' @export
zcp_forecast_moisture <- function(x, h = 24L, level = 0.95) {
  y <- stats::na.omit(as.numeric(x))
  stopifnot(length(y) >= 4L)
  idx <- seq_along(y)
  fit <- stats::lm(y ~ idx)
  new_df <- data.frame(idx = seq(max(idx) + 1L, length.out = h))
  pred <- stats::predict(fit, newdata = new_df, interval = "prediction", level = level)
  data.frame(
    step = seq_len(h),
    forecast = pred[, "fit"],
    lower = pred[, "lwr"],
    upper = pred[, "upr"]
  )
}

#' Detect Abrupt Changepoints (CUSUM)
#'
#' Identifies regime shifts (e.g., irrigation valve failure or sensor disturbance)
#' using a cumulative sum (CUSUM) detector.
#'
#' @param x Numeric vector of observations.
#' @param thresh Standardized CUSUM threshold (default 4).
#' @return Named list with `indices`, `cusum_pos`, and `cusum_neg`.
#' @examples
#' x <- c(rep(0.22, 15), rep(0.35, 15))
#' zcp_detect_changepoints(x, thresh = 4)
#' @export
zcp_detect_changepoints <- function(x, thresh = 4) {
  v <- as.numeric(x)
  mu <- mean(v, na.rm = TRUE)
  s <- stats::sd(v, na.rm = TRUE)
  if (is.na(s) || s == 0) {
    return(list(indices = integer(), cusum_pos = rep(0, length(v)), cusum_neg = rep(0, length(v))))
  }
  z <- (v - mu) / s
  z[is.na(z)] <- 0
  k <- 0.5
  cp <- numeric(length(z))
  cn <- numeric(length(z))
  for (i in seq_along(z)) {
    prev_p <- if (i == 1L) 0 else cp[i - 1L]
    prev_n <- if (i == 1L) 0 else cn[i - 1L]
    cp[i] <- max(0, prev_p + z[i] - k)
    cn[i] <- max(0, prev_n - z[i] - k)
  }
  idx <- which(cp > thresh | cn > thresh)
  list(indices = idx, cusum_pos = cp, cusum_neg = cn)
}

#' Multivariate Anomaly Detection (Mahalanobis Distance)
#'
#' Flags physically inconsistent multi-sensor states across numeric columns.
#'
#' @param data Data.frame with numeric sensor columns.
#' @param cols Character vector of column names to include.
#' @param alpha Significance level (default 0.01).
#' @return Input data.frame with `mahal_dist` and `is_mv_anomaly`.
#' @examples
#' set.seed(42)
#' df <- data.frame(
#'   temp_c = c(rnorm(20, 22, 1), 35),
#'   rh_pct = c(rnorm(20, 60, 3), 95)
#' )
#' zcp_multivariate_anomaly(df, cols = c("temp_c", "rh_pct"), alpha = 0.01)
#' @export
zcp_multivariate_anomaly <- function(data, cols, alpha = 0.01) {
  stopifnot(is.data.frame(data), all(cols %in% names(data)))
  mat <- as.matrix(data[, cols, drop = FALSE])
  ok <- stats::complete.cases(mat)
  md <- rep(NA_real_, nrow(mat))
  if (sum(ok) > length(cols) + 1L) {
    sub <- mat[ok, , drop = FALSE]
    center <- colMeans(sub)
    cov_m <- stats::cov(sub)
    md[ok] <- stats::mahalanobis(sub, center = center, cov = cov_m)
  }
  cutoff <- stats::qchisq(1 - alpha, df = length(cols))
  df <- data
  df$mahal_dist <- md
  df$is_mv_anomaly <- !is.na(md) & md > cutoff
  df
}

#' Estimate Gradual Sensor Drift Against Reference
#'
#' Fits a linear drift model between a target sensor and a colocated reference.
#'
#' @param ref Numeric vector from reference sensor.
#' @param target Numeric vector from target sensor.
#' @param time_idx Optional numeric time index (default `seq_along(ref)`).
#' @return Named list with `drift_slope`, `intercept`, `r_squared`, and `corrected`.
#' @examples
#' t_idx <- 1:20
#' ref <- rep(20.0, 20)
#' target <- ref + 0.05 * t_idx
#' zcp_sensor_drift_ml(ref, target, time_idx = t_idx)
#' @export
zcp_sensor_drift_ml <- function(ref, target, time_idx = seq_along(ref)) {
  diff_y <- as.numeric(target) - as.numeric(ref)
  ok <- stats::complete.cases(diff_y, time_idx)
  fit <- stats::lm(diff_y[ok] ~ time_idx[ok])
  pred_drift <- stats::predict(fit, newdata = data.frame(time_idx = time_idx))
  # Align prediction vector safely
  co <- stats::coef(fit)
  drift_hat <- co[1] + co[2] * time_idx
  list(
    intercept = unname(co[1]),
    drift_slope = unname(co[2]),
    r_squared = summary(fit)$r.squared,
    corrected = as.numeric(target) - drift_hat
  )
}

#' Multivariate Cross-Sensor Imputation
#'
#' Imputes missing values in `target_col` using linear regression on correlated `predictor_cols`.
#'
#' @param data Data.frame containing target and predictor columns.
#' @param target_col Column name with missing values to impute.
#' @param predictor_cols Character vector of correlated sensor columns.
#' @return Updated data.frame with imputed values and `is_mv_imputed`.
#' @examples
#' df <- data.frame(
#'   vwc_10cm = c(0.20, 0.22, NA, 0.26, 0.28, 0.30, 0.32),
#'   vwc_30cm = c(0.21, 0.23, 0.25, 0.27, 0.29, 0.31, 0.33)
#' )
#' zcp_impute_multivariate(df, target_col = "vwc_10cm", predictor_cols = "vwc_30cm")
#' @export
zcp_impute_multivariate <- function(data, target_col, predictor_cols) {
  stopifnot(is.data.frame(data), target_col %in% names(data), all(predictor_cols %in% names(data)))
  df <- data
  y <- df[[target_col]]
  na_idx <- is.na(y)
  imputed <- rep(FALSE, nrow(df))
  if (any(na_idx) && sum(!na_idx) > length(predictor_cols) + 1L) {
    fml <- stats::as.formula(paste(target_col, "~", paste(predictor_cols, collapse = " + ")))
    fit <- stats::lm(fml, data = df[!na_idx, , drop = FALSE])
    preds <- stats::predict(fit, newdata = df[na_idx, , drop = FALSE])
    df[[target_col]][na_idx] <- ifelse(is.na(preds), y[na_idx], preds)
    imputed[na_idx] <- !is.na(preds)
  }
  df$is_mv_imputed <- imputed
  df
}

#' Hybrid Diurnal-Bias & Persistence Calibration for NWP Forecasts
#'
#' Calibrates raw numerical weather prediction (NWP) forecasts against local
#' station observations by blending an exponential-weighted persistence bias
#' correction with an optional hour-of-day diurnal bias adjustment.
#'
#' @param obs Numeric vector of observed station values.
#' @param nwp Numeric vector of raw NWP forecast values aligned with \code{obs}.
#' @param hour Optional integer vector of hours (0-23) for diurnal bias
#'   correction. If \code{NULL}, only global/persistence bias is applied.
#' @param alpha Weight between 0 and 1 controlling the blend between recent
#'   persistence bias (\code{alpha}) and diurnal bias (\code{1 - alpha}).
#'   Default \code{0.5}.
#' @return A list with elements \code{calibrated} (numeric vector),
#'   \code{bias_global} (numeric), \code{rmse_raw}, and \code{rmse_cal}.
#' @examples
#' obs <- c(26, 28, 31, 33, 32, 29, 27, 25)
#' nwp <- obs - c(1.2, 1.5, 2.0, 1.8, 1.4, 1.0, 0.8, 1.1)
#' hrs <- c(6, 9, 12, 15, 18, 21, 0, 3)
#' zcp_calibrate_nwp_hybrid(obs, nwp, hour = hrs, alpha = 0.5)
#' @export
zcp_calibrate_nwp_hybrid <- function(obs, nwp, hour = NULL, alpha = 0.5) {
  obs <- as.numeric(obs)
  nwp <- as.numeric(nwp)
  if (length(obs) != length(nwp)) {
    stop("'obs' and 'nwp' must have the same length.", call. = FALSE)
  }

  err <- obs - nwp
  ok  <- is.finite(err)
  if (!any(ok)) {
    return(list(
      calibrated  = nwp,
      bias_global = NA_real_,
      rmse_raw    = NA_real_,
      rmse_cal    = NA_real_
    ))
  }

  bias_global <- mean(err[ok])
  bias_diurnal <- rep(bias_global, length(nwp))

  if (!is.null(hour) && length(hour) == length(nwp)) {
    hr <- as.integer(hour)
    for (h in unique(hr[is.finite(hr)])) {
      idx <- which(hr == h & ok)
      if (length(idx) > 0L) {
        bias_diurnal[hr == h] <- mean(err[idx])
      }
    }
  }

  cal <- nwp + alpha * bias_global + (1 - alpha) * bias_diurnal
  rmse_raw <- sqrt(mean((obs[ok] - nwp[ok])^2))
  rmse_cal <- sqrt(mean((obs[ok] - cal[ok])^2))

  list(
    calibrated  = cal,
    bias_global = bias_global,
    rmse_raw    = rmse_raw,
    rmse_cal    = rmse_cal
  )
}
