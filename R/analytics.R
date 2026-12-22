#' Smart Temporal Aggregation
#'
#' @param data A data.frame with timestamp and value columns.
#' @param time_col Name of POSIXct timestamp column.
#' @param value_col Name of numeric value column.
#' @param interval One of `"hour"`, `"day"`, `"week"`, `"month"`.
#' @param fun Aggregation function (`"mean"`, `"sum"`, `"min"`, `"max"`, `"median"`).
#' @return Aggregated data.frame.
#' @examples
#' df <- data.frame(
#'   timestamp_utc = seq.POSIXt(
#'     as.POSIXct("2026-06-01 00:00:00", tz = "UTC"),
#'     by = "30 min", length.out = 96
#'   ),
#'   value = round(20 + 5 * sin(seq(0, 4 * pi, length.out = 96)), 2)
#' )
#' zcp_aggregate(df, interval = "day", fun = "mean")
#' @export
zcp_aggregate <- function(data, time_col = "timestamp_utc", value_col = "value",
                          interval = c("hour", "day", "week", "month"),
                          fun = c("mean", "sum", "min", "max", "median")) {
  interval <- match.arg(interval)
  fun <- match.arg(fun)
  stopifnot(is.data.frame(data), time_col %in% names(data), value_col %in% names(data))
  ts <- as.POSIXct(data[[time_col]], tz = "UTC")
  grp <- switch(interval,
                hour = format(ts, "%Y-%m-%d %H:00:00"),
                day = format(ts, "%Y-%m-%d"),
                week = format(ts, "%Y-W%V"),
                month = format(ts, "%Y-%m")
  )
  agg_fn <- match.fun(fun)
  res <- stats::aggregate(data[[value_col]], by = list(period = grp), FUN = agg_fn, na.rm = TRUE)
  names(res)[2] <- value_col
  res
}

#' Soil Profile Depth Integration
#'
#' Computes depth-weighted average moisture or temperature from multi-depth readings.
#'
#' @param data Data.frame with depth and value columns.
#' @param depth_col Numeric depth column (e.g., cm).
#' @param value_col Numeric value column (e.g., volumetric water content).
#' @param group_cols Optional grouping columns (e.g., timestamp or device).
#' @return Data.frame with `weighted_mean` and `total_depth`.
#' @examples
#' soil_df <- data.frame(
#'   date = rep(c("2026-06-01", "2026-06-02"), each = 3),
#'   depth_cm = rep(c(10, 30, 60), times = 2),
#'   value = c(0.28, 0.31, 0.34, 0.25, 0.29, 0.33)
#' )
#' zcp_integrate_profile(soil_df, group_cols = "date")
#' @export
zcp_integrate_profile <- function(data, depth_col = "depth_cm", value_col = "value",
                                  group_cols = NULL) {
  stopifnot(is.data.frame(data), depth_col %in% names(data), value_col %in% names(data))
  calc_one <- function(d) {
    d <- d[order(d[[depth_col]]), , drop = FALSE]
    z <- as.numeric(d[[depth_col]])
    v <- as.numeric(d[[value_col]])
    if (length(z) == 1L) {
      return(data.frame(weighted_mean = v[1], total_depth = z[1]))
    }
    dz <- diff(z)
    v_mid <- (v[-1] + v[-length(v)]) / 2
    data.frame(
      weighted_mean = sum(v_mid * dz, na.rm = TRUE) / sum(dz, na.rm = TRUE),
      total_depth = max(z, na.rm = TRUE) - min(z, na.rm = TRUE)
    )
  }
  if (is.null(group_cols)) return(calc_one(data))
  sp <- split(data, data[group_cols], drop = TRUE)
  out <- do.call(rbind, lapply(names(sp), function(nm) {
    res <- calc_one(sp[[nm]])
    cbind(sp[[nm]][1, group_cols, drop = FALSE], res, row.names = NULL)
  }))
  out
}

#' Calculate Agronomic & Environmental Indices
#'
#' Computes VPD (kPa), dew point (C), GDD, and optional Hargreaves ET0 (mm/day).
#'
#' @param temp_c Air temperature in Celsius.
#' @param rh_pct Relative humidity in percent (0-100).
#' @param t_base Base temperature for GDD (default 10 C).
#' @param t_min Optional daily minimum temperature for GDD/ET0.
#' @param t_max Optional daily maximum temperature for GDD/ET0.
#' @return A data.frame containing `vpd_kpa`, `dew_point_c`, and `gdd`.
#' @examples
#' zcp_calc_indices(
#'   temp_c = c(22, 26, 30),
#'   rh_pct = c(65, 50, 40),
#'   t_base = 10,
#'   t_min = c(16, 18, 21),
#'   t_max = c(28, 32, 35)
#' )
#' @export
zcp_calc_indices <- function(temp_c, rh_pct, t_base = 10, t_min = temp_c, t_max = temp_c) {
  es <- 0.6108 * exp((17.27 * temp_c) / (temp_c + 237.3))
  ea <- es * (rh_pct / 100)
  vpd <- pmax(0, es - ea)
  gamma <- log(pmax(1e-6, rh_pct / 100)) + (17.27 * temp_c) / (237.3 + temp_c)
  dew_point <- (237.3 * gamma) / (17.27 - gamma)
  gdd <- pmax(0, ((t_max + t_min) / 2) - t_base)
  data.frame(vpd_kpa = vpd, dew_point_c = dew_point, gdd = gdd)
}

#' Rolling Anomaly & Extreme Event Detection
#'
#' @param data A data.frame containing readings.
#' @param value_col Numeric value column.
#' @param z_thresh Absolute z-score threshold to flag anomalies.
#' @return Input data.frame with `z_score` and `is_anomaly` columns.
#' @examples
#' df <- data.frame(value = c(20, 21, 19, 20, 22, 21, 20, 19, 21, 55, 20, 21))
#' zcp_detect_anomalies(df, z_thresh = 2.5)
#' @export
zcp_detect_anomalies <- function(data, value_col = "value", z_thresh = 3) {
  stopifnot(is.data.frame(data), value_col %in% names(data))
  df <- data
  x <- as.numeric(df[[value_col]])
  mu <- mean(x, na.rm = TRUE)
  s <- stats::sd(x, na.rm = TRUE)
  z <- if (is.na(s) || s == 0) rep(0, length(x)) else (x - mu) / s
  df$z_score <- z
  df$is_anomaly <- !is.na(z) & abs(z) >= z_thresh
  df
}

#' Compare Two Devices or Sensors
#'
#' @param x Numeric vector from reference sensor.
#' @param y Numeric vector from comparison sensor.
#' @return Named list with `n`, `correlation`, `bias`, and `rmse`.
#' @examples
#' ref <- c(20.1, 21.5, 22.0, 23.4, 24.1)
#' cmp <- c(20.3, 21.6, 22.4, 23.5, 24.5)
#' zcp_compare_devices(ref, cmp)
#' @export
zcp_compare_devices <- function(x, y) {
  ok <- stats::complete.cases(x, y)
  x <- as.numeric(x[ok])
  y <- as.numeric(y[ok])
  if (length(x) < 2L) {
    return(list(n = length(x), correlation = NA_real_, bias = NA_real_, rmse = NA_real_))
  }
  list(
    n = length(x),
    correlation = stats::cor(x, y),
    bias = mean(y - x),
    rmse = sqrt(mean((y - x)^2))
  )
}

#' Compute NOAA Rothfusz Heat Index (Celsius)
#'
#' Calculates the apparent "feels-like" temperature from air temperature (C)
#' and relative humidity (%) using the Steadman/Rothfusz regression equation.
#'
#' @param temp_c Numeric vector of air temperature in degrees Celsius.
#' @param rh Numeric vector of relative humidity in percent (0-100).
#' @return Numeric vector of heat index values in degrees Celsius.
#' @examples
#' zcp_heat_index(temp_c = c(24, 30, 35), rh = c(60, 70, 65))
#' @export
zcp_heat_index <- function(temp_c, rh) {
  temp_c <- as.numeric(temp_c)
  rh     <- as.numeric(rh)
  out    <- rep(NA_real_, length(temp_c))
  ok     <- !is.na(temp_c) & !is.na(rh)
  if (!any(ok)) return(out)

  t_f <- temp_c[ok] * 9 / 5 + 32
  r   <- rh[ok]
  hi_f <- 0.5 * (t_f + 61.0 + ((t_f - 68.0) * 1.2) + (r * 0.094))

  high <- hi_f >= 80
  if (any(high)) {
    tf_h <- t_f[high]
    r_h  <- r[high]
    hi_h <- -42.379 + 2.04901523 * tf_h + 10.14333127 * r_h -
      0.22475541 * tf_h * r_h - 0.00683783 * tf_h^2 -
      0.05481717 * r_h^2 + 0.00122874 * tf_h^2 * r_h +
      0.00085282 * tf_h * r_h^2 - 0.00000199 * tf_h^2 * r_h^2

    adj_low  <- r_h < 13 & tf_h >= 80 & tf_h <= 112
    hi_h[adj_low] <- hi_h[adj_low] -
      ((13 - r_h[adj_low]) / 4) * sqrt((17 - abs(tf_h[adj_low] - 95)) / 17)

    adj_high <- r_h > 85 & tf_h >= 80 & tf_h <= 87
    hi_h[adj_high] <- hi_h[adj_high] +
      ((r_h[adj_high] - 85) / 10) * ((87 - tf_h[adj_high]) / 5)

    hi_f[high] <- hi_h
  }

  out[ok] <- (hi_f - 32) * 5 / 9
  out
}

#' Classify WHO UV Index Risk Band
#'
#' @param uv Numeric vector of UV index values.
#' @return Character vector of WHO risk categories.
#' @examples
#' zcp_classify_uv(c(1.5, 4.2, 7.2, 9.5, 11.8))
#' @export
zcp_classify_uv <- function(uv) {
  uv <- as.numeric(uv)
  ifelse(is.na(uv), NA_character_,
         ifelse(uv < 3, "Low",
                ifelse(uv < 6, "Moderate",
                       ifelse(uv < 8, "High",
                              ifelse(uv < 11, "Very High", "Extreme")))))
}

#' Classify US EPA AQI Risk Band
#'
#' @param aqi Numeric vector of Air Quality Index values.
#' @return Character vector of US EPA AQI categories.
#' @examples
#' zcp_classify_aqi(c(32, 78, 125, 165, 220, 315))
#' @export
zcp_classify_aqi <- function(aqi) {
  aqi <- as.numeric(aqi)
  ifelse(is.na(aqi), NA_character_,
         ifelse(aqi <= 50, "Good",
                ifelse(aqi <= 100, "Moderate",
                       ifelse(aqi <= 150, "Unhealthy for Sensitive Groups",
                              ifelse(aqi <= 200, "Unhealthy",
                                     ifelse(aqi <= 300, "Very Unhealthy", "Hazardous"))))))
}

#' Estimate Return Levels Using a Gumbel Extreme-Value Fit
#'
#' Fits a Gumbel (Type I extreme value) distribution via method of moments to
#' block maxima (e.g., daily or monthly peak rainfall or wind gusts) and
#' estimates return levels for specified return periods.
#'
#' @param maxima Numeric vector of block maxima (non-NA finite values).
#' @param return_periods Numeric vector of return periods in the same block
#'   units as \code{maxima} (default \code{c(2, 5, 10, 25, 50, 100)}).
#' @return A \code{data.frame} with columns \code{return_period},
#'   \code{exceedance_prob}, and \code{return_level}.
#' @examples
#' set.seed(42)
#' peaks <- c(28, 34, 41, 19, 52, 37, 45, 29, 61, 33, 48, 39)
#' zcp_return_levels(peaks, return_periods = c(2, 5, 10, 25))
#' @export
zcp_return_levels <- function(maxima,
                              return_periods = c(2, 5, 10, 25, 50, 100)) {
  x <- as.numeric(maxima)
  x <- x[is.finite(x)]
  rp <- as.numeric(return_periods)

  if (length(x) < 2L || stats::sd(x) == 0) {
    return(data.frame(
      return_period   = rp,
      exceedance_prob = 1 / rp,
      return_level    = rep(NA_real_, length(rp))
    ))
  }

  # Method of moments for Gumbel distribution
  euler_gamma <- 0.5772156649
  scale <- stats::sd(x) * sqrt(6) / pi
  loc   <- mean(x) - euler_gamma * scale

  p <- 1 - 1 / rp
  rl <- loc - scale * log(-log(p))

  data.frame(
    return_period   = rp,
    exceedance_prob = 1 / rp,
    return_level    = rl
  )
}
