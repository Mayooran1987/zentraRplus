#' Daily Soil Water Balance Closure
#'
#' Computes a simple daily bucket-model soil water balance from precipitation,
#' reference evapotranspiration (ETo), and initial volumetric water content
#' (VWC), outputting daily storage, deep drainage, and updated VWC.
#'
#' @param precip Numeric vector of daily precipitation (mm).
#' @param eto Numeric vector of daily evapotranspiration (mm).
#' @param vwc_init Initial volumetric water content (fraction, e.g. 0.24).
#' @param fc Field capacity (fraction, e.g. 0.30).
#' @param pwp Permanent wilting point (fraction, e.g. 0.12).
#' @param root_depth_mm Effective root-zone depth in millimeters (default 500).
#' @return A \code{data.frame} with columns \code{day}, \code{precip_mm},
#'   \code{eto_mm}, \code{storage_mm}, \code{drainage_mm}, and \code{vwc}.
#' @examples
#' zcp_soil_water_balance(
#'   precip = c(0, 12, 5, 0, 0),
#'   eto = c(4, 3, 3.5, 4.2, 4.5),
#'   vwc_init = 0.24
#' )
#' @export
zcp_soil_water_balance <- function(precip, eto, vwc_init = 0.24,
                                   fc = 0.30, pwp = 0.12,
                                   root_depth_mm = 500) {
  precip <- as.numeric(precip)
  eto    <- as.numeric(eto)
  n      <- length(precip)
  if (length(eto) != n) {
    stop("'precip' and 'eto' must have the same length.", call. = FALSE)
  }

  s_max <- fc * root_depth_mm
  s_min <- pwp * root_depth_mm
  s_cur <- max(s_min, min(s_max, vwc_init * root_depth_mm))

  storage_mm  <- numeric(n)
  drainage_mm <- numeric(n)

  for (i in seq_len(n)) {
    s_new <- s_cur + precip[i] - eto[i]
    if (s_new > s_max) {
      drainage_mm[i] <- s_new - s_max
      s_new <- s_max
    } else if (s_new < s_min) {
      s_new <- s_min
    }
    storage_mm[i] <- s_new
    s_cur <- s_new
  }

  data.frame(
    day         = seq_len(n),
    precip_mm   = precip,
    eto_mm      = eto,
    storage_mm  = storage_mm,
    drainage_mm = drainage_mm,
    vwc         = storage_mm / root_depth_mm
  )
}

#' Estimate Field Capacity, Saturation & Wilting Point from Soil Moisture Time Series
#'
#' Estimates permanent wilting point (PWP), field capacity (FC), saturation,
#' and available water capacity (AWC) thresholds using quantiles over volumetric
#' water content (VWC) readings.
#'
#' @param vwc Numeric vector of volumetric water content (fraction).
#' @param fc_prob Quantile used to estimate field capacity (default 0.90).
#' @param pwp_prob Quantile used to estimate permanent wilting point (default 0.05).
#' @param sat_prob Quantile used to estimate saturation (default 0.99).
#' @return A list with elements \code{pwp}, \code{field_capacity},
#'   \code{saturation}, and \code{awc} (numeric).
#' @examples
#' zcp_estimate_field_capacity(c(0.22, 0.25, 0.28, 0.30, 0.31, 0.29, 0.27))
#' @export
zcp_estimate_field_capacity <- function(vwc,
                                        fc_prob = 0.90,
                                        pwp_prob = 0.05,
                                        sat_prob = 0.99) {
  vwc <- as.numeric(vwc)
  vwc <- vwc[is.finite(vwc)]
  if (length(vwc) == 0L) {
    return(list(
      pwp            = NA_real_,
      field_capacity = NA_real_,
      saturation     = NA_real_,
      awc            = NA_real_
    ))
  }

  pwp <- unname(stats::quantile(vwc, probs = pwp_prob, na.rm = TRUE))
  fc  <- unname(stats::quantile(vwc, probs = fc_prob, na.rm = TRUE))
  sat <- unname(stats::quantile(vwc, probs = sat_prob, na.rm = TRUE))

  list(
    pwp            = pwp,
    field_capacity = fc,
    saturation     = sat,
    awc            = max(0, fc - pwp)
  )
}

#' Estimate Wetting-Front Velocity Between Two Soil Depths
#'
#' Detects the first significant moisture increase at two sensor depths
#' (\code{z1} and \code{z2}) and computes the downward wetting-front velocity.
#'
#' @param data A \code{data.frame} containing timestamp, depth, and VWC columns.
#' @param time_col Name of the timestamp column (default \code{"timestamp_utc"}).
#' @param depth_col Name of the depth column in cm (default \code{"depth_cm"}).
#' @param value_col Name of the soil moisture column (default \code{"value"}).
#' @param z1 Upper sensor depth in cm (default 10).
#' @param z2 Lower sensor depth in cm (default 30).
#' @return A list with \code{t1}, \code{t2}, \code{lag_hr}, \code{dz_cm}, and
#'   \code{velocity_cm_hr}.
#' @examples
#' ts <- seq.POSIXt(
#'   as.POSIXct("2026-06-01 00:00:00", tz = "UTC"),
#'   by = "1 hour", length.out = 6
#' )
#' df <- data.frame(
#'   timestamp_utc = rep(ts, 2),
#'   depth_cm = rep(c(10, 30), each = 6),
#'   value = c(0.20, 0.21, 0.34, 0.35, 0.33, 0.31,
#'             0.20, 0.20, 0.21, 0.22, 0.33, 0.34)
#' )
#' zcp_wetting_front_velocity(df, z1 = 10, z2 = 30)
#' @export
zcp_wetting_front_velocity <- function(data,
                                       time_col = "timestamp_utc",
                                       depth_col = "depth_cm",
                                       value_col = "value",
                                       z1 = 10,
                                       z2 = 30) {
  d1 <- data[data[[depth_col]] == z1, , drop = FALSE]
  d2 <- data[data[[depth_col]] == z2, , drop = FALSE]
  if (nrow(d1) < 2L || nrow(d2) < 2L) {
    return(list(t1 = NA, t2 = NA, lag_hr = NA_real_,
                dz_cm = z2 - z1, velocity_cm_hr = NA_real_))
  }

  d1 <- d1[order(d1[[time_col]]), , drop = FALSE]
  d2 <- d2[order(d2[[time_col]]), , drop = FALSE]

  i1 <- which.max(diff(as.numeric(d1[[value_col]]))) + 1L
  i2 <- which.max(diff(as.numeric(d2[[value_col]]))) + 1L

  t1 <- d1[[time_col]][i1]
  t2 <- d2[[time_col]][i2]
  lag_hr <- as.numeric(difftime(t2, t1, units = "hours"))
  dz_cm <- as.numeric(z2 - z1)
  vel <- if (is.finite(lag_hr) && lag_hr > 0) dz_cm / lag_hr else NA_real_

  list(
    t1             = t1,
    t2             = t2,
    lag_hr         = lag_hr,
    dz_cm          = dz_cm,
    velocity_cm_hr = vel
  )
}

#' Compute Root-Zone Soil Water Depletion & Irrigation Trigger
#'
#' Calculates total available water (TAW), readily available water (RAW),
#' root-zone depletion (mm), and an irrigation flag based on volumetric water
#' content (VWC), field capacity, permanent wilting point, root depth, and
#' management allowed depletion (MAD).
#'
#' @param vwc Numeric vector of volumetric water content (fraction, e.g. 0.22).
#' @param fc Field capacity (fraction, e.g. 0.30).
#' @param pwp Permanent wilting point (fraction, e.g. 0.12).
#' @param root_depth_mm Effective root-zone depth in millimeters (default 500).
#' @param mad_frac Management allowed depletion fraction (0-1, default 0.5).
#' @return A \code{data.frame} with columns \code{vwc}, \code{taw_mm},
#'   \code{raw_mm}, \code{depletion_mm}, and \code{irrigate} (logical).
#' @examples
#' zcp_root_zone_depletion(
#'   c(0.30, 0.15),
#'   fc = 0.30, pwp = 0.12,
#'   root_depth_mm = 500, mad_frac = 0.5
#' )
#' @export
zcp_root_zone_depletion <- function(vwc, fc = 0.30, pwp = 0.12,
                                    root_depth_mm = 500, mad_frac = 0.5) {
  vwc <- as.numeric(vwc)
  taw_mm <- (fc - pwp) * root_depth_mm
  raw_mm <- taw_mm * mad_frac
  depletion_mm <- pmax(0, (fc - vwc) * root_depth_mm)
  irrigate <- depletion_mm > raw_mm

  data.frame(
    vwc          = vwc,
    taw_mm       = taw_mm,
    raw_mm       = raw_mm,
    depletion_mm = depletion_mm,
    irrigate     = irrigate
  )
}

#' Estimate Soil Thermal Diffusivity (Amplitude Ratio Method)
#'
#' Estimates apparent soil thermal diffusivity (\eqn{m^2/s}) from the diurnal
#' temperature amplitude ratio between two soil depths (\code{z1} and \code{z2}).
#'
#' @param amp1 Diurnal temperature amplitude at upper depth \code{z1} (C).
#' @param amp2 Diurnal temperature amplitude at lower depth \code{z2} (C).
#' @param z1 Upper sensor depth in meters (default 0.10).
#' @param z2 Lower sensor depth in meters (default 0.30).
#' @param period_sec Oscillation period in seconds (default 86400 for 24 h).
#' @return Numeric value of soil thermal diffusivity in \eqn{m^2/s}.
#' @examples
#' zcp_thermal_diffusivity(amp1 = 4.5, amp2 = 1.2, z1 = 0.10, z2 = 0.30)
#' @export
zcp_thermal_diffusivity <- function(amp1, amp2, z1 = 0.10, z2 = 0.30,
                                    period_sec = 86400) {
  if (!is.finite(amp1) || !is.finite(amp2) || amp1 <= 0 || amp2 <= 0 ||
      amp2 >= amp1 || z2 <= z1) {
    return(NA_real_)
  }
  omega <- 2 * pi / period_sec
  dz <- z2 - z1
  (omega * dz^2) / (2 * (log(amp1 / amp2))^2)
}
