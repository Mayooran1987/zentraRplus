#' Check Threshold Alerts
#'
#' Evaluates latest sensor reading against min/max thresholds.
#'
#' @param data Data.frame with sensor readings.
#' @param value_col Numeric value column.
#' @param min_thresh Optional lower alert threshold.
#' @param max_thresh Optional upper alert threshold.
#' @return A list with `triggered` (logical) and `message` (character).
#' @examples
#' df <- data.frame(value = c(0.24, 0.21, 0.14))
#' zcp_check_alerts(df, min_thresh = 0.18, max_thresh = 0.45)
#' @export
zcp_check_alerts <- function(data, value_col = "value", min_thresh = NULL, max_thresh = NULL) {
  stopifnot(is.data.frame(data), value_col %in% names(data))
  val <- utils::tail(stats::na.omit(as.numeric(data[[value_col]])), 1)
  if (length(val) == 0L) {
    return(list(triggered = FALSE, message = "No non-NA values to evaluate."))
  }
  msgs <- character()
  if (!is.null(min_thresh) && val < min_thresh) {
    msgs <- c(msgs, sprintf("Value %.3f below min threshold %.3f", val, min_thresh))
  }
  if (!is.null(max_thresh) && val > max_thresh) {
    msgs <- c(msgs, sprintf("Value %.3f above max threshold %.3f", val, max_thresh))
  }
  list(triggered = length(msgs) > 0L, message = paste(msgs, collapse = "; "))
}

#' Generate Retry-Safe Sync Scheduler Script
#'
#' Generates a cron line or shell script wrapping `zentraR::zc_sync()`.
#'
#' @param store_path Local store directory or RDS path.
#' @param schedule Cron schedule expression (default hourly).
#' @return Character string containing the cron command.
#' @examples
#' zcp_schedule_sync(store_path = "zentra_data.rds", schedule = "0 * * * *")
#' @export
zcp_schedule_sync <- function(store_path = "zentra_data.rds", schedule = "0 * * * *") {
  sprintf(
    '%s Rscript -e "zentraR::zc_sync(store = \'%s\')" >> zentra_sync.log 2>&1',
    schedule, store_path
  )
}

#' Strip ANSI Escape Codes from Error Messages
#'
#' @param e A condition/error object or character string.
#' @return Cleaned character string without ANSI color or hyperlink codes.
#' @examples
#' zcp_clean_error("\033[31mError 429: Rate limit\033[0m")
#' @export
zcp_clean_error <- function(e) {
  msg <- if (inherits(e, "condition")) conditionMessage(e) else as.character(e)
  gsub("\033\\[[0-9;]*[mK]|\033\\]8;;.*?\033\\\\", "", msg)
}

#' Fetch Live Precipitation Radar Frames (RainViewer API)
#'
#' Retrieves observed and nowcast tile frame metadata from the public
#' RainViewer weather-maps API (no API key required).
#'
#' @return A list with \code{host} URL and \code{frames} data.frame
#'   (\code{time}, \code{path}, \code{type}), or \code{NULL} on failure.
#' @examples
#' \dontrun{
#' radar <- zcp_fetch_radar_frames()
#' head(radar$frames)
#' }
#' @export
zcp_fetch_radar_frames <- function() {
  if (!requireNamespace("httr2", quietly = TRUE) ||
      !requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Packages 'httr2' and 'jsonlite' are required for zcp_fetch_radar_frames().")
  }
  tryCatch({
    req  <- httr2::request("https://api.rainviewer.com/public/weather-maps.json") |>
      httr2::req_timeout(6)
    resp <- httr2::req_perform(req)
    dat  <- jsonlite::fromJSON(httr2::resp_body_string(resp))
    rows <- list()
    if (!is.null(dat$radar$past) && nrow(dat$radar$past) > 0L) {
      rows[[length(rows) + 1L]] <- data.frame(
        time = dat$radar$past$time,
        path = dat$radar$past$path,
        type = "Observed",
        stringsAsFactors = FALSE
      )
    }
    if (!is.null(dat$radar$nowcast) && nrow(dat$radar$nowcast) > 0L) {
      rows[[length(rows) + 1L]] <- data.frame(
        time = dat$radar$nowcast$time,
        path = dat$radar$nowcast$path,
        type = "Forecast",
        stringsAsFactors = FALSE
      )
    }
    if (length(rows) == 0L) return(NULL)
    list(host = dat$host, frames = do.call(rbind, rows))
  }, error = function(e) NULL)
}

#' Evaluate Station Weather Alerts & Advisories
#'
#' Computes structured alerts for Heat Effect, Rain, UV, Fog/Dew-Point Spread,
#' Wind/Gusts, Lightning, and Soil Moisture from station readings.
#'
#' @param temp Air temperature (Celsius).
#' @param rh Relative humidity (%).
#' @param solar Solar radiation (W/m^2).
#' @param wind_spd Wind speed (m/s).
#' @param gust_spd Wind gust speed (m/s).
#' @param precip_3h 3-hour precipitation total or max (mm).
#' @param press_chg_3h 3-hour barometric pressure change (kPa).
#' @param strikes_1h Lightning strike count in the last hour.
#' @param vwc_10cm Root-zone (10 cm) volumetric water content (fraction or %).
#' @param uv Optional UV index (estimated from \code{solar / 95} if \code{NULL}).
#' @return A data.frame with columns \code{category}, \code{level},
#'   \code{severity}, and \code{message}.
#' @examples
#' zcp_evaluate_alerts(temp = 33.5, rh = 72, solar = 650, wind_spd = 3.2,
#'                     gust_spd = 5.1, precip_3h = 0, vwc_10cm = 0.16)
#' @export
zcp_evaluate_alerts <- function(temp = NA_real_, rh = NA_real_, solar = NA_real_,
                                wind_spd = NA_real_, gust_spd = NA_real_,
                                precip_3h = NA_real_, press_chg_3h = NA_real_,
                                strikes_1h = NA_real_, vwc_10cm = NA_real_,
                                uv = NULL) {
  fl <- zcp_heat_index(temp, rh)
  vwc_f <- if (!is.na(vwc_10cm) && vwc_10cm > 1.5) vwc_10cm / 100 else vwc_10cm

  dew_pt <- if (!is.na(temp) && !is.na(rh) && rh > 0) {
    a <- 17.27; b <- 237.7
    alpha <- ((a * temp) / (b + temp)) + log(rh / 100)
    (b * alpha) / (a - alpha)
  } else NA_real_
  dp_spread <- if (!is.na(temp) && !is.na(dew_pt)) temp - dew_pt else NA_real_

  uv_val <- if (!is.null(uv) && !is.na(uv)) as.numeric(uv)
  else if (!is.na(solar)) round(solar / 95, 1) else NA_real_

  row <- function(cat, lvl, sev, msg) {
    data.frame(category = cat, level = lvl, severity = sev, message = msg,
               stringsAsFactors = FALSE)
  }

  r_heat <- if (!is.na(fl) && fl >= 40) {
    row("Heat Effect", "Danger", "high", sprintf("Feels like %.1f C. Avoid strenuous outdoor work.", fl))
  } else if (!is.na(fl) && fl >= 35) {
    row("Heat Effect", "Caution", "warn", sprintf("Feels like %.1f C. Stay hydrated and take shade breaks.", fl))
  } else if (!is.na(fl)) {
    row("Heat Effect", "Normal", "ok", sprintf("Feels like %.1f C (Temp %.1f C, RH %.0f%%).", fl, temp, rh))
  } else row("Heat Effect", "Unknown", "info", "Awaiting Temp & RH readings.")

  r_rain <- if (!is.na(precip_3h) && precip_3h >= 5.0) {
    row("Rain Alert", "Heavy", "high", sprintf("Recorded %.1f mm rain in last 3h.", precip_3h))
  } else if (!is.na(precip_3h) && precip_3h > 0.1) {
    row("Rain Alert", "Active", "warn", sprintf("Light rain detected (%.1f mm in last 3h).", precip_3h))
  } else if (!is.na(press_chg_3h) && press_chg_3h <= -1.2 && !is.na(rh) && rh >= 82) {
    row("Rain Alert", "Watch", "info", sprintf("Pressure falling (%+.1f kPa/3h) with %.0f%% RH.", press_chg_3h, rh))
  } else row("Rain Alert", "Clear", "ok", "No rainfall recorded in the last 3 hours.")

  r_uv <- if (!is.na(uv_val) && uv_val >= 8) {
    row("UV Alert", "Very High", "high", sprintf("UV %.1f - Avoid midday sun (10 AM-4 PM).", uv_val))
  } else if (!is.na(uv_val) && uv_val >= 6) {
    row("UV Alert", "High", "warn", sprintf("UV %.1f - Reduce direct sun exposure; wear SPF 30+.", uv_val))
  } else if (!is.na(uv_val) && uv_val >= 3) {
    row("UV Alert", "Moderate", "info", sprintf("UV %.1f - Sunglasses and shade recommended near midday.", uv_val))
  } else row("UV Alert", "Low", "ok", sprintf("UV %.1f - Low UV radiation right now.", if (is.na(uv_val)) 0 else uv_val))

  r_fog <- if (!is.na(rh) && rh >= 95 && !is.na(dp_spread) && dp_spread <= 1.2 && (is.na(wind_spd) || wind_spd < 3)) {
    row("Fog Alert", "Likely", "high", sprintf("RH %.0f%%, Dew Point %.1f C (spread %.1f C).", rh, dew_pt, dp_spread))
  } else if (!is.na(rh) && rh >= 90 && !is.na(dp_spread) && dp_spread <= 2.2) {
    row("Fog Alert", "Watch", "warn", sprintf("High moisture (RH %.0f%%, spread %.1f C).", rh, dp_spread))
  } else row("Fog Alert", "Clear", "ok",
             if (!is.na(dew_pt)) sprintf("Dew Point %.1f C (spread %.1f C) - good visibility.", dew_pt, dp_spread)
             else "Normal visibility conditions.")

  r_wind <- if (!is.na(gust_spd) && gust_spd >= 12) {
    row("Wind Alert", "Strong", "high", sprintf("Strong gusts (%.1f m/s). Secure loose equipment.", gust_spd))
  } else if (!is.na(gust_spd) && gust_spd >= 8) {
    row("Wind Alert", "Breezy", "warn", sprintf("Moderate gusts (%.1f m/s).", gust_spd))
  } else row("Wind Alert", "Calm", "ok",
             if (!is.na(wind_spd)) sprintf("Gentle wind (%.1f m/s).", wind_spd) else "Calm wind conditions.")

  r_extra <- if (!is.na(strikes_1h) && strikes_1h > 0) {
    row("Lightning Alert", "Active", "high", sprintf("%.0f lightning strike(s) detected in last hour!", strikes_1h))
  } else if (!is.na(vwc_f) && vwc_f < 0.18) {
    row("Soil Dryness", "Dry", "warn", sprintf("10 cm soil is dry (%.3f m3/m3). Consider irrigation.", vwc_f))
  } else if (!is.na(vwc_f) && vwc_f >= 0.45) {
    row("Soil Saturation", "Wet", "info", sprintf("10 cm soil is saturated (%.3f m3/m3). Hold irrigation.", vwc_f))
  } else row("Lightning & Soil", "All Clear", "ok", "No nearby lightning; root-zone moisture normal.")

  rbind(r_heat, r_rain, r_uv, r_fog, r_wind, r_extra)
}

#' Generate Activity & Field Advisories
#'
#' Produces actionable recommendations for running/walking, field irrigation,
#' laundry/drying, commuting, and sky/photography from live sensor values.
#'
#' @inheritParams zcp_evaluate_alerts
#' @param vwc_20cm Optional 20 cm volumetric water content.
#' @return A data.frame with columns \code{activity}, \code{rating}, and \code{advice}.
#' @examples
#' zcp_activity_advisories(temp = 27.5, rh = 68, solar = 520, wind_spd = 2.1,
#'                         gust_spd = 3.5, precip_3h = 0, vwc_10cm = 0.19)
#' @export
zcp_activity_advisories <- function(temp = NA_real_, rh = NA_real_, solar = NA_real_,
                                    wind_spd = NA_real_, gust_spd = NA_real_,
                                    precip_3h = NA_real_, press_chg_3h = NA_real_,
                                    vwc_10cm = NA_real_, vwc_20cm = NA_real_) {
  to_frac <- function(x) if (!is.na(x) && x > 1.5) x / 100 else x
  vwc10_f <- to_frac(vwc_10cm)
  vwc20_f <- to_frac(vwc_20cm)
  recent_rain <- !is.na(precip_3h) && precip_3h > 0.1
  rain_risk   <- recent_rain || (!is.na(press_chg_3h) && press_chg_3h <= -1.2 && !is.na(rh) && rh >= 82)

  row <- function(act, rat, adv) {
    data.frame(activity = act, rating = rat, advice = adv, stringsAsFactors = FALSE)
  }

  r_run <- if (recent_rain) row("Running & Walking", "Poor", sprintf("Rain recorded (%.1f mm/3h).", precip_3h))
  else if (!is.na(temp) && temp <= 29 && !is.na(rh) && rh <= 80 && (is.na(wind_spd) || wind_spd < 6)) {
    row("Running & Walking", "Ideal", sprintf("%.1f C & %.0f%% RH - comfortable outdoors.", temp, rh))
  } else if (!is.na(temp) && temp >= 33) {
    row("Running & Walking", "Caution", sprintf("Hot at %.1f C. Hydrate well or wait for cooler hours.", temp))
  } else row("Running & Walking", "Good", "Fair outdoor conditions.")

  r_irr <- if (recent_rain) row("Field Irrigation", "Hold Off", sprintf("Recorded %.1f mm rain recently.", precip_3h))
  else if (rain_risk) row("Field Irrigation", "Hold Off", "Falling pressure & high RH suggest showers.")
  else if (!is.na(vwc10_f) && vwc10_f < 0.22) row("Field Irrigation", "Recommended", sprintf("10 cm soil dry (%.3f m3/m3).", vwc10_f))
  else if (!is.na(vwc10_f) && vwc10_f >= 0.35) row("Field Irrigation", "Optimal", sprintf("Soil moisture ample (%.3f m3/m3).", vwc10_f))
  else {
    sub <- if (!is.na(vwc10_f)) sprintf("10 cm: %.3f", vwc10_f) else "check sensors"
    if (!is.na(vwc20_f)) sub <- paste0(sub, sprintf(" | 20 cm: %.3f", vwc20_f))
    row("Field Irrigation", "Monitor", paste0("Moderate moisture (", sub, ")."))
  }

  r_dry <- if (recent_rain) row("Laundry & Drying", "Poor", "Recent rainfall - keep items covered.")
  else if (!is.na(solar) && solar >= 450 && !is.na(rh) && rh < 75) {
    row("Laundry & Drying", "Ideal", sprintf("Strong sun (%.0f W/m2) & %.0f%% RH.", solar, rh))
  } else if (!is.na(solar) && solar >= 150) {
    row("Laundry & Drying", "Good", sprintf("Moderate solar irradiance (%.0f W/m2).", solar))
  } else row("Laundry & Drying", "Slow", sprintf("Low sunlight (%.0f W/m2).", if (is.na(solar)) 0 else solar))

  r_drv <- if (recent_rain || (!is.na(gust_spd) && gust_spd >= 10)) {
    row("Commuting", "Careful",
        if (recent_rain) sprintf("Wet surfaces (%.1f mm/3h).", precip_3h) else sprintf("Gusty wind (%.1f m/s).", gust_spd))
  } else row("Commuting", "Clear", "No recent rain or strong gusts.")

  r_sky <- if (!recent_rain && !is.na(rh) && rh < 80 && !is.na(solar) && solar >= 200) {
    row("Sky & Photography", "Good", sprintf("Clear visibility (%.0f W/m2, %.0f%% RH).", solar, rh))
  } else if (recent_rain || rain_risk) row("Sky & Photography", "Mixed", "Wet or overcast conditions.")
  else row("Sky & Photography", "Fair", "Fair light & calm air.")

  rbind(r_run, r_irr, r_dry, r_drv, r_sky)
}
