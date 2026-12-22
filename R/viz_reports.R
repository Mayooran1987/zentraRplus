#' Plot Time-Series Readings
#'
#' @param data Data.frame with timestamp and value columns.
#' @param time_col Name of timestamp column.
#' @param value_col Name of value column.
#' @param flag_col Optional logical column indicating flagged readings.
#' @param title Plot title.
#' @examples
#' df <- data.frame(
#'   timestamp_utc = seq.POSIXt(
#'     as.POSIXct("2026-06-01 00:00:00", tz = "UTC"),
#'     by = "1 hour", length.out = 10
#'   ),
#'   value = c(0.24, 0.25, 0.26, 0.85, 0.25, 0.24, 0.23, 0.23, 0.22, 0.22),
#'   qc_pass = c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE)
#' )
#' zcp_plot_ts(df, title = "Soil Moisture with QC Flags")
#' @export
zcp_plot_ts <- function(data, time_col = "timestamp_utc", value_col = "value",
                        flag_col = "qc_pass", title = "ZENTRA Time Series") {
  stopifnot(is.data.frame(data), time_col %in% names(data), value_col %in% names(data))
  ts <- as.POSIXct(data[[time_col]], tz = "UTC")
  y <- as.numeric(data[[value_col]])
  cols <- if (!is.null(flag_col) && flag_col %in% names(data)) {
    ifelse(isTRUE(data[[flag_col]]) | data[[flag_col]], "steelblue", "firebrick")
  } else {
    "steelblue"
  }
  graphics::plot(ts, y, type = "l", col = "grey60", xlab = "Time (UTC)",
                 ylab = value_col, main = title)
  graphics::points(ts, y, pch = 16, col = cols, cex = 0.7)
  invisible(data)
}

#' Plot Soil Depth Profile
#'
#' @param data Data.frame with depth and value columns.
#' @param depth_col Numeric depth column.
#' @param value_col Numeric value column.
#' @param title Plot title.
#' @examples
#' prof <- data.frame(
#'   depth_cm = c(10, 20, 30, 60),
#'   value = c(0.22, 0.26, 0.30, 0.34)
#' )
#' zcp_plot_profile(prof, title = "VWC Soil Depth Profile")
#' @export
zcp_plot_profile <- function(data, depth_col = "depth_cm", value_col = "value",
                             title = "Soil Depth Profile") {
  stopifnot(is.data.frame(data), depth_col %in% names(data), value_col %in% names(data))
  d <- data[order(data[[depth_col]]), , drop = FALSE]
  graphics::plot(d[[value_col]], d[[depth_col]], type = "b", pch = 16,
                 ylim = rev(range(d[[depth_col]], na.rm = TRUE)),
                 xlab = value_col, ylab = depth_col, main = title, col = "darkgreen")
  invisible(d)
}

#' Generate Fleet Health Summary Report
#'
#' @param data Data.frame of sensor readings.
#' @param device_col Device serial/ID column.
#' @param time_col Timestamp column.
#' @return Summary data.frame of rows, min/max timestamps, and missing rate per device.
#' @examples
#' ts <- seq.POSIXt(
#'   as.POSIXct("2026-06-01 00:00:00", tz = "UTC"),
#'   by = "1 hour", length.out = 5
#' )
#' fleet_df <- data.frame(
#'   device_sn = c("z6-001", "z6-001", "z6-001", "z6-002", "z6-002"),
#'   timestamp_utc = ts
#' )
#' zcp_health_report(fleet_df)
#' @export
zcp_health_report <- function(data, device_col = "device_sn", time_col = "timestamp_utc") {
  stopifnot(is.data.frame(data), time_col %in% names(data))
  if (!device_col %in% names(data)) {
    data[[device_col]] <- "default_device"
  }
  sp <- split(data, data[[device_col]])
  do.call(rbind, lapply(names(sp), function(id) {
    d <- sp[[id]]
    t <- as.POSIXct(d[[time_col]], tz = "UTC")
    data.frame(
      device = id,
      n_rows = nrow(d),
      first_seen = min(t, na.rm = TRUE),
      last_seen = max(t, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  }))
}

#' Plot Data Coverage Matrix
#'
#' @param data Data.frame with device and timestamp columns.
#' @param device_col Device column.
#' @param time_col Timestamp column.
#' @examples
#' ts <- seq.POSIXt(
#'   as.POSIXct("2026-06-01 00:00:00", tz = "UTC"),
#'   by = "1 hour", length.out = 8
#' )
#' cov_df <- data.frame(
#'   device_sn = rep(c("z6-001", "z6-002"), each = 4),
#'   timestamp_utc = c(ts[1:4], ts[c(1, 2, 5, 6)])
#' )
#' zcp_plot_coverage(cov_df)
#' @export
zcp_plot_coverage <- function(data, device_col = "device_sn", time_col = "timestamp_utc") {
  stopifnot(is.data.frame(data), time_col %in% names(data))
  if (!device_col %in% names(data)) data[[device_col]] <- "default_device"
  devs <- unique(data[[device_col]])
  y_idx <- match(data[[device_col]], devs)
  t <- as.POSIXct(data[[time_col]], tz = "UTC")
  graphics::plot(t, y_idx, pch = "|", yaxt = "n", xlab = "Time (UTC)",
                 ylab = "Device", main = "Data Coverage Matrix", col = "steelblue")
  graphics::axis(2, at = seq_along(devs), labels = devs, las = 1)
  invisible(data)
}

#' Lookup WMO Weather Code Metadata
#'
#' Maps numeric WMO weather codes to human-readable labels, Font Awesome icon
#' names, and hex colors.
#'
#' @param code Integer or numeric WMO weather code.
#' @return A list with \code{label}, \code{icon}, and \code{color}.
#' @examples
#' zcp_wmo_lookup(0)
#' zcp_wmo_lookup(61)
#' zcp_wmo_lookup(95)
#' @export
zcp_wmo_lookup <- function(code) {
  c_num <- suppressWarnings(as.integer(code))
  if (is.na(c_num)) c_num <- 0L
  if (c_num == 0L) {
    list(label = "Clear Sky", icon = "fa-sun", color = "#f59e0b")
  } else if (c_num %in% c(1L, 2L)) {
    list(label = "Partly Cloudy", icon = "fa-cloud-sun", color = "#38bdf8")
  } else if (c_num == 3L) {
    list(label = "Overcast", icon = "fa-cloud", color = "#94a3b8")
  } else if (c_num %in% c(45L, 48L)) {
    list(label = "Misty", icon = "fa-smog", color = "#94a3b8")
  } else if (c_num %in% 51L:67L) {
    list(label = "Rain", icon = "fa-cloud-rain", color = "#0ea5e9")
  } else if (c_num %in% 80L:82L) {
    list(label = "Rain Showers", icon = "fa-cloud-showers-heavy", color = "#0284c7")
  } else if (c_num %in% 95L:99L) {
    list(label = "Thunderstorm", icon = "fa-bolt", color = "#eab308")
  } else {
    list(label = "Fair", icon = "fa-cloud-sun", color = "#38bdf8")
  }
}

#' Standard Color Palette for ZENTRA Sensor Measurements
#'
#' @param measurement Character name of the measurement (e.g., \code{"Air Temperature"}).
#' @return Hex color string.
#' @examples
#' zcp_sensor_color("Air Temperature")
#' zcp_sensor_color("Water Content")
#' @export
zcp_sensor_color <- function(measurement) {
  pal <- c(
    "Air Temperature"         = "#0ea5e9",
    "Relative Humidity"       = "#06b6d4",
    "Water Content"           = "#8b5cf6",
    "Electrical Conductivity" = "#f59e0b",
    "Battery Voltage"         = "#22c55e",
    "Vapor Pressure"          = "#ec4899",
    "Solar Radiation"         = "#eab308"
  )
  if (measurement %in% names(pal)) pal[[measurement]] else "#38bdf8"
}

#' Convert Hex Color to RGBA CSS String
#'
#' @param hex Hex color code (e.g., \code{"#0ea5e9"}).
#' @param alpha Numeric opacity between 0 and 1.
#' @return CSS \code{rgba()} string.
#' @examples
#' zcp_hex_to_rgba("#0ea5e9", alpha = 0.25)
#' @export
zcp_hex_to_rgba <- function(hex, alpha = 0.2) {
  rgb_vals <- grDevices::col2rgb(hex)
  sprintf("rgba(%d, %d, %d, %.2f)", rgb_vals[1], rgb_vals[2], rgb_vals[3], alpha)
}

#' Format ZENTRA Port Label
#'
#' @param port_num Integer vector of logger port numbers.
#' @param labels Named character vector mapping port numbers to labels.
#' @return Character vector of human-readable port labels.
#' @examples
#' zcp_port_label(1:4)
#' @export
zcp_port_label <- function(port_num,
                           labels = c("1" = "Port 1: ATMOS 41 Gen 2",
                                      "2" = "Port 2: TEROS 12 (10 cm)",
                                      "3" = "Port 3: TEROS 12 (20 cm)",
                                      "4" = "Port 4: TEROS 12 (30 cm)")) {
  key <- as.character(port_num)
  ifelse(key %in% names(labels), unname(labels[key]), paste("Port", key))
}

#' Convert POSIXct Timestamps to a Target Timezone
#'
#' @param dt POSIXct vector.
#' @param tz Target Olson timezone name (default \code{"UTC"}).
#' @return POSIXct vector displayed in \code{tz}.
#' @examples
#' zcp_convert_tz(as.POSIXct("2026-06-01 00:00:00", tz = "UTC"), tz = "Asia/Colombo")
#' @export
zcp_convert_tz <- function(dt, tz = "UTC") {
  out <- as.POSIXct(dt, tz = "UTC")
  attr(out, "tzone") <- tz
  out
}
