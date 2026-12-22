#' Inverse-Distance Weighting (IDW) Spatial Interpolation
#'
#' Interpolates a sensor variable from geolocated stations onto target coordinates.
#'
#' @param stations Data.frame with `lon`, `lat`, and value columns.
#' @param grid Data.frame with target `lon` and `lat` coordinates.
#' @param value_col Name of the numeric value column in `stations`.
#' @param power IDW distance decay power (default 2).
#' @return `grid` data.frame with appended `pred_value` column.
#' @examples
#' stations <- data.frame(
#'   lon = c(80.40, 80.42, 80.44),
#'   lat = c(9.32, 9.34, 9.31),
#'   value = c(0.24, 0.31, 0.27)
#' )
#' grid <- data.frame(lon = c(80.41, 80.43), lat = c(9.33, 9.32))
#' zcp_spatial_interpolate(stations, grid, value_col = "value", power = 2)
#' @export
zcp_spatial_interpolate <- function(stations, grid, value_col = "value", power = 2) {
  stopifnot(all(c("lon", "lat", value_col) %in% names(stations)),
            all(c("lon", "lat") %in% names(grid)))
  preds <- vapply(seq_len(nrow(grid)), function(i) {
    dx <- stations$lon - grid$lon[i]
    dy <- stations$lat - grid$lat[i]
    d <- sqrt(dx^2 + dy^2)
    if (any(d == 0)) return(as.numeric(stations[[value_col]][which.min(d)]))
    w <- 1 / (d^power)
    sum(w * as.numeric(stations[[value_col]]), na.rm = TRUE) / sum(w[!is.na(stations[[value_col]])])
  }, numeric(1))
  grid$pred_value <- preds
  grid
}

#' Synthesize Virtual Sensor Stream
#'
#' Estimates a missing target variable (e.g., VPD) from local and neighboring sensors.
#'
#' @param temp_c Local air temperature (Celsius).
#' @param neighbor_rh Relative humidity (%) from nearest station.
#' @return Data.frame with `est_vpd_kpa` and `source = "virtual"`.
#' @examples
#' zcp_virtual_sensor(temp_c = c(24, 28, 31), neighbor_rh = c(65, 52, 44))
#' @export
zcp_virtual_sensor <- function(temp_c, neighbor_rh) {
  es <- 0.6108 * exp((17.27 * temp_c) / (temp_c + 237.3))
  ea <- es * (neighbor_rh / 100)
  data.frame(est_vpd_kpa = pmax(0, es - ea), source = "virtual", stringsAsFactors = FALSE)
}

#' Optimal Sensor Placement & Redundancy Score
#'
#' Scores each logger's mean pairwise correlation to highlight redundant stations.
#'
#' @param wide_data Data.frame where each column is a station's numeric time series.
#' @return Data.frame sorted by highest redundancy (`mean_abs_cor`).
#' @examples
#' wide_df <- data.frame(
#'   s1 = c(0.20, 0.22, 0.25, 0.27, 0.30),
#'   s2 = c(0.21, 0.23, 0.26, 0.28, 0.31),
#'   s3 = c(0.18, 0.29, 0.21, 0.34, 0.24)
#' )
#' zcp_optimal_placement(wide_df)
#' @export
zcp_optimal_placement <- function(wide_data) {
  stopifnot(is.data.frame(wide_data), ncol(wide_data) >= 2L)
  cmat <- abs(stats::cor(wide_data, use = "pairwise.complete.obs"))
  diag(cmat) <- NA_real_
  scores <- colMeans(cmat, na.rm = TRUE)
  out <- data.frame(
    station = names(scores),
    mean_abs_cor = unname(scores),
    stringsAsFactors = FALSE
  )
  out[order(-out$mean_abs_cor), , drop = FALSE]
}

#' Harmonize External Weather Networks with ZENTRA Data
#'
#' Aligns and merges two time-series data.frames on a shared rounded timestamp grid.
#'
#' @param zentra_df Data.frame from `zentraR`.
#' @param ext_df External network data.frame (e.g., NOAA/ERA5/Open-Meteo).
#' @param time_col Shared timestamp column name.
#' @param suffix Suffixes for overlapping column names.
#' @return Merged data.frame.
#' @examples
#' z_df <- data.frame(
#'   timestamp_utc = as.POSIXct(c("2026-06-01 00:00", "2026-06-01 01:00"), tz = "UTC"),
#'   temp_c = c(24.1, 23.8)
#' )
#' e_df <- data.frame(
#'   timestamp_utc = as.POSIXct(c("2026-06-01 00:00", "2026-06-01 02:00"), tz = "UTC"),
#'   temp_c = c(24.0, 23.2)
#' )
#' zcp_harmonize_networks(z_df, e_df)
#' @export
zcp_harmonize_networks <- function(zentra_df, ext_df, time_col = "timestamp_utc",
                                   suffix = c(".zentra", ".ext")) {
  stopifnot(time_col %in% names(zentra_df), time_col %in% names(ext_df))
  z <- zentra_df
  e <- ext_df
  z[[time_col]] <- as.POSIXct(z[[time_col]], tz = "UTC")
  e[[time_col]] <- as.POSIXct(e[[time_col]], tz = "UTC")
  merge(z, e, by = time_col, all = TRUE, suffixes = suffix)
}

#' Discrete Event Segmentation
#'
#' Segments continuous time series into discrete events exceeding a threshold
#' (e.g., rainfall bursts, frost windows, heatwaves).
#'
#' @param data Data.frame with timestamp and value columns.
#' @param time_col Timestamp column name.
#' @param value_col Numeric value column name.
#' @param threshold Event threshold.
#' @param direction `"above"` or `"below"`.
#' @return Data.frame summarizing each detected event's start, end, duration, and peak.
#' @examples
#' df <- data.frame(
#'   timestamp_utc = seq.POSIXt(
#'     as.POSIXct("2026-06-01 00:00:00", tz = "UTC"),
#'     by = "1 hour", length.out = 10
#'   ),
#'   value = c(0, 2, 5, 8, 1, 0, 4, 6, 0, 0)
#' )
#' zcp_event_segmentation(df, threshold = 3, direction = "above")
#' @export
zcp_event_segmentation <- function(data, time_col = "timestamp_utc", value_col = "value",
                                   threshold, direction = c("above", "below")) {
  direction <- match.arg(direction)
  stopifnot(is.data.frame(data), time_col %in% names(data), value_col %in% names(data))
  df <- data[order(data[[time_col]]), , drop = FALSE]
  x <- as.numeric(df[[value_col]])
  active <- if (direction == "above") (!is.na(x) & x >= threshold) else (!is.na(x) & x <= threshold)
  if (!any(active)) {
    return(data.frame(event_id = integer(), start = as.POSIXct(character(), tz = "UTC"),
                      end = as.POSIXct(character(), tz = "UTC"), n_steps = integer(), peak = numeric()))
  }
  r <- rle(active)
  ends <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1L
  ev_idx <- which(r$values)
  data.frame(
    event_id = seq_along(ev_idx),
    start = as.POSIXct(df[[time_col]][starts[ev_idx]], tz = "UTC"),
    end = as.POSIXct(df[[time_col]][ends[ev_idx]], tz = "UTC"),
    n_steps = r$lengths[ev_idx],
    peak = vapply(ev_idx, function(i) {
      vals <- x[starts[i]:ends[i]]
      if (direction == "above") max(vals, na.rm = TRUE) else min(vals, na.rm = TRUE)
    }, numeric(1))
  )
}

#' Convert Open-Meteo Hourly Response to Long-Format ZENTRA Schema
#'
#' Transforms a parsed Open-Meteo JSON \code{hourly} list or data frame into a
#' standardized long-format \code{data.frame} compatible with \code{zentraRplus}
#' functions.
#'
#' @param om_df A \code{data.frame} (or named \code{list}) containing a
#'   \code{time} column/element and one or more numeric hourly variable vectors.
#' @param station_id Character label for the virtual station (default
#'   \code{"OPEN_METEO"}).
#' @return A long-format \code{data.frame} with columns \code{station_id},
#'   \code{timestamp_utc}, \code{variable}, and \code{value}.
#' @examples
#' om <- data.frame(
#'   time = c("2026-06-01T00:00", "2026-06-01T01:00"),
#'   temperature_2m = c(27.5, 27.1),
#'   relative_humidity_2m = c(80, 82)
#' )
#' zcp_om_to_zentra(om, station_id = "ANWS_OM")
#' @export
zcp_om_to_zentra <- function(om_df, station_id = "OPEN_METEO") {
  df <- as.data.frame(om_df, stringsAsFactors = FALSE)
  if (!"time" %in% names(df)) {
    stop("'om_df' must contain a 'time' column.", call. = FALSE)
  }

  ts <- as.POSIXct(df$time, format = "%Y-%m-%dT%H:%M", tz = "UTC")
  vars <- setdiff(names(df), "time")
  if (length(vars) == 0L) {
    return(data.frame(
      station_id    = character(0),
      timestamp_utc = as.POSIXct(character(0), tz = "UTC"),
      variable      = character(0),
      value         = numeric(0)
    ))
  }

  out <- lapply(vars, function(v) {
    data.frame(
      station_id    = station_id,
      timestamp_utc = ts,
      variable      = v,
      value         = as.numeric(df[[v]]),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, out)
}

#' Fetch Hourly Weather Forecast from Open-Meteo API
#'
#' Queries the public Open-Meteo forecast endpoint using optional packages
#' \code{httr2} and \code{jsonlite}.
#'
#' @param lat Latitude in decimal degrees.
#' @param lon Longitude in decimal degrees.
#' @param hourly Character vector of Open-Meteo hourly variables (default
#'   \code{c("temperature_2m", "relative_humidity_2m", "precipitation")}).
#' @param forecast_days Number of forecast days (default 3).
#' @return A \code{data.frame} of hourly forecast values.
#' @examples
#' \dontrun{
#' zcp_fetch_openmeteo(lat = 9.318, lon = 80.398, forecast_days = 2)
#' }
#' @export
zcp_fetch_openmeteo <- function(lat, lon,
                                hourly = c("temperature_2m",
                                           "relative_humidity_2m",
                                           "precipitation"),
                                forecast_days = 3) {
  if (!requireNamespace("httr2", quietly = TRUE) ||
      !requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Packages 'httr2' and 'jsonlite' are required for API fetches.",
         call. = FALSE)
  }
  req <- httr2::request("https://api.open-meteo.com/v1/forecast") |>
    httr2::req_url_query(
      latitude      = lat,
      longitude     = lon,
      hourly        = paste(hourly, collapse = ","),
      forecast_days = forecast_days,
      timezone      = "UTC"
    )
  resp <- httr2::req_perform(req)
  parsed <- jsonlite::fromJSON(httr2::resp_body_string(resp))
  as.data.frame(parsed$hourly, stringsAsFactors = FALSE)
}

#' Fetch Hourly UV Index Forecast from Open-Meteo API
#'
#' Queries Open-Meteo for hourly \code{uv_index} and \code{uv_index_clear_sky}.
#'
#' @param lat Latitude in decimal degrees.
#' @param lon Longitude in decimal degrees.
#' @param forecast_days Number of forecast days (default 3).
#' @return A \code{data.frame} with hourly \code{time}, \code{uv_index}, and
#'   \code{uv_index_clear_sky}.
#' @examples
#' \dontrun{
#' zcp_fetch_openmeteo_uv(lat = 9.318, lon = 80.398, forecast_days = 2)
#' }
#' @export
zcp_fetch_openmeteo_uv <- function(lat, lon, forecast_days = 3) {
  zcp_fetch_openmeteo(
    lat = lat,
    lon = lon,
    hourly = c("uv_index", "uv_index_clear_sky"),
    forecast_days = forecast_days
  )
}

#' Fetch Hourly Air Quality (AQI) Forecast from Open-Meteo API
#'
#' Queries the Open-Meteo Air Quality endpoint using optional packages
#' \code{httr2} and \code{jsonlite}.
#'
#' @param lat Latitude in decimal degrees.
#' @param lon Longitude in decimal degrees.
#' @param hourly Character vector of air-quality variables (default
#'   \code{c("us_aqi", "pm2_5", "pm10")}).
#' @param forecast_days Number of forecast days (default 3).
#' @return A \code{data.frame} of hourly air-quality forecast values.
#' @examples
#' \dontrun{
#' zcp_fetch_openmeteo_aqi(lat = 9.318, lon = 80.398, forecast_days = 2)
#' }
#' @export
zcp_fetch_openmeteo_aqi <- function(lat, lon,
                                    hourly = c("us_aqi", "pm2_5", "pm10"),
                                    forecast_days = 3) {
  if (!requireNamespace("httr2", quietly = TRUE) ||
      !requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Packages 'httr2' and 'jsonlite' are required for API fetches.",
         call. = FALSE)
  }
  req <- httr2::request("https://air-quality-api.open-meteo.com/v1/air-quality") |>
    httr2::req_url_query(
      latitude      = lat,
      longitude     = lon,
      hourly        = paste(hourly, collapse = ","),
      forecast_days = forecast_days,
      timezone      = "UTC"
    )
  resp <- httr2::req_perform(req)
  parsed <- jsonlite::fromJSON(httr2::resp_body_string(resp))
  as.data.frame(parsed$hourly, stringsAsFactors = FALSE)
}
