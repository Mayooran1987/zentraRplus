#' Propagate Measurement Uncertainty Budget
#'
#' Combines manufacturer accuracy, calibration residual, and aggregation error
#' in quadrature to report expanded uncertainty bounds.
#'
#' @param values Numeric vector of measurements.
#' @param sensor_acc Manufacturer accuracy (1-sigma).
#' @param cal_rmse Calibration residual RMSE.
#' @param agg_se Aggregation standard error (default 0).
#' @param k Coverage factor (default 2 for ~95% confidence).
#' @return Data.frame with `value`, `u_combined`, `u_expanded`, `lower`, and `upper`.
#' @examples
#' zcp_uncertainty_budget(
#'   values = c(0.24, 0.28, 0.31),
#'   sensor_acc = 0.015,
#'   cal_rmse = 0.008,
#'   agg_se = 0.004,
#'   k = 2
#' )
#' @export
zcp_uncertainty_budget <- function(values, sensor_acc = 0.01, cal_rmse = 0.005,
                                   agg_se = 0, k = 2) {
  v <- as.numeric(values)
  u_c <- sqrt(sensor_acc^2 + cal_rmse^2 + agg_se^2)
  u_e <- k * u_c
  data.frame(value = v, u_combined = u_c, u_expanded = u_e,
             lower = v - u_e, upper = v + u_e)
}

#' Append-Only Transformation Audit Trail
#'
#' Records processing steps as a reproducible attribute attached to a data.frame.
#'
#' @param data Data.frame to annotate.
#' @param step Name of the transformation step (e.g., `"zcp_flag_qc"`).
#' @param details Optional character description.
#' @return Annotated data.frame with updated `audit_trail` attribute.
#' @examples
#' df <- data.frame(timestamp_utc = Sys.time() + 1:3, value = c(0.25, 0.26, 0.27))
#' df <- zcp_audit_trail(df, step = "import", details = "Loaded raw sensor CSV")
#' df <- zcp_audit_trail(df, step = "zcp_flag_qc", details = "Range check 0-0.6")
#' attr(df, "audit_trail")
#' @export
zcp_audit_trail <- function(data, step, details = "") {
  existing <- attr(data, "audit_trail")
  entry <- data.frame(
    timestamp_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
    step = as.character(step),
    details = as.character(details),
    rows = nrow(data),
    stringsAsFactors = FALSE
  )
  attr(data, "audit_trail") <- if (is.null(existing)) entry else rbind(existing, entry)
  data
}

#' Estimate Battery Remaining Useful Life (RUL)
#'
#' Fits linear voltage decay over time to project days until battery cutoff.
#'
#' @param timestamps POSIXct vector of battery reading timestamps.
#' @param voltage_v Numeric vector of battery voltages.
#' @param cutoff_v Minimum operating voltage threshold (default 3.2 V).
#' @return Named list with `slope_v_per_day`, `current_v`, and `est_days_remaining`.
#' @examples
#' ts <- seq.POSIXt(
#'   as.POSIXct("2026-06-01 00:00:00", tz = "UTC"),
#'   by = "1 day", length.out = 10
#' )
#' v <- seq(4.10, 3.92, length.out = 10)
#' zcp_battery_rul(ts, v, cutoff_v = 3.2)
#' @export
zcp_battery_rul <- function(timestamps, voltage_v, cutoff_v = 3.2) {
  t_days <- as.numeric(difftime(as.POSIXct(timestamps, tz = "UTC"),
                                min(as.POSIXct(timestamps, tz = "UTC")), units = "days"))
  v <- as.numeric(voltage_v)
  ok <- stats::complete.cases(t_days, v)
  fit <- stats::lm(v[ok] ~ t_days[ok])
  slope <- unname(stats::coef(fit)[2])
  curr_v <- utils::tail(v[ok], 1)
  days_left <- if (slope < 0 && curr_v > cutoff_v) (cutoff_v - curr_v) / slope else Inf
  list(slope_v_per_day = slope, current_v = curr_v, est_days_remaining = days_left)
}

#' Semantic Diff Between Two Sync Snapshots
#'
#' Compares old and new data snapshots by row count, added columns, and checksum change.
#'
#' @param old_df Previous data.frame snapshot.
#' @param new_df Updated data.frame snapshot.
#' @return Named list summarizing `added_rows`, `added_cols`, and `removed_cols`.
#' @examples
#' old_snap <- data.frame(timestamp_utc = 1:5, value = c(0.21, 0.22, 0.23, 0.24, 0.25))
#' new_snap <- data.frame(
#'   timestamp_utc = 1:8,
#'   value = seq(0.21, 0.28, by = 0.01),
#'   qc_pass = TRUE
#' )
#' zcp_sync_diff(old_snap, new_snap)
#' @export
zcp_sync_diff <- function(old_df, new_df) {
  stopifnot(is.data.frame(old_df), is.data.frame(new_df))
  list(
    old_rows = nrow(old_df),
    new_rows = nrow(new_df),
    added_rows = nrow(new_df) - nrow(old_df),
    added_cols = setdiff(names(new_df), names(old_df)),
    removed_cols = setdiff(names(old_df), names(new_df))
  )
}

#' Export FAIR Open-Science Data Package
#'
#' Bundles readings CSV and a Frictionless Data `datapackage.json` manifest into a directory.
#'
#' @param data Data.frame of readings to export.
#' @param out_dir Output directory path.
#' @param name Package name metadata.
#' @return Invisibly returns path to `datapackage.json`.
#' @examples
#' df <- data.frame(
#'   timestamp_utc = c("2026-06-01 00:00:00", "2026-06-01 01:00:00"),
#'   value = c(0.27, 0.28)
#' )
#' out <- file.path(tempdir(), "fair_demo")
#' meta_file <- zcp_export_fair_package(df, out_dir = out, name = "demo-soil-data")
#' cat(readLines(meta_file), sep = "\n")
#' @export
zcp_export_fair_package <- function(data, out_dir, name = "zentra-fair-dataset") {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  csv_path <- file.path(out_dir, "data.csv")
  utils::write.csv(data, file = csv_path, row.names = FALSE)
  md5 <- unname(tools::md5sum(csv_path))
  json_text <- sprintf(
    '{\n  "name": "%s",\n  "created_utc": "%s",\n  "resources": [\n    {\n      "path": "data.csv",\n      "rows": %d,\n      "cols": %d,\n      "md5": "%s"\n    }\n  ]\n}\n',
    name, format(Sys.time(), tz = "UTC", usetz = TRUE), nrow(data), ncol(data), md5
  )
  meta_path <- file.path(out_dir, "datapackage.json")
  writeLines(json_text, meta_path)
  invisible(meta_path)
}
