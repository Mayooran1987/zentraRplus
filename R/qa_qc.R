#' Automated QA/QC Flagging
#'
#' Flags physical range violations, spikes, and flatline (stuck sensor) values.
#'
#' @param data A data.frame containing sensor readings.
#' @param value_col Name of the numeric value column.
#' @param time_col Name of the timestamp column.
#' @param min_val Optional minimum plausible value.
#' @param max_val Optional maximum plausible value.
#' @param spike_thresh Optional absolute jump threshold between consecutive readings.
#' @param flatline_n Number of consecutive identical readings to flag as flatline.
#' @return Input data.frame with logical columns `qc_range_flag`, `qc_spike_flag`, `qc_flatline_flag`, and `qc_pass`.
#' @examples
#' df <- data.frame(
#'   timestamp_utc = seq.POSIXt(
#'     as.POSIXct("2026-06-01 00:00:00", tz = "UTC"),
#'     by = "15 min", length.out = 8
#'   ),
#'   value = c(0.25, 0.25, 0.25, 0.25, 0.25, 0.25, 0.85, -0.05)
#' )
#' zcp_flag_qc(df, min_val = 0, max_val = 0.6, spike_thresh = 0.3, flatline_n = 6L)
#' @export
zcp_flag_qc <- function(data, value_col = "value", time_col = "timestamp_utc",
                        min_val = NULL, max_val = NULL,
                        spike_thresh = NULL, flatline_n = 6L) {
  stopifnot(is.data.frame(data), value_col %in% names(data))
  df <- data
  if (time_col %in% names(df)) {
    df <- df[order(df[[time_col]]), , drop = FALSE]
  }
  x <- as.numeric(df[[value_col]])
  n <- length(x)

  range_flag <- rep(FALSE, n)
  if (!is.null(min_val)) range_flag <- range_flag | (!is.na(x) & x < min_val)
  if (!is.null(max_val)) range_flag <- range_flag | (!is.na(x) & x > max_val)

  spike_flag <- rep(FALSE, n)
  if (!is.null(spike_thresh) && n > 1L) {
    dx <- c(NA_real_, abs(diff(x)))
    spike_flag <- !is.na(dx) & dx > spike_thresh
  }

  flatline_flag <- rep(FALSE, n)
  if (!is.null(flatline_n) && flatline_n > 1L && n >= flatline_n) {
    r <- rle(ifelse(is.na(x), -999999999, x))
    ends <- cumsum(r$lengths)
    starts <- ends - r$lengths + 1L
    for (i in seq_along(r$lengths)) {
      if (r$values[i] != -999999999 && r$lengths[i] >= flatline_n) {
        flatline_flag[starts[i]:ends[i]] <- TRUE
      }
    }
  }

  df$qc_range_flag <- range_flag
  df$qc_spike_flag <- spike_flag
  df$qc_flatline_flag <- flatline_flag
  df$qc_pass <- !(range_flag | spike_flag | flatline_flag)
  df
}

#' Detect Gaps in Time-Series Readings
#'
#' @param data A data.frame with a timestamp column.
#' @param time_col Name of the POSIXct timestamp column.
#' @param expected_mins Expected interval in minutes.
#' @return A list with `gaps` data.frame and `completeness_pct` numeric scalar.
#' @examples
#' ts <- as.POSIXct(
#'   c("2026-06-01 00:00", "2026-06-01 00:15", "2026-06-01 00:30",
#'     "2026-06-01 01:30", "2026-06-01 01:45"),
#'   tz = "UTC"
#' )
#' zcp_find_gaps(data.frame(timestamp_utc = ts), expected_mins = 15)
#' @export
zcp_find_gaps <- function(data, time_col = "timestamp_utc", expected_mins = 15) {
  stopifnot(is.data.frame(data), time_col %in% names(data))
  t <- sort(unique(as.POSIXct(data[[time_col]], tz = "UTC")))
  if (length(t) < 2L) {
    return(list(gaps = data.frame(), completeness_pct = if (length(t) == 1L) 100 else 0))
  }
  diffs <- as.numeric(difftime(t[-1], t[-length(t)], units = "mins"))
  idx <- which(diffs > expected_mins * 1.5)
  gaps <- if (length(idx) == 0L) {
    data.frame(gap_start = as.POSIXct(character(), tz = "UTC"),
               gap_end = as.POSIXct(character(), tz = "UTC"),
               duration_mins = numeric(),
               missing_steps = integer())
  } else {
    data.frame(
      gap_start = t[idx],
      gap_end = t[idx + 1L],
      duration_mins = diffs[idx],
      missing_steps = pmax(0L, as.integer(round(diffs[idx] / expected_mins)) - 1L)
    )
  }
  total_expected <- as.integer(round(as.numeric(difftime(max(t), min(t), units = "mins")) / expected_mins)) + 1L
  completeness <- round(min(100, (length(t) / max(1L, total_expected)) * 100), 2)
  list(gaps = gaps, completeness_pct = completeness)
}

#' Time-Series Gap Imputation
#'
#' Imputes missing values using linear, LOCF, or rolling mean while tracking provenance.
#'
#' @param data A data.frame containing readings.
#' @param value_col Name of the numeric value column.
#' @param method One of `"linear"`, `"locf"`, or `"spline"`.
#' @param max_gap Maximum consecutive `NA` values to fill.
#' @return Data.frame with imputed values and `is_imputed` logical flag.
#' @examples
#' df <- data.frame(value = c(20.0, NA, NA, 23.0, 24.0))
#' zcp_impute_gaps(df, method = "linear", max_gap = 4L)
#' @export
zcp_impute_gaps <- function(data, value_col = "value",
                            method = c("linear", "locf", "spline"),
                            max_gap = 4L) {
  method <- match.arg(method)
  stopifnot(is.data.frame(data), value_col %in% names(data))
  df <- data
  x <- as.numeric(df[[value_col]])
  na_idx <- is.na(x)
  out <- x

  if (any(na_idx) && any(!na_idx)) {
    idx <- seq_along(x)
    if (method == "linear") {
      out <- stats::approx(idx[!na_idx], x[!na_idx], xout = idx, rule = 1)$y
    } else if (method == "spline") {
      out <- stats::spline(idx[!na_idx], x[!na_idx], xout = idx)$y
    } else if (method == "locf") {
      last_val <- NA_real_
      for (i in idx) {
        if (!is.na(out[i])) last_val <- out[i] else out[i] <- last_val
      }
    }
    # Respect max_gap
    r <- rle(na_idx)
    ends <- cumsum(r$lengths)
    starts <- ends - r$lengths + 1L
    for (i in seq_along(r$lengths)) {
      if (isTRUE(r$values[i]) && r$lengths[i] > max_gap) {
        out[starts[i]:ends[i]] <- NA_real_
      }
    }
  }

  df[[value_col]] <- out
  df$is_imputed <- na_idx & !is.na(out)
  df
}

#' Standardized Unit Conversion
#'
#' @param data A data.frame containing sensor values.
#' @param value_col Numeric value column.
#' @param from Source unit (e.g., `"C"`, `"F"`, `"mm"`, `"in"`, `"kPa"`, `"psi"`, `"bar"`, `"m/s"`, `"mph"`).
#' @param to Target unit.
#' @param unit_col Optional column name to update with `to`.
#' @return Updated data.frame.
#' @examples
#' df <- data.frame(value = c(0, 20, 35), units = "C")
#' zcp_convert_units(df, from = "C", to = "F")
#' @export
zcp_convert_units <- function(data, value_col = "value", from, to, unit_col = "units") {
  stopifnot(is.data.frame(data), value_col %in% names(data))
  df <- data
  x <- as.numeric(df[[value_col]])
  key <- paste0(tolower(from), "->", tolower(to))
  res <- switch(key,
                "c->f" = x * 9/5 + 32,
                "f->c" = (x - 32) * 5/9,
                "mm->in" = x / 25.4,
                "in->mm" = x * 25.4,
                "kpa->psi" = x * 0.1450377,
                "psi->kpa" = x / 0.1450377,
                "kpa->bar" = x / 100,
                "bar->kpa" = x * 100,
                "m/s->mph" = x * 2.236936,
                "mph->m/s" = x / 2.236936,
                stop("Unsupported unit conversion: ", key, call. = FALSE)
  )
  df[[value_col]] <- res
  if (!is.null(unit_col) && unit_col %in% names(df)) {
    df[[unit_col]] <- to
  }
  df
}

#' Apply Sensor Calibration / Drift Correction
#'
#' @param data A data.frame containing sensor readings.
#' @param value_col Numeric value column.
#' @param offset Additive offset (intercept).
#' @param slope Multiplicative slope.
#' @param quad Optional quadratic term (`quad * x^2`).
#' @return Data.frame with calibrated values and `is_calibrated = TRUE`.
#' @examples
#' df <- data.frame(value = c(0.20, 0.25, 0.30))
#' zcp_apply_calibration(df, offset = 0.01, slope = 1.02)
#' @export
zcp_apply_calibration <- function(data, value_col = "value", offset = 0, slope = 1, quad = 0) {
  stopifnot(is.data.frame(data), value_col %in% names(data))
  df <- data
  x <- as.numeric(df[[value_col]])
  df[[value_col]] <- offset + slope * x + quad * (x^2)
  df$is_calibrated <- TRUE
  df
}
