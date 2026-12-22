#' Write Readings to Parquet
#'
#' @param data Data.frame to store.
#' @param path Output `.parquet` file path.
#' @examples
#' if (requireNamespace("arrow", quietly = TRUE)) {
#'   df <- data.frame(
#'     timestamp_utc = as.POSIXct("2026-06-01 00:00:00", tz = "UTC") + c(0, 900),
#'     value = c(0.26, 0.27)
#'   )
#'   out <- file.path(tempdir(), "readings.parquet")
#'   zcp_store_parquet(df, out)
#' }
#' @export
zcp_store_parquet <- function(data, path) {
  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop("Package 'arrow' is required for zcp_store_parquet().", call. = FALSE)
  }
  arrow::write_parquet(data, sink = path)
  invisible(path)
}

#' Write Readings to DuckDB
#'
#' @param data Data.frame to store.
#' @param db_path Path to DuckDB database file.
#' @param table Table name.
#' @param append Append to existing table if TRUE.
#' @examples
#' if (requireNamespace("DBI", quietly = TRUE) &&
#'     requireNamespace("duckdb", quietly = TRUE)) {
#'   df <- data.frame(
#'     timestamp_utc = as.POSIXct("2026-06-01 00:00:00", tz = "UTC") + c(0, 900),
#'     value = c(0.26, 0.27)
#'   )
#'   db <- file.path(tempdir(), "readings.duckdb")
#'   zcp_store_duckdb(df, db_path = db, table = "readings", append = FALSE)
#' }
#' @export
zcp_store_duckdb <- function(data, db_path, table = "readings", append = TRUE) {
  if (!requireNamespace("DBI", quietly = TRUE) || !requireNamespace("duckdb", quietly = TRUE)) {
    stop("Packages 'DBI' and 'duckdb' are required for zcp_store_duckdb().", call. = FALSE)
  }
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, table, data, append = append, overwrite = !append)
  invisible(db_path)
}

#' Write Readings to SQLite
#'
#' @param data Data.frame to store.
#' @param db_path Path to SQLite database file.
#' @param table Table name.
#' @param append Append to existing table if TRUE.
#' @examples
#' if (requireNamespace("DBI", quietly = TRUE) &&
#'     requireNamespace("RSQLite", quietly = TRUE)) {
#'   df <- data.frame(
#'     timestamp_utc = as.POSIXct("2026-06-01 00:00:00", tz = "UTC") + c(0, 900),
#'     value = c(0.26, 0.27)
#'   )
#'   db <- file.path(tempdir(), "readings.sqlite")
#'   zcp_store_sqlite(df, db_path = db, table = "readings", append = FALSE)
#' }
#' @export
zcp_store_sqlite <- function(data, db_path, table = "readings", append = TRUE) {
  if (!requireNamespace("DBI", quietly = TRUE) || !requireNamespace("RSQLite", quietly = TRUE)) {
    stop("Packages 'DBI' and 'RSQLite' are required for zcp_store_sqlite().", call. = FALSE)
  }
  con <- DBI::dbConnect(RSQLite::SQLite(), dbname = db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbWriteTable(con, table, data, append = append, overwrite = !append)
  invisible(db_path)
}

#' Create Dataset Provenance Snapshot
#'
#' @param data Data.frame to snapshot.
#' @param path Output `.rds` path (manifest saved alongside as `.json` or `.txt`).
#' @param note Optional descriptive note.
#' @examples
#' df <- data.frame(timestamp_utc = Sys.time() + 1:3, value = c(0.24, 0.25, 0.26))
#' rds_path <- file.path(tempdir(), "snapshot_demo.rds")
#' manifest <- zcp_snapshot(df, path = rds_path, note = "QA-checked June pull")
#' manifest$md5
#' @export
zcp_snapshot <- function(data, path, note = "") {
  saveRDS(data, file = path)
  manifest <- list(
    file = basename(path),
    rows = nrow(data),
    cols = ncol(data),
    columns = names(data),
    created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
    md5 = unname(tools::md5sum(path)),
    note = note
  )
  manifest_path <- paste0(path, ".manifest.txt")
  writeLines(utils::capture.output(utils::str(manifest)), manifest_path)
  invisible(manifest)
}

#' Validate Data.Frame Schema
#'
#' @param data Data.frame to check.
#' @param required_cols Character vector of required column names.
#' @return Logical `TRUE` if valid; stops with informative message otherwise.
#' @examples
#' df <- data.frame(
#'   timestamp_utc = as.POSIXct("2026-06-01 00:00:00", tz = "UTC"),
#'   value = 0.28
#' )
#' zcp_validate_schema(df, required_cols = c("timestamp_utc", "value"))
#' @export
zcp_validate_schema <- function(data, required_cols = c("timestamp_utc", "value")) {
  stopifnot(is.data.frame(data))
  missing <- setdiff(required_cols, names(data))
  if (length(missing) > 0L) {
    stop("Schema validation failed. Missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  TRUE
}

#' Export Readings to NetCDF-compatible CSV/JSON placeholder
#'
#' @param data Data.frame to export.
#' @param path Output file path.
#' @examples
#' df <- data.frame(
#'   timestamp_utc = c("2026-06-01 00:00:00", "2026-06-01 01:00:00"),
#'   value = c(0.25, 0.26)
#' )
#' out <- file.path(tempdir(), "readings_nc_export.csv")
#' zcp_export_netcdf(df, path = out)
#' @export
zcp_export_netcdf <- function(data, path) {
  utils::write.csv(data, file = path, row.names = FALSE)
  invisible(path)
}

#' Export Station Locations & Readings to GeoJSON
#'
#' @param data Data.frame containing longitude and latitude columns.
#' @param path Output `.geojson` file path.
#' @param lon_col Longitude column name.
#' @param lat_col Latitude column name.
#' @examples
#' if (requireNamespace("jsonlite", quietly = TRUE)) {
#'   stations <- data.frame(
#'     device_sn = c("z6-001", "z6-002"),
#'     lon = c(80.40, 80.42),
#'     lat = c(9.32, 9.34),
#'     value = c(0.26, 0.30)
#'   )
#'   out <- file.path(tempdir(), "stations.geojson")
#'   zcp_export_geojson(stations, path = out, lon_col = "lon", lat_col = "lat")
#' }
#' @export
zcp_export_geojson <- function(data, path, lon_col = "lon", lat_col = "lat") {
  stopifnot(is.data.frame(data), lon_col %in% names(data), lat_col %in% names(data))
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Package 'jsonlite' is required for zcp_export_geojson().", call. = FALSE)
  }
  features <- lapply(seq_len(nrow(data)), function(i) {
    row <- as.list(data[i, , drop = FALSE])
    list(
      type = "Feature",
      geometry = list(type = "Point", coordinates = c(row[[lon_col]], row[[lat_col]])),
      properties = row
    )
  })
  fc <- list(type = "FeatureCollection", features = features)
  jsonlite::write_json(fc, path, auto_unbox = TRUE, pretty = TRUE)
  invisible(path)
}
