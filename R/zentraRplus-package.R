#' zentraRplus: Ecohydrology, QA/QC, Modeling, and Governance for ZENTRA
#'
#' Extends the 'zentraR' package with 50+ modular, dependency-lite functions
#' for environmental sensor data engineering, ecohydrology, extreme-value and
#' NWP modeling, operational alerting, and FAIR data governance.
#'
#' Originally developed for the Ariviyal Nagar Weather Station (ANWS) research
#' platform, all functions are generalized so users can apply them to any
#' ZENTRA Cloud logger fleet (e.g., ATMOS 41, TEROS 12) or external gridded
#' weather feed.
#'
#' @section Modules & Exported Functions:
#' \itemize{
#'   \item \strong{QA/QC & Data Cleaning} (\code{R/qa_qc.R}):
#'     \code{\link{zcp_flag_qc}}, \code{\link{zcp_find_gaps}},
#'     \code{\link{zcp_impute_gaps}}, \code{\link{zcp_convert_units}},
#'     \code{\link{zcp_apply_calibration}}
#'   \item \strong{Aggregation & Analytics} (\code{R/analytics.R}):
#'     \code{\link{zcp_aggregate}}, \code{\link{zcp_integrate_profile}},
#'     \code{\link{zcp_calc_indices}}, \code{\link{zcp_detect_anomalies}},
#'     \code{\link{zcp_compare_devices}}, \code{\link{zcp_return_levels}},
#'     \code{\link{zcp_heat_index}}, \code{\link{zcp_classify_uv}},
#'     \code{\link{zcp_classify_aqi}}
#'   \item \strong{Storage & Exports} (\code{R/storage.R}):
#'     \code{\link{zcp_store_parquet}}, \code{\link{zcp_store_duckdb}},
#'     \code{\link{zcp_store_sqlite}}, \code{\link{zcp_snapshot}},
#'     \code{\link{zcp_validate_schema}}, \code{\link{zcp_export_netcdf}},
#'     \code{\link{zcp_export_geojson}}
#'   \item \strong{Visualization & Reporting} (\code{R/viz_reports.R}):
#'     \code{\link{zcp_plot_ts}}, \code{\link{zcp_plot_profile}},
#'     \code{\link{zcp_health_report}}, \code{\link{zcp_plot_coverage}},
#'     \code{\link{zcp_wmo_lookup}}, \code{\link{zcp_sensor_color}},
#'     \code{\link{zcp_hex_to_rgba}}, \code{\link{zcp_port_label}},
#'     \code{\link{zcp_convert_tz}}
#'   \item \strong{Operations & Alerting} (\code{R/ops.R}):
#'     \code{\link{zcp_check_alerts}}, \code{\link{zcp_schedule_sync}},
#'     \code{\link{zcp_clean_error}}, \code{\link{zcp_fetch_radar_frames}},
#'     \code{\link{zcp_evaluate_alerts}}, \code{\link{zcp_activity_advisories}}
#'   \item \strong{Ecohydrology} (\code{R/ecohydrology.R}):
#'     \code{\link{zcp_soil_water_balance}},
#'     \code{\link{zcp_estimate_field_capacity}},
#'     \code{\link{zcp_wetting_front_velocity}},
#'     \code{\link{zcp_root_zone_depletion}},
#'     \code{\link{zcp_thermal_diffusivity}}
#'   \item \strong{Modeling & Anomaly Detection} (\code{R/modeling.R}):
#'     \code{\link{zcp_forecast_moisture}},
#'     \code{\link{zcp_detect_changepoints}},
#'     \code{\link{zcp_multivariate_anomaly}},
#'     \code{\link{zcp_sensor_drift_ml}},
#'     \code{\link{zcp_impute_multivariate}},
#'     \code{\link{zcp_calibrate_nwp_hybrid}}
#'   \item \strong{Spatial & Network Intelligence} (\code{R/spatial_network.R}):
#'     \code{\link{zcp_spatial_interpolate}}, \code{\link{zcp_virtual_sensor}},
#'     \code{\link{zcp_optimal_placement}},
#'     \code{\link{zcp_harmonize_networks}},
#'     \code{\link{zcp_event_segmentation}},
#'     \code{\link{zcp_om_to_zentra}}, \code{\link{zcp_fetch_openmeteo}},
#'     \code{\link{zcp_fetch_openmeteo_uv}},
#'     \code{\link{zcp_fetch_openmeteo_aqi}}
#'   \item \strong{Governance & Reproducibility} (\code{R/governance.R}):
#'     \code{\link{zcp_uncertainty_budget}}, \code{\link{zcp_audit_trail}},
#'     \code{\link{zcp_battery_rul}}, \code{\link{zcp_sync_diff}},
#'     \code{\link{zcp_export_fair_package}}
#' }
#'
#' @section Data Schema & Conventions:
#' \itemize{
#'   \item \strong{Function Prefix:} All exported functions use the \code{zcp_}
#'     prefix (for \emph{ZENTRA Cloud Plus}) to avoid namespace collisions with
#'     \code{zentraR} (\code{zc_}).
#'   \item \strong{Timestamps:} Stored internally in UTC (\code{POSIXct},
#'     \code{tz = "UTC"}) as \code{timestamp_utc} or \code{datetime}; convert
#'     for local display with \code{\link{zcp_convert_tz}}.
#'   \item \strong{API Keys:} Store ZENTRA Cloud credentials in
#'     \code{~/.Renviron} as \code{ZENTRACLOUD_API_KEY} and load via
#'     \code{Sys.getenv("ZENTRACLOUD_API_KEY")}.
#' }
#'
#' @section Optional Backends:
#' Core functions rely only on base R (\code{stats}, \code{utils},
#' \code{graphics}, \code{tools}) and \code{zentraR}. Optional integrations are
#' listed in \code{Suggests}:
#' \itemize{
#'   \item \strong{Storage:} \code{arrow} (Parquet), \code{DBI}, \code{duckdb},
#'     \code{RSQLite}.
#'   \item \strong{APIs:} \code{httr2} and \code{jsonlite} (Open-Meteo and
#'     RainViewer).
#'   \item \strong{Reporting:} \code{ggplot2}, \code{rmarkdown}, \code{knitr}.
#' }
#'
#' @examples
#' # Evaluate station weather alerts from live readings
#' zcp_evaluate_alerts(
#'   temp = 33.5, rh = 72, solar = 650,
#'   wind_spd = 3.2, gust_spd = 5.1,
#'   precip_3h = 0, vwc_10cm = 0.16
#' )
#'
#' # Generate field & outdoor activity advisories
#' zcp_activity_advisories(
#'   temp = 27.5, rh = 68, solar = 520,
#'   wind_spd = 2.1, gust_spd = 3.5,
#'   precip_3h = 0, vwc_10cm = 0.19
#' )
#'
#' @seealso
#' Key entry points: \code{\link{zcp_flag_qc}}, \code{\link{zcp_aggregate}},
#' \code{\link{zcp_return_levels}}, \code{\link{zcp_calibrate_nwp_hybrid}},
#' \code{\link{zcp_evaluate_alerts}}, \code{\link{zcp_export_fair_package}}.
#'
"_PACKAGE"

## usethis namespace: start
## usethis namespace: end
NULL
