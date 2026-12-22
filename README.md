# zentraRplus

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT) [![R](https://github.com/Mayooran1987/zentraRplus/actions/workflows/r.yml/badge.svg)](https://github.com/Mayooran1987/zentraRplus/actions/workflows/r.yml)
<!-- badges: end -->

**Ecohydrology, QA/QC, Modeling, and Governance for ZENTRA**

`zentraRplus` extends `zentraR` with **50+ modular, dependency-lite R functions** for environmental sensor data engineering, ecohydrological analysis, numerical weather prediction (NWP) calibration, extreme-value modeling, operational alerting, and FAIR data governance.

Originally developed to power the **Ariviyal Nagar Weather Station (ANWS)** research dashboard in Northern Province, Sri Lanka, `zentraRplus` decouples every analytical, modeling, and operational workflow into reusable, testable functions that anyone can run on their own ZENTRA Cloud loggers (`ATMOS 41`, `TEROS 12`, etc.) or external gridded weather feeds.

---

## Table of Contents

1. [Key Highlights](#key-highlights)
2. [Installation](#installation)
3. [Data Schema & Conventions](#data-schema--conventions)
4. [Architecture & Module Overview](#architecture--module-overview)
5. [End-to-End Workflow Examples](#end-to-end-workflow-examples)
   - [1. QA/QC & Gap Handling](#1-qaqc--gap-handling)
   - [2. Hybrid Station-Calibrated NWP Forecast](#2-hybrid-station-calibrated-nwp-forecast)
   - [3. Short-Term Return Levels (Gumbel Fit)](#3-short-term-return-levels-gumbel-fit)
   - [4. Station Alerts, Heat Index, UV/AQI & Advisories](#4-station-alerts-heat-index-uvaqi--advisories)
   - [5. External APIs: Open-Meteo & RainViewer](#5-external-apis-open-meteo--rainviewer)
   - [6. Storage, Exports & Fleet Health](#6-storage-exports--fleet-health)
   - [7. Visualization & Dashboard Helpers](#7-visualization--dashboard-helpers)
6. [Security & API Key Best Practices](#security--api-key-best-practices)
7. [Development, Testing & Documentation](#development-testing--documentation)
8. [Roadmap](#roadmap)
9. [Contributing & Citation](#contributing--citation)
10. [Author & License](#author--license)

---

## Key Highlights

* **Dependency-Lite Core:** Relies strictly on base R (`stats`, `utils`, `graphics`, `tools`) and `zentraR`—making it fast to install and easy to deploy on servers, CI/CD pipelines, and edge devices.
* **Graceful Optional Integrations:** Heavyweight storage and HTTP backends (`arrow`, `DBI`, `duckdb`, `RSQLite`, `jsonlite`, `httr2`, `ggplot2`, `rmarkdown`, `knitr`) are kept in `Suggests` and checked at runtime via `requireNamespace()`.
* **Operational-to-Research Bridge:** Covers the full lifecycle from raw logger ingestion → automated QA/QC → ecohydrological modeling → real-time alerting & advisories → FAIR archival packaging.
* **API & Schema Interoperability:** Built-in converters map external `Open-Meteo` forecasts directly into the exact `zentraR` data frame schema so NWP and physical sensor streams can be harmonized seamlessly.

---

## Installation

### From Local Source

```r
# install.packages("devtools")
devtools::install(".")
```

### From GitHub

```r
# install.packages("devtools")
devtools::install_github("Mayooran/zentraRplus")
```

### Optional Backends

Install only the optional packages you need for storage, exports, or live API requests:

```r
# Columnar / embedded database storage
install.packages(c("arrow", "DBI", "duckdb", "RSQLite"))

# External weather / radar APIs (Open-Meteo, RainViewer)
install.packages(c("httr2", "jsonlite"))

# Enhanced plotting & vignettes
install.packages(c("ggplot2", "rmarkdown", "knitr"))
```

---

## Data Schema & Conventions

Most functions accept standard `data.frame` objects returned by `zentraR::zc_get_readings()` or converted via `zcp_om_to_zentra()`. Key conventions used across the package:

* **Timestamps:** Stored internally in UTC (`POSIXct`, `tz = "UTC"`) as `timestamp_utc` or `datetime`; convert for display using `zcp_convert_tz(dt, tz = "Asia/Colombo")`.
* **Measurements & Values:** Long-format numeric `value` column paired with `measurement` (e.g., `"Air Temperature"`, `"Relative Humidity"`, `"Water Content"`), `port_num`, and `unit`.
* **Naming Prefix:** All exported functions use the `zcp_` prefix (for *ZENTRA Cloud Plus*) to prevent namespace collisions with `zentraR` (`zc_`).

---

## Architecture & Module Overview

| Module | Source File | Exported Functions |
| :--- | :--- | :--- |
| **QA/QC & Data Cleaning** | `R/qa_qc.R` | `zcp_flag_qc()`, `zcp_find_gaps()`, `zcp_impute_gaps()`, `zcp_convert_units()`, `zcp_apply_calibration()` |
| **Aggregation & Analytics** | `R/analytics.R` | `zcp_aggregate()`, `zcp_integrate_profile()`, `zcp_calc_indices()`, `zcp_detect_anomalies()`, `zcp_compare_devices()`, `zcp_return_levels()`, `zcp_heat_index()`, `zcp_classify_uv()`, `zcp_classify_aqi()` |
| **Storage & Exports** | `R/storage.R` | `zcp_store_parquet()`, `zcp_store_duckdb()`, `zcp_store_sqlite()`, `zcp_snapshot()`, `zcp_validate_schema()`, `zcp_export_netcdf()`, `zcp_export_geojson()` |
| **Visualization & Reporting** | `R/viz_reports.R` | `zcp_plot_ts()`, `zcp_plot_profile()`, `zcp_health_report()`, `zcp_plot_coverage()`, `zcp_wmo_lookup()`, `zcp_sensor_color()`, `zcp_hex_to_rgba()`, `zcp_port_label()`, `zcp_convert_tz()` |
| **Operations & Alerting** | `R/ops.R` | `zcp_check_alerts()`, `zcp_schedule_sync()`, `zcp_clean_error()`, `zcp_fetch_radar_frames()`, `zcp_evaluate_alerts()`, `zcp_activity_advisories()` |
| **Ecohydrology** | `R/ecohydrology.R` | `zcp_soil_water_balance()`, `zcp_estimate_field_capacity()`, `zcp_wetting_front_velocity()`, `zcp_root_zone_depletion()`, `zcp_thermal_diffusivity()` |
| **Modeling & Anomaly Detection** | `R/modeling.R` | `zcp_forecast_moisture()`, `zcp_detect_changepoints()`, `zcp_multivariate_anomaly()`, `zcp_sensor_drift_ml()`, `zcp_impute_multivariate()`, `zcp_calibrate_nwp_hybrid()` |
| **Spatial & Network Intelligence** | `R/spatial_network.R` | `zcp_spatial_interpolate()`, `zcp_virtual_sensor()`, `zcp_optimal_placement()`, `zcp_harmonize_networks()`, `zcp_event_segmentation()`, `zcp_om_to_zentra()`, `zcp_fetch_openmeteo()`, `zcp_fetch_openmeteo_uv()`, `zcp_fetch_openmeteo_aqi()` |
| **Governance & Reproducibility** | `R/governance.R` | `zcp_uncertainty_budget()`, `zcp_audit_trail()`, `zcp_battery_rul()`, `zcp_sync_diff()`, `zcp_export_fair_package()` |

---

## End-to-End Workflow Examples

### 1. QA/QC & Gap Handling

```r
library(zentraRplus)

# Flag range, spike, and flatline issues
qc_df <- zcp_flag_qc(readings_df)

# Detect and impute missing intervals
gaps <- zcp_find_gaps(qc_df)
clean_df <- zcp_impute_gaps(qc_df)
```

### 2. Hybrid Station-Calibrated NWP Forecast

Combine an hour-of-day (diurnal) bias correction ($w_d = 0.70$) with an exponentially decaying latest-residual persistence term ($w_p = 0.30, \tau = 3\text{ h}$) to locally calibrate raw NWP forecasts:

```r
t_seq <- seq.POSIXt(
  as.POSIXct("2026-06-01 00:00:00", tz = "UTC"),
  by = "1 hour", length.out = 24
)
nwp <- 26 + 5 * sin(seq(0, 2 * pi, length.out = 24))
obs <- nwp + 1.2 + rnorm(24, sd = 0.2)

cal <- zcp_calibrate_nwp_hybrid(
  obs_time  = t_seq[1:12],
  obs_value = obs[1:12],
  nwp_time  = t_seq,
  nwp_value = nwp,
  wd = 0.70, wp = 0.30, tau = 3.0
)

cal$is_calibrated
cal$bias
cal$rmse
```

### 3. Short-Term Return Levels (Gumbel Fit)

Estimate short-term extreme values from hourly block maxima using empirical Weibull plotting positions and a method-of-moments Gumbel distribution fit:

```r
df <- data.frame(
  timestamp_utc = seq.POSIXt(
    as.POSIXct("2026-06-01 00:00:00", tz = "UTC"),
    by = "1 hour", length.out = 48
  ),
  value = 28 + rnorm(48, sd = 2.5)
)

rl <- zcp_return_levels(df, periods_hr = c(2, 6, 12, 24, 48, 72, 168))
rl$summary
```

### 4. Station Alerts, Heat Index, UV/AQI & Advisories

```r
# Compute NOAA Rothfusz heat index (Celsius)
zcp_heat_index(temp_c = c(24, 30, 35), rh = c(60, 70, 65))

# Classify WHO UV index and US EPA AQI risk bands
zcp_classify_uv(7.2)
zcp_classify_aqi(42)

# Evaluate multi-hazard station alerts
zcp_evaluate_alerts(
  temp = 33.5, rh = 72, solar = 650,
  wind_spd = 3.2, gust_spd = 5.1,
  precip_3h = 0, vwc_10cm = 0.16
)

# Generate field & outdoor activity advisories
zcp_activity_advisories(
  temp = 27.5, rh = 68, solar = 520,
  wind_spd = 2.1, gust_spd = 3.5,
  precip_3h = 0, vwc_10cm = 0.19
)
```

### 5. External APIs: Open-Meteo & RainViewer

```r
# Fetch Open-Meteo forecast directly in the zentraR readings schema
fc_df <- zcp_fetch_openmeteo(
  lat = 9.3183, lon = 80.3999,
  timezone = "Asia/Colombo",
  as_zentra = TRUE,
  loc_name = "AriviyalNagar"
)

# Fetch UV Index and Air Quality (CAMS)
uv_dat <- zcp_fetch_openmeteo_uv(lat = 9.3183, lon = 80.3999, timezone = "Asia/Colombo")
aq_dat <- zcp_fetch_openmeteo_aqi(lat = 9.3183, lon = 80.3999, timezone = "Asia/Colombo")

# Fetch live precipitation radar metadata (RainViewer, no API key required)
radar <- zcp_fetch_radar_frames()
head(radar$frames)
```

### 6. Storage, Exports & Fleet Health

```r
# Check threshold alerts & generate a cron sync command
zcp_check_alerts(data.frame(value = c(0.24, 0.21, 0.14)), min_thresh = 0.18, max_thresh = 0.45)
zcp_schedule_sync(store_path = "zentra_data.rds", schedule = "0 * * * *")

# Clean ANSI escape codes from API/terminal errors
zcp_clean_error("\033[31mError 429: Rate limit\033[0m")

# Generate fleet health summary
ts <- seq.POSIXt(as.POSIXct("2026-06-01 00:00:00", tz = "UTC"), by = "1 hour", length.out = 5)
fleet_df <- data.frame(
  device_sn = c("z6-001", "z6-001", "z6-001", "z6-002", "z6-002"),
  timestamp_utc = ts
)
zcp_health_report(fleet_df)
```

### 7. Visualization & Dashboard Helpers

```r
# Plot time series with QC flags
ts_df <- data.frame(
  timestamp_utc = seq.POSIXt(
    as.POSIXct("2026-06-01 00:00:00", tz = "UTC"),
    by = "1 hour", length.out = 10
  ),
  value = c(0.24, 0.25, 0.26, 0.85, 0.25, 0.24, 0.23, 0.23, 0.22, 0.22),
  qc_pass = c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE)
)
zcp_plot_ts(ts_df, title = "Soil Moisture with QC Flags")

# Plot soil depth profile
prof <- data.frame(depth_cm = c(10, 20, 30, 60), value = c(0.22, 0.26, 0.30, 0.34))
zcp_plot_profile(prof, title = "VWC Soil Depth Profile")

# Lookup WMO weather codes, measurement colors, port labels & timezones
zcp_wmo_lookup(61)
zcp_sensor_color("Air Temperature")
zcp_hex_to_rgba("#0ea5e9", alpha = 0.25)
zcp_port_label(1:4)
zcp_convert_tz(as.POSIXct("2026-06-01 00:00:00", tz = "UTC"), tz = "Asia/Colombo")
```

---

## Security & API Key Best Practices

Never hardcode your ZENTRA Cloud API key inside scripts, Shiny apps, or package source files. Instead, store it in your user-level `~/.Renviron`:

```env
ZENTRACLOUD_API_KEY="your_secret_token_here"
```

Then load it inside your R session:

```r
zentraR::zc_set_key(Sys.getenv("ZENTRACLOUD_API_KEY"))
```

---

## Development, Testing & Documentation

```r
# Regenerate NAMESPACE and man/*.Rd files
devtools::document()

# Run all package examples
devtools::run_examples()

# Run full R CMD check
devtools::check()

# Build PDF reference manual
tools::Rd2pdf(".", output = file.path(tempdir(), "zentraRplus_manual.pdf"), force = TRUE)
```

---

## Roadmap

* [x] Core QA/QC, gap detection, imputation, and unit conversion
* [x] Ecohydrology, Gumbel return-level analysis, and NWP hybrid calibration
* [x] Open-Meteo & RainViewer API clients with schema harmonization
* [x] Station alerts, heat index, UV/AQI risk bands, and activity advisories
* [ ] Vignettes covering full ecohydrology and Shiny integration workflows
* [ ] CRAN submission prep and automated GitHub Actions CI checks

---

## Contributing & Citation

Contributions, bug reports, and feature requests are welcome via GitHub Issues and Pull Requests. If you use `zentraRplus` in published research, please cite:

```bibtex
@Manual{thevaraja2026zentrarplus,
  title  = {zentraRplus: Ecohydrology, QA/QC, Modeling, and Governance for ZENTRA},
  author = {Mayooran Thevaraja},
  year   = {2026},
  note   = {R package version 0.2.0},
  email  = {mayooran@eng.jfn.ac.lk}
}
```

---

## Author & License

**Author & Maintainer:** Mayooran Thevaraja  
**Email:** `mayooran@eng.jfn.ac.lk`  
**License:** MIT + file `LICENSE`
