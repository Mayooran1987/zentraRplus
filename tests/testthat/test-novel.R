test_that("zcp_estimate_field_capacity returns ordered thresholds", {
  vwc <- seq(0.10, 0.45, length.out = 50)
  res <- zcp_estimate_field_capacity(vwc)
  expect_true(res$pwp < res$field_capacity)
  expect_true(res$field_capacity <= res$saturation)
  expect_true(res$awc > 0)
})

test_that("zcp_root_zone_depletion flags irrigation correctly", {
  res <- zcp_root_zone_depletion(c(0.30, 0.15), fc = 0.30, pwp = 0.12, root_depth_mm = 500, mad_frac = 0.5)
  expect_false(res$irrigate[1])
  expect_true(res$irrigate[2])
})

test_that("zcp_detect_changepoints identifies step shift", {
  x <- c(rep(10, 20), rep(25, 20))
  res <- zcp_detect_changepoints(x, thresh = 4)
  expect_true(length(res$indices) > 0)
})

test_that("zcp_battery_rul computes remaining days on decaying voltage", {
  ts <- seq.POSIXt(as.POSIXct("2026-01-01", tz = "UTC"), by = "1 day", length.out = 10)
  v <- seq(4.0, 3.82, length.out = 10)
  res <- zcp_battery_rul(ts, v, cutoff_v = 3.2)
  expect_true(res$slope_v_per_day < 0)
  expect_true(is.finite(res$est_days_remaining))
})

test_that("zcp_audit_trail appends reproducible log entries", {
  df <- data.frame(a = 1:3)
  df <- zcp_audit_trail(df, "step1", "initial")
  df <- zcp_audit_trail(df, "step2", "filtered")
  expect_equal(nrow(attr(df, "audit_trail")), 2L)
})
