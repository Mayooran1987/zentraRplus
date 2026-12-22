test_that("zcp_flag_qc flags range, spikes, and flatlines", {
  df <- data.frame(
    timestamp_utc = seq.POSIXt(as.POSIXct("2026-01-01 00:00:00", tz = "UTC"), by = "15 min", length.out = 8),
    value = c(10, 10, 10, 10, 10, 10, 50, -5)
  )
  res <- zcp_flag_qc(df, min_val = 0, max_val = 40, spike_thresh = 20, flatline_n = 6L)
  expect_true(all(res$qc_flatline_flag[1:6]))
  expect_true(res$qc_spike_flag[7])
  expect_true(res$qc_range_flag[7])
  expect_true(res$qc_range_flag[8])
})

test_that("zcp_convert_units converts C to F accurately", {
  df <- data.frame(value = c(0, 100), units = "C")
  res <- zcp_convert_units(df, from = "C", to = "F")
  expect_equal(res$value, c(32, 212))
  expect_equal(res$units, c("F", "F"))
})

test_that("zcp_calc_indices computes VPD and dew point", {
  res <- zcp_calc_indices(temp_c = 25, rh_pct = 50)
  expect_true(res$vpd_kpa > 1.5 && res$vpd_kpa < 1.7)
  expect_true(res$dew_point_c > 13 && res$dew_point_c < 15)
})
