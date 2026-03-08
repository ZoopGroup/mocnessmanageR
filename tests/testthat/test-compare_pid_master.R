testthat::test_that("compare_pid_master computes key statuses and field flags", {
  pid_summary <- tibble::tibble(
    sample_id = c("s1", "s2", "s3"),
    scan_id = c("scan1", "scan2", "scan3"),
    has_conflict = c(FALSE, TRUE, FALSE),
    ship = c("Sally Ride", "Sally Ride", "Sally Ride"),
    project = c("proj", "proj", "proj"),
    station = c("st1", "st2", "st3"),
    cruise = c("sr2408", "sr2408", "sr2408"),
    tow = c(1, 2, 4),
    net = c(1, 1, 1),
    sample_date = c("2024-01-01", "2024-01-02", "2024-01-04"),
    latitude = c(30.0000, 31.0000, 32.0),
    longitude = c(-120.0000, -121.0000, -123.0),
    min_depth = c(10, 20, 30),
    max_depth = c(100, 200, 300),
    netmesh = c(333, 333, 333),
    netsurf = c(0.5, 0.5, 0.5),
    volume_filtered = c(10, 12, 14)
  )

  master <- tibble::tibble(
    vessel = c("Sally Ride", "Sally Ride", "Sally Ride"),
    cruise = c("SR2408", "SR2408", "SR2408"),
    tow = c(1, 2, 3),
    net = c(1, 1, 1),
    lat_decimal = c(30.00005, 31.5, 40),
    long_decimal = c(-120.00001, -121.0, -122),
    min_depth = c(10.0, 20.0, 5.0),
    max_depth = c(100.0, 200.0, 15.0),
    volume_filtered = c(10.1, 15.0, 1.0),
    time_start_gmt = as.POSIXct(c("2024-01-01 00:00:00", "2024-01-02 00:00:00", "2024-01-03 00:00:00"), tz = "UTC"),
    date_start_gmt = as.Date(c("2024-01-01", "2024-01-02", "2024-01-03")),
    time_start_local = as.POSIXct(c("2023-12-31 16:00:00", "2024-01-01 16:00:00", "2024-01-02 16:00:00"), tz = "UTC"),
    is_day = c(TRUE, FALSE, TRUE),
    net_size = c(0.5, 0.5, 0.5)
  )

  out <- mocnessmanageR::compare_pid_master(
    pid_summary = pid_summary,
    master = master,
    tolerances = list(
      latitude = 1e-04,
      longitude = 1e-04,
      depth = 0.1,
      volume = 0.2,
      net_surface = 0.1,
      date_days = 0
    )
  )

  testthat::expect_s3_class(out, "pid_master_comparison")
  testthat::expect_true(all(c("comparison", "key_status_summary", "field_summary") %in% names(out)))

  comp <- out$comparison

  testthat::expect_true(any(comp$key_status == "matched"))
  testthat::expect_true(any(comp$key_status == "pid_only"))
  testthat::expect_true(any(comp$key_status == "master_only"))
  testthat::expect_true(any(comp$pid_has_conflict))
  testthat::expect_true(any(comp$is_discrepancy))
  testthat::expect_true("master_is_day" %in% names(comp))
  testthat::expect_true(all(c("pid_sample_id", "pid_scan_id") %in% names(comp)))
  testthat::expect_false("pid_project" %in% names(comp))
  testthat::expect_false("pid_station" %in% names(comp))

  master_only_rows <- comp |>
    dplyr::filter(key_status == "master_only")

  testthat::expect_true(all(is.na(master_only_rows$pid_has_conflict)))

  sample_date_block <- c(
    "pid_sample_date",
    "master_date_start_gmt",
    "delta_sample_date_days",
    "match_sample_date"
  )

  sample_date_positions <- match(sample_date_block, names(comp))
  testthat::expect_false(any(is.na(sample_date_positions)))
  testthat::expect_true(all(diff(sample_date_positions) == 1))

  tow1 <- comp |>
    dplyr::filter(key_tow == 1, key_net == 1)

  testthat::expect_true(all(tow1$match_latitude))
  testthat::expect_true(all(abs(tow1$delta_latitude) <= 1e-04))
  testthat::expect_true(all(tow1$match_cruise %in% TRUE))
})


testthat::test_that("compare_pid_master flags ambiguous tow/net matches", {
  pid_summary <- tibble::tibble(
    sample_id = c("s1", "s1b"),
    scan_id = c("scan1", "scan1b"),
    has_conflict = c(FALSE, FALSE),
    ship = c("Sally Ride", "Sally Ride"),
    project = c("proj", "proj"),
    station = c("st1", "st1"),
    cruise = c("sr2408", "sr2408"),
    tow = c(1, 1),
    net = c(1, 1),
    sample_date = c("2024-01-01", "2024-01-01"),
    latitude = c(30, 30),
    longitude = c(-120, -120),
    min_depth = c(10, 10),
    max_depth = c(100, 100),
    netmesh = c(333, 333),
    netsurf = c(0.5, 0.5),
    volume_filtered = c(10, 10)
  )

  master <- tibble::tibble(
    vessel = c("Sally Ride", "Sally Ride"),
    cruise = c("sr2408", "sr2408"),
    tow = c(1, 1),
    net = c(1, 1),
    lat_decimal = c(30, 30),
    long_decimal = c(-120, -120),
    min_depth = c(10, 10),
    max_depth = c(100, 100),
    volume_filtered = c(10, 10),
    time_start_gmt = as.POSIXct(c("2024-01-01 00:00:00", "2024-01-01 00:05:00"), tz = "UTC"),
    date_start_gmt = as.Date(c("2024-01-01", "2024-01-01")),
    time_start_local = as.POSIXct(c("2023-12-31 16:00:00", "2023-12-31 16:05:00"), tz = "UTC"),
    is_day = c(TRUE, TRUE),
    net_size = c(0.5, 0.5)
  )

  testthat::expect_warning(
    out <- mocnessmanageR::compare_pid_master(pid_summary = pid_summary, master = master),
    "Ambiguous"
  )

  testthat::expect_true(any(out$comparison$key_status == "ambiguous_match"))
  testthat::expect_gt(nrow(out$ambiguous_keys), 0)
})


testthat::test_that("compare_pid_master uses NA for match and delta when either side is missing", {
  pid_summary <- tibble::tibble(
    sample_id = c("s1", "s2"),
    scan_id = c("scan1", "scan2"),
    has_conflict = c(FALSE, FALSE),
    ship = c("Sally Ride", "Sally Ride"),
    project = c("proj", "proj"),
    station = c("st1", "st2"),
    cruise = c("sr2408", "sr2408"),
    tow = c(1, 2),
    net = c(1, 1),
    sample_date = c("2024-01-01", "2024-01-02"),
    latitude = c(30, NA),
    longitude = c(-120, -121),
    min_depth = c(10, 20),
    max_depth = c(100, 200),
    netmesh = c(333, 333),
    netsurf = c(0.5, 0.5),
    volume_filtered = c(10, NA)
  )

  master <- tibble::tibble(
    vessel = c("Sally Ride", "Sally Ride"),
    cruise = c("SR2408", "SR2408"),
    tow = c(1, 2),
    net = c(1, 1),
    lat_decimal = c(30, 31),
    long_decimal = c(-120, -121),
    min_depth = c(10, 20),
    max_depth = c(100, 200),
    volume_filtered = c(10, 12),
    time_start_gmt = as.POSIXct(c("2024-01-01 00:00:00", "2024-01-02 00:00:00"), tz = "UTC"),
    date_start_gmt = as.Date(c("2024-01-01", NA)),
    time_start_local = as.POSIXct(c("2023-12-31 16:00:00", "2024-01-01 16:00:00"), tz = "UTC"),
    is_day = c(TRUE, TRUE),
    net_size = c(0.5, 0.5)
  )

  out <- mocnessmanageR::compare_pid_master(pid_summary = pid_summary, master = master)
  comp <- out$comparison

  row2 <- comp |>
    dplyr::filter(key_tow == 2, key_net == 1)

  testthat::expect_true(is.na(row2$match_latitude))
  testthat::expect_true(is.na(row2$delta_latitude))
  testthat::expect_true(is.na(row2$match_sample_date))
  testthat::expect_true(is.na(row2$delta_sample_date_days))
  testthat::expect_true(is.na(row2$match_volume_filtered))
  testthat::expect_true(is.na(row2$delta_volume_filtered))
})
