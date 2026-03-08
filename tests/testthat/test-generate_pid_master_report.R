testthat::test_that("generate_pid_master_report renders html", {
  testthat::skip_if_not_installed("quarto")
  testthat::skip_if_not_installed("DT")

  pid_summary <- tibble::tibble(
    sample_id = c("s1"),
    scan_id = c("scan1"),
    has_conflict = c(FALSE),
    ship = c("Sally Ride"),
    project = c("proj"),
    station = c("st1"),
    cruise = c("sr2408"),
    tow = c(1),
    net = c(1),
    sample_date = c("2024-01-01"),
    latitude = c(30),
    longitude = c(-120),
    min_depth = c(10),
    max_depth = c(100),
    netmesh = c(333),
    netsurf = c(0.5),
    volume_filtered = c(10)
  )

  master <- tibble::tibble(
    vessel = c("Sally Ride"),
    cruise = c("sr2408"),
    tow = c(1),
    net = c(1),
    lat_decimal = c(30),
    long_decimal = c(-120),
    min_depth = c(10),
    max_depth = c(100),
    volume_filtered = c(10),
    time_start_gmt = as.POSIXct(c("2024-01-01 00:00:00"), tz = "UTC"),
    date_start_gmt = as.Date(c("2024-01-01")),
    time_start_local = as.POSIXct(c("2023-12-31 16:00:00"), tz = "UTC"),
    is_day = c(TRUE),
    net_size = c(0.5)
  )

  comparison <- mocnessmanageR::compare_pid_master(pid_summary = pid_summary, master = master)
  outfile <- tempfile(fileext = ".html")

  out_path <- mocnessmanageR::generate_pid_master_report(
    comparison_result = comparison,
    output_file = outfile,
    quiet = TRUE
  )

  testthat::expect_true(file.exists(outfile))
  testthat::expect_true(file.exists(out_path))
})


testthat::test_that("generate_pid_master_report uses OS temp default output", {
  testthat::skip_if_not_installed("quarto")
  testthat::skip_if_not_installed("DT")

  pid_summary <- tibble::tibble(
    sample_id = c("s1"),
    scan_id = c("scan1"),
    has_conflict = c(FALSE),
    ship = c("Sally Ride"),
    project = c("proj"),
    station = c("st1"),
    cruise = c("sr2408"),
    tow = c(1),
    net = c(1),
    sample_date = c("2024-01-01"),
    latitude = c(30),
    longitude = c(-120),
    min_depth = c(10),
    max_depth = c(100),
    netmesh = c(333),
    netsurf = c(0.5),
    volume_filtered = c(10)
  )

  master <- tibble::tibble(
    vessel = c("Sally Ride"),
    cruise = c("sr2408"),
    tow = c(1),
    net = c(1),
    lat_decimal = c(30),
    long_decimal = c(-120),
    min_depth = c(10),
    max_depth = c(100),
    volume_filtered = c(10),
    time_start_gmt = as.POSIXct(c("2024-01-01 00:00:00"), tz = "UTC"),
    date_start_gmt = as.Date(c("2024-01-01")),
    time_start_local = as.POSIXct(c("2023-12-31 16:00:00"), tz = "UTC"),
    is_day = c(TRUE),
    net_size = c(0.5)
  )

  comparison <- mocnessmanageR::compare_pid_master(pid_summary = pid_summary, master = master)

  out_path <- mocnessmanageR::generate_pid_master_report(
    comparison_result = comparison,
    output_file = NULL,
    quiet = TRUE
  )

  expected_dir <- if (.Platform$OS.type == "windows") {
    "C:/Windows/Temp"
  } else {
    "/tmp"
  }

  testthat::expect_true(startsWith(out_path, expected_dir))
  testthat::expect_true(file.exists(out_path))
})


testthat::test_that("generate_pid_master_report supports missing compare_map", {
  testthat::skip_if_not_installed("quarto")
  testthat::skip_if_not_installed("DT")

  pid_summary <- tibble::tibble(
    sample_id = c("s1"),
    scan_id = c("scan1"),
    has_conflict = c(FALSE),
    ship = c("Sally Ride"),
    project = c("proj"),
    station = c("st1"),
    cruise = c("sr2408"),
    tow = c(1),
    net = c(1),
    sample_date = c("2024-01-01"),
    latitude = c(30),
    longitude = c(-120),
    min_depth = c(10),
    max_depth = c(100),
    netmesh = c(333),
    netsurf = c(0.5),
    volume_filtered = c(10)
  )

  master <- tibble::tibble(
    vessel = c("Sally Ride"),
    cruise = c("sr2408"),
    tow = c(1),
    net = c(1),
    lat_decimal = c(30),
    long_decimal = c(-120),
    min_depth = c(10),
    max_depth = c(100),
    volume_filtered = c(10),
    time_start_gmt = as.POSIXct(c("2024-01-01 00:00:00"), tz = "UTC"),
    date_start_gmt = as.Date(c("2024-01-01")),
    time_start_local = as.POSIXct(c("2023-12-31 16:00:00"), tz = "UTC"),
    is_day = c(TRUE),
    net_size = c(0.5)
  )

  comparison <- mocnessmanageR::compare_pid_master(pid_summary = pid_summary, master = master)
  comparison$compare_map <- NULL

  outfile <- tempfile(fileext = ".html")

  testthat::expect_warning(
    out_path <- mocnessmanageR::generate_pid_master_report(
      comparison_result = comparison,
      output_file = outfile,
      title = NULL,
      quiet = TRUE
    ),
    "compare_map"
  )

  testthat::expect_true(file.exists(out_path))
})
