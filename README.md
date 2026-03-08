# mocnessmanageR

`mocnessmanageR` compares:

- `ecotaxaLoadR::summarize_pid()` output (PID-derived metadata), and
- `ecotaxaLoadR::build_master()` output (master tow table),

then produces discrepancy diagnostics and a reviewer-friendly interactive HTML
report.

## Local co-development with ecotaxaLoadR

Open both repositories in one VS Code workspace (multi-root):

```bash
cd ~/parent-dir
code ecotaxaLoadR mocnessmanageR
```

To keep `mocnessmanageR` linked to your local `ecotaxaLoadR` checkout during
development, run:

```r
usethis::use_dev_package("ecotaxaLoadR")
```

## Core functions

- `mocnessmanageR::compare_pid_master()`
- `mocnessmanageR::generate_pid_master_report()`

## What gets compared

Rows are linked by `tow/net` keys (`key_tow`, `key_net`). Compared field pairs:

- `pid_ship` vs `master_vessel`
- `pid_cruise` vs `master_cruise` (case-insensitive)
- `pid_sample_date` vs `master_date_start_gmt`
- `pid_latitude` vs `master_lat_decimal`
- `pid_longitude` vs `master_long_decimal`
- `pid_min_depth` vs `master_min_depth`
- `pid_max_depth` vs `master_max_depth`
- `pid_netsurf` vs `master_net_size`
- `pid_volume_filtered` vs `master_volume_filtered`

Notes:

- `tow/net` are key fields and are not value-compared.
- If either side of a pair is missing (`NA`), `match_*` and `delta_*` are `NA`.
- `pid_has_conflict` is retained from PID rows and is `NA` for `master_only`
  rows.

## HTML report behavior

`generate_pid_master_report()` builds a Quarto + DT report with:

- an interactive main table,
- PID/master cell highlighting for mismatches,
- `pid_scan_id` display truncation with ellipsis,
- subtle summary tables below the main table.

Color rules (only when both values are present):

- Yellow: text/date mismatch, or numeric difference `< 10%`
- Orange: numeric difference `>= 10%` and `< 90%`
- Red: numeric difference `>= 90%`
- No color: values match, or one/both values are `NA`


## example workflow

```r
pid <- ecotaxaLoadR::load_pid_files("path/to/pid")
pid_summary <- ecotaxaLoadR::summarize_pid(pid, conflict_mode = "expand_rows")

pro    <- ecotaxaLoadR::load_pro_files("path/to/pro")
hex    <- ecotaxaLoadR::load_hex_files("path/to/hex")
master <- ecotaxaLoadR::build_master(pro, hex)

comparison <- mocnessmanageR::compare_pid_master(
  pid_summary = pid_summary,
  master      = master
)

mocnessmanageR::generate_pid_master_report(
  comparison_result = comparison,
  output_file       = "/tmp/pid_master_review.html"
)
```

If `output_file = NULL`, the default output path is:

- `C:/Windows/Temp/pid_master_review.html` on Windows
- `/tmp/pid_master_review.html` on Unix-like systems
