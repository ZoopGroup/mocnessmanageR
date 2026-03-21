# mocnessmanageR

Tools for comparing `ecotaxaLoadR::summarize_pid()` output against
`ecotaxaLoadR::build_master()` output, flagging discrepancies, and generating a
review-ready interactive HTML report.

## Local co-development with ecotaxaLoadR

Open both repositories in one VS Code workspace (multi-root):

```bash
cd ~/localRepos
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

## Example

```r
pid <- ecotaxaLoadR::load_pid_files("path/to/pid")
pid_summary <- ecotaxaLoadR::summarize_pid(pid, conflict_mode = "expand_rows")

pro <- ecotaxaLoadR::load_pro_files("path/to/pro")
hex <- ecotaxaLoadR::load_hex_files("path/to/hex")
master <- ecotaxaLoadR::build_master(pro, hex)

comparison <- mocnessmanageR::compare_pid_master(
  pid_summary = pid_summary,
  master = master
)

mocnessmanageR::generate_pid_master_report(
  comparison_result = comparison,
  output_file = "pid_master_review.html"
)
```
