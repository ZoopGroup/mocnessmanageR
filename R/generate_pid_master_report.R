#' @title Generate interactive PID/master comparison report
#' @description Render a single-file HTML review artifact from
#'   [compare_pid_master()] output using Quarto and `DT`.
#'
#' @param comparison_result A result object from [compare_pid_master()]. If
#'   `NULL`, comparison is computed from provided inputs.
#' @param output_file Output HTML file path.
#' @param title Report title.
#' @param quiet Passed to `quarto::quarto_render()`.
#' @param ... Arguments forwarded to [compare_pid_master()] when
#'   `comparison_result` is `NULL`.
#'
#' @return Invisibly returns the output file path.
#' @export
generate_pid_master_report <- function(
    comparison_result = NULL,
    output_file = "pid_master_review.html",
    title = "PID vs Master Review",
    quiet = TRUE,
    ...) {
  if (!requireNamespace("quarto", quietly = TRUE)) {
    stop("Package `quarto` is required for report rendering.")
  }

  if (!requireNamespace("DT", quietly = TRUE)) {
    stop("Package `DT` is required for report rendering.")
  }

  if (is.null(comparison_result)) {
    comparison_result <- compare_pid_master(...)
  }

  if (!inherits(comparison_result, "pid_master_comparison")) {
    stop("`comparison_result` must be output from compare_pid_master().")
  }

  template <- system.file("quarto", "pid_master_review.qmd", package = "mocnessmanageR")
  if (template == "") {
    stop("Could not find report template in inst/quarto.")
  }

  output_file <- normalizePath(output_file, winslash = "/", mustWork = FALSE)
  output_dir <- dirname(output_file)
  output_name <- basename(output_file)

  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  payload_path <- tempfile(fileext = ".rds")
  on.exit(unlink(payload_path), add = TRUE)

  saveRDS(
    list(
      comparison = comparison_result$comparison,
      key_status_summary = comparison_result$key_status_summary,
      field_summary = comparison_result$field_summary,
      ambiguous_keys = comparison_result$ambiguous_keys,
      compare_map = comparison_result$compare_map,
      title = title
    ),
    payload_path
  )

  quarto::quarto_render(
    input = template,
    output_file = output_name,
    execute_params = list(
      comparison_rds = payload_path,
      report_title = title
    ),
    quarto_args = c("--output-dir", output_dir),
    quiet = quiet
  )

  invisible(output_file)
}
