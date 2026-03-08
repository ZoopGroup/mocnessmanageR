#' @title Generate interactive PID/master comparison report
#' @description Render a single-file HTML review artifact from
#'   [mocnessmanageR::compare_pid_master()] output using Quarto and `DT`.
#'
#' @details
#' The report includes:
#' \itemize{
#' \item A main interactive DT table with paired PID/master fields.
#' \item Color coding for compared cells when both values are present:
#'   \itemize{
#'   \item yellow: text/date mismatch or numeric difference < 10%
#'   \item orange: numeric difference >= 10% and < 90%
#'   \item red: numeric difference >= 90%
#'   }
#' \item No color when values match or when either side is missing (`NA`).
#' \item `pid_scan_id` display truncated with ellipsis in the table UI.
#' \item Additional summary tables shown below the main table.
#' }
#'
#' @param comparison_result A result object from
#'   [mocnessmanageR::compare_pid_master()]. If
#'   `NULL`, comparison is computed from provided inputs.
#' @param output_file Output HTML file path. If `NULL`, defaults to
#'   `C:/Windows/Temp/pid_master_review.html` on Windows and
#'   `/tmp/pid_master_review.html` on Unix-like systems.
#' @param title Report title. Default is `NULL`.
#' @param quiet Passed to `quarto::quarto_render()`.
#' @param ... Arguments forwarded to [mocnessmanageR::compare_pid_master()] when
#'   `comparison_result` is `NULL`.
#'
#' @return Invisibly returns the output file path.
#' @export
generate_pid_master_report <- function(
    comparison_result = NULL,
  output_file = NULL,
    title = NULL,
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

  if (!is.data.frame(comparison_result$comparison)) {
    stop("`comparison_result$comparison` must be a data frame.")
  }

  compare_map <- comparison_result$compare_map
  if (is.null(compare_map) || !is.data.frame(compare_map)) {
    cli::cli_warn("`comparison_result$compare_map` missing; using default compare map.")
    compare_map <- .default_compare_map()
  }

  if (is.null(output_file)) {
    output_file <- .default_report_output_path()
  }

  template <- system.file("quarto", "pid_master_review.qmd", package = "mocnessmanageR")
  if (template == "") {
    stop("Could not find report template in inst/quarto.")
  }

  output_dir <- dirname(output_file)
  if (identical(output_dir, ".")) {
    output_dir <- getwd()
  }
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  output_name <- basename(output_file)
  output_file <- file.path(output_dir, output_name)

  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  payload_path <- tempfile(fileext = ".rds")
  on.exit(unlink(payload_path), add = TRUE)

  saveRDS(
    list(
      comparison = comparison_result$comparison,
      compare_map = compare_map,
      key_status_summary = comparison_result$key_status_summary,
      field_summary = comparison_result$field_summary,
      ambiguous_keys = comparison_result$ambiguous_keys,
      title = title
    ),
    payload_path
  )

  quarto::quarto_render(
    input = template,
    output_file = output_name,
    execute_params = list(
      comparison_rds = payload_path,
      report_title = if (is.null(title)) "" else title
    ),
    quarto_args = c("--output-dir", output_dir),
    quiet = quiet
  )

  invisible(output_file)
}


.default_report_output_path <- function() {
  if (.Platform$OS.type == "windows") {
    return(file.path("C:/Windows/Temp", "pid_master_review.html"))
  }

  file.path("/tmp", "pid_master_review.html")
}
