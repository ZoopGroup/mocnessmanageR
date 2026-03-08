#' @title Compare PID summary to master output
#' @description Compare PID summary and master tow outputs using `tow/net`
#'   keys, and compute per-field match flags plus numeric/date deltas.
#'
#' @details
#' Comparison behavior:
#' \itemize{
#' \item Rows are linked by numeric `tow` + `net` keys (`key_tow`, `key_net`).
#' \item Compared fields are `ship/vessel`, `cruise`, `sample_date/date_start_gmt`,
#' `latitude/lat_decimal`, `longitude/long_decimal`, `min_depth`, `max_depth`,
#' `netsurf/net_size`, and `volume_filtered`.
#' \item `cruise` matching is case-insensitive.
#' \item `tow/net` are used as join keys only and are not compared as value pairs.
#' \item `match_*` and `delta_*` values are `NA` when either side is missing.
#' \item `pid_has_conflict` is retained from PID rows (`TRUE/FALSE`) and set to
#' `NA` for `master_only` rows.
#' \item Ambiguous many-to-many key matches are retained and flagged as
#' `ambiguous_match`.
#' }
#'
#' @param pid_summary A data frame from `ecotaxaLoadR::summarize_pid()`. If
#'   `NULL`, `pid_metadata` or `pid_output` must be supplied.
#' @param master A data frame from `ecotaxaLoadR::build_master()`. If `NULL`,
#'   both `pro_data` and `hex_data` must be supplied.
#' @param pid_metadata Metadata table suitable for
#'   `ecotaxaLoadR::summarize_pid()`.
#' @param pid_output Full list output from `ecotaxaLoadR::load_pid_files()`.
#' @param pro_data Data frame suitable for `ecotaxaLoadR::build_master()`.
#' @param hex_data Data frame suitable for `ecotaxaLoadR::build_master()`.
#' @param conflict_mode Conflict mode passed to `ecotaxaLoadR::summarize_pid()`
#'   when PID summary is built internally.
#' @param tolerances Named list of tolerances. Default fields are `latitude`,
#'   `longitude`, `depth`, `volume`, `net_surface`, and `date_days`.
#'
#' @return A named list with elements:
#'   \itemize{
#'   \item `comparison`: row-level compare table with context columns
#'   (`key_tow`, `key_net`, status fields, `master_is_day`, `pid_sample_id`,
#'   `pid_scan_id`) followed by compare blocks ordered as
#'   `pid_*`, `master_*`, `delta_*` (numeric/date only), `match_*`
#'   \item `key_status_summary`: counts by key status
#'   \item `field_summary`: mismatch counts by compared field
#'   \item `ambiguous_keys`: duplicate tow/net keys that created ambiguous rows
#'   }
#'
#' @importFrom dplyr across all_of arrange case_when count distinct filter full_join left_join mutate n n_distinct pull rename_with row_number select summarise
#' @importFrom purrr map reduce
#' @importFrom rlang .data
#' @importFrom tibble tibble
#'
#' @export
compare_pid_master <- function(
    pid_summary = NULL,
    master = NULL,
    pid_metadata = NULL,
    pid_output = NULL,
    pro_data = NULL,
    hex_data = NULL,
    conflict_mode = c("expand_rows", "stop"),
    tolerances = list(
      latitude = 1e-04,
      longitude = 1e-04,
      depth = 0.1,
      volume = 0.1,
      net_surface = 0.1,
      date_days = 0
    )) {
  conflict_mode <- match.arg(conflict_mode)

  pid_tbl <- .resolve_pid_summary(
    pid_summary = pid_summary,
    pid_metadata = pid_metadata,
    pid_output = pid_output,
    conflict_mode = conflict_mode
  )

  master_tbl <- .resolve_master(
    master = master,
    pro_data = pro_data,
    hex_data = hex_data
  )

  .validate_columns(
    data = pid_tbl,
    required = c(
      "sample_id", "scan_id", "has_conflict", "ship", "project", "station",
      "cruise", "tow", "net", "sample_date", "latitude", "longitude",
      "min_depth", "max_depth", "netmesh", "netsurf", "volume_filtered"
    ),
    label = "pid_summary"
  )

  .validate_columns(
    data = master_tbl,
    required = c(
      "vessel", "cruise", "tow", "net", "lat_decimal", "long_decimal",
      "min_depth", "max_depth", "volume_filtered", "date_start_gmt", "net_size"
    ),
    label = "master"
  )

  pid_norm <- .normalize_pid(pid_tbl)
  master_norm <- .normalize_master(master_tbl)

  pid_key_counts <- pid_norm |>
    dplyr::count(.data$key_tow, .data$key_net, name = "pid_key_n")

  master_key_counts <- master_norm |>
    dplyr::count(.data$key_tow, .data$key_net, name = "master_key_n")

  comparison <- pid_norm |>
    dplyr::full_join(master_norm, by = c("key_tow", "key_net"), relationship = "many-to-many") |>
    dplyr::left_join(pid_key_counts, by = c("key_tow", "key_net")) |>
    dplyr::left_join(master_key_counts, by = c("key_tow", "key_net")) |>
    dplyr::mutate(
      key_status = dplyr::case_when(
        !is.na(.data$pid_row_id) & !is.na(.data$master_row_id) &
          (dplyr::coalesce(.data$pid_key_n, 0L) > 1 | dplyr::coalesce(.data$master_key_n, 0L) > 1) ~ "ambiguous_match",
        !is.na(.data$pid_row_id) & !is.na(.data$master_row_id) ~ "matched",
        !is.na(.data$pid_row_id) & is.na(.data$master_row_id) ~ "pid_only",
        TRUE ~ "master_only"
      )
    )

  compare_map <- .default_compare_map()

  comparison <- purrr::reduce(
    seq_len(nrow(compare_map)),
    .init = comparison,
    .f = function(acc, idx) {
      .add_field_comparison(
        data = acc,
        spec = compare_map[idx, , drop = FALSE],
        tolerances = tolerances
      )
    }
  )

  match_cols <- names(comparison)[startsWith(names(comparison), "match_")]

  any_field_mismatch <- if (length(match_cols) == 0) {
    rep(FALSE, nrow(comparison))
  } else {
    comparison |>
      dplyr::transmute(
        dplyr::across(
          dplyr::all_of(match_cols),
          ~ dplyr::case_when(
            is.na(.x) ~ FALSE,
            TRUE ~ !.x
          )
        )
      ) |>
      as.matrix() |>
      apply(MARGIN = 1, FUN = any)
  }

  comparison <- comparison |>
    dplyr::mutate(
      pid_has_conflict = dplyr::case_when(
        is.na(.data$pid_row_id) ~ NA,
        TRUE ~ .data$pid_has_conflict %in% TRUE
      ),
      any_field_mismatch = any_field_mismatch,
      is_discrepancy = .data$key_status != "matched" |
        (.data$pid_has_conflict %in% TRUE) |
        .data$any_field_mismatch,
      discrepancy_level = dplyr::case_when(
        .data$pid_has_conflict %in% TRUE ~ "high",
        .data$key_status == "ambiguous_match" ~ "high",
        .data$is_discrepancy ~ "medium",
        TRUE ~ "none"
      )
    ) |>
    dplyr::arrange(.data$key_tow, .data$key_net, .data$pid_row_id, .data$master_row_id)

  if (any(comparison$key_status == "ambiguous_match", na.rm = TRUE)) {
    cli::cli_warn(
      "Ambiguous tow/net matches detected; all candidate pairs are retained and flagged as {.val ambiguous_match}."
    )
  }

  key_status_summary <- comparison |>
    dplyr::count(.data$key_status, name = "n_rows") |>
    dplyr::arrange(.data$key_status)

  paired_rows <- comparison$key_status %in% c("matched", "ambiguous_match")

  field_summary <- purrr::map(
    compare_map$pid,
    function(pid_field) {
      match_col <- paste0("match_", pid_field)
      match_vals <- comparison[[match_col]]
      n_evaluated <- sum(paired_rows & !is.na(match_vals))
      n_mismatch <- sum(paired_rows & match_vals %in% FALSE, na.rm = TRUE)

      tibble::tibble(
        field = pid_field,
        n_evaluated = n_evaluated,
        n_mismatch = n_mismatch,
        pct_mismatch = if (n_evaluated == 0) NA_real_ else n_mismatch / n_evaluated
      )
    }
  ) |>
    dplyr::bind_rows() |>
    dplyr::arrange(dplyr::desc(.data$n_mismatch), .data$field)

  ambiguous_keys <- comparison |>
    dplyr::filter(.data$key_status == "ambiguous_match") |>
    dplyr::distinct(.data$key_tow, .data$key_net, .data$pid_key_n, .data$master_key_n) |>
    dplyr::arrange(.data$key_tow, .data$key_net)

  comparison_output <- .format_comparison_output(
    comparison = comparison,
    compare_map = compare_map
  )

  result <- list(
    comparison = comparison_output,
    key_status_summary = key_status_summary,
    field_summary = field_summary,
    ambiguous_keys = ambiguous_keys,
    compare_map = compare_map,
    tolerances = tolerances
  )

  class(result) <- c("pid_master_comparison", class(result))

  return(result)
}


.resolve_pid_summary <- function(pid_summary, pid_metadata, pid_output, conflict_mode) {
  if (!is.null(pid_summary)) {
    return(pid_summary)
  }

  if (!requireNamespace("ecotaxaLoadR", quietly = TRUE)) {
    stop("`ecotaxaLoadR` is required to build pid_summary internally.")
  }

  if (!is.null(pid_metadata)) {
    return(ecotaxaLoadR::summarize_pid(pid_metadata, conflict_mode = conflict_mode))
  }

  if (!is.null(pid_output)) {
    return(ecotaxaLoadR::summarize_pid(pid_output, conflict_mode = conflict_mode))
  }

  stop("Supply `pid_summary`, `pid_metadata`, or `pid_output`.")
}


.resolve_master <- function(master, pro_data, hex_data) {
  if (!is.null(master)) {
    return(master)
  }

  if (!requireNamespace("ecotaxaLoadR", quietly = TRUE)) {
    stop("`ecotaxaLoadR` is required to build master internally.")
  }

  if (!is.null(pro_data) && !is.null(hex_data)) {
    return(ecotaxaLoadR::build_master(pro_data_file = pro_data, hex_data_file = hex_data))
  }

  stop("Supply `master` or both `pro_data` and `hex_data`.")
}


.validate_columns <- function(data, required, label) {
  if (!is.data.frame(data)) {
    stop("`", label, "` must be a data frame.")
  }

  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0) {
    stop(
      "Missing required columns in `", label, "`: ",
      paste(missing_cols, collapse = ", ")
    )
  }
}


.as_numeric_key <- function(x) {
  x_chr <- trimws(as.character(x))
  x_chr[x_chr == ""] <- NA_character_
  suppressWarnings(as.numeric(x_chr))
}


.normalize_pid <- function(pid_tbl) {
  pid_tbl |>
    dplyr::mutate(
      key_tow = .as_numeric_key(.data$tow),
      key_net = .as_numeric_key(.data$net),
      pid_row_id = dplyr::row_number()
    ) |>
    dplyr::rename_with(
      .fn = ~ paste0("pid_", .x),
      .cols = -c("key_tow", "key_net", "pid_row_id")
    )
}


.normalize_master <- function(master_tbl) {
  master_tbl |>
    dplyr::mutate(
      key_tow = .as_numeric_key(.data$tow),
      key_net = .as_numeric_key(.data$net),
      master_row_id = dplyr::row_number()
    ) |>
    dplyr::rename_with(
      .fn = ~ paste0("master_", .x),
      .cols = -c("key_tow", "key_net", "master_row_id")
    )
}


.default_compare_map <- function() {
  tibble::tibble(
    master = c(
      "vessel", "cruise", "date_start_gmt", "lat_decimal", "long_decimal",
      "min_depth", "max_depth", "net_size", "volume_filtered"
    ),
    pid = c(
      "ship", "cruise", "sample_date", "latitude", "longitude",
      "min_depth", "max_depth", "netsurf", "volume_filtered"
    ),
    type = c(
      "character", "character", "date", "numeric", "numeric",
      "numeric", "numeric", "numeric", "numeric"
    ),
    tolerance_name = c(
      NA_character_, NA_character_, "date_days", "latitude", "longitude",
      "depth", "depth", "net_surface", "volume"
    ),
    theme = c(
      "id", "id", "date", "position", "position",
      "depth", "depth", "sampling", "sampling"
    ),
    ignore_case = c(
      FALSE, TRUE, FALSE, FALSE, FALSE,
      FALSE, FALSE, FALSE, FALSE
    )
  )
}


.format_comparison_output <- function(comparison, compare_map) {
  context_cols <- c(
    "key_tow", "key_net", "key_status", "discrepancy_level",
    "is_discrepancy", "pid_has_conflict", "master_is_day", "pid_sample_id", "pid_scan_id"
  )

  compare_blocks <- purrr::reduce(
    seq_len(nrow(compare_map)),
    .init = character(),
    .f = function(acc, idx) {
      spec <- compare_map[idx, , drop = FALSE]

      pid_col <- paste0("pid_", spec$pid[[1]])
      master_col <- paste0("master_", spec$master[[1]])
      match_col <- paste0("match_", spec$pid[[1]])

      delta_col <- if (spec$type[[1]] == "date") {
        paste0("delta_", spec$pid[[1]], "_days")
      } else if (spec$type[[1]] == "numeric") {
        paste0("delta_", spec$pid[[1]])
      } else {
        NA_character_
      }

      block <- c(pid_col, master_col)
      if (!is.na(delta_col) && delta_col %in% names(comparison)) {
        block <- c(block, delta_col)
      }
      block <- c(block, match_col)

      c(acc, block)
    }
  )

  ordered_cols <- c(context_cols, compare_blocks)
  ordered_cols <- ordered_cols[ordered_cols %in% names(comparison)]

  comparison |>
    dplyr::select(dplyr::all_of(ordered_cols))
}


.add_field_comparison <- function(data, spec, tolerances) {
  master_col <- paste0("master_", spec$master[[1]])
  pid_col <- paste0("pid_", spec$pid[[1]])
  match_col <- paste0("match_", spec$pid[[1]])
  delta_col <- paste0("delta_", spec$pid[[1]])

  if (spec$type[[1]] == "numeric") {
    tol_name <- spec$tolerance_name[[1]]
    tol <- if (!is.na(tol_name) && tol_name %in% names(tolerances)) tolerances[[tol_name]] else 0

    master_vals <- suppressWarnings(as.numeric(data[[master_col]]))
    pid_vals <- suppressWarnings(as.numeric(data[[pid_col]]))
    delta_vals <- master_vals - pid_vals

    match_vals <- dplyr::case_when(
      is.na(master_vals) | is.na(pid_vals) ~ as.logical(NA),
      TRUE ~ abs(delta_vals) <= tol
    )

    data[[delta_col]] <- delta_vals
    data[[match_col]] <- match_vals
    return(data)
  }

  if (spec$type[[1]] == "date") {
    tol_name <- spec$tolerance_name[[1]]
    tol <- if (!is.na(tol_name) && tol_name %in% names(tolerances)) tolerances[[tol_name]] else 0

    master_vals <- suppressWarnings(as.Date(data[[master_col]]))
    pid_vals <- suppressWarnings(as.Date(data[[pid_col]]))
    delta_days <- as.numeric(master_vals - pid_vals)

    match_vals <- dplyr::case_when(
      is.na(master_vals) | is.na(pid_vals) ~ as.logical(NA),
      TRUE ~ abs(delta_days) <= tol
    )

    data[[paste0(delta_col, "_days")]] <- delta_days
    data[[match_col]] <- match_vals
    return(data)
  }

  master_vals <- trimws(as.character(data[[master_col]]))
  pid_vals <- trimws(as.character(data[[pid_col]]))
  master_vals[master_vals == ""] <- NA_character_
  pid_vals[pid_vals == ""] <- NA_character_

  ignore_case <- "ignore_case" %in% names(spec) && isTRUE(spec$ignore_case[[1]])
  master_compare <- if (ignore_case) tolower(master_vals) else master_vals
  pid_compare <- if (ignore_case) tolower(pid_vals) else pid_vals

  match_vals <- dplyr::case_when(
    is.na(master_compare) | is.na(pid_compare) ~ as.logical(NA),
    TRUE ~ master_compare == pid_compare
  )

  data[[match_col]] <- match_vals
  data
}
