# Scan orchestration -----------------------------------------------------------
#
# R counterpart of org.ohdsi.whiterabbit.scan.SourceDataScan.

#' Run a source data scan
#'
#' @param source A source created by [csv_source()], [sql_server_source()] or [dbi_source()].
#' @param output_file Path of the Excel scan report to write (e.g. "ScanReport.xlsx").
#'   NULL skips writing; the result can later be written with [write_scan_report()].
#' @param params Scan settings from [scan_parameters()].
#' @param tables Optional character vector restricting the scan to these tables.
#' @param verbose Print progress messages.
#' @param on_error "warn" (default) logs a failing table and continues, like
#'   WhiteRabbit; "stop" aborts the scan.
#' @return An object of class `wr_scan_result` (invisibly when `output_file` is given).
#' @export
run_scan <- function(source, output_file = NULL, params = scan_parameters(),
                     tables = NULL, verbose = TRUE, on_error = c("warn", "stop")) {
  stopifnot(inherits(source, "wr_source"), inherits(params, "wr_scan_parameters"))
  on_error <- match.arg(on_error)
  if (!is.null(params$seed)) set.seed(params$seed)
  started <- Sys.time()
  wr_message(verbose, "Starting scan of ", source$description)

  # SourceDataScan.process(): CSV without value scan raises min cell count
  if (inherits(source, "wr_csv_source") && !params$scan_values) {
    params$min_cell_count <- max(params$min_cell_count, params$MIN_CELL_COUNT_FOR_CSV)
  }

  all_tables <- wr_list_tables(source)
  if (!is.null(tables)) {
    missing <- setdiff(tables, all_tables)
    if (length(missing) > 0) stop("Table(s) not found in source: ", paste(missing, collapse = ", "))
    all_tables <- sort(tables)
  }
  wr_message(verbose, length(all_tables), " table(s) to scan")

  on.exit(wr_close(source), add = TRUE)
  results <- list()
  for (tbl in all_tables) {
    wr_message(verbose, "Scanning table ", tbl)
    res <- tryCatch(scan_one_table(source, tbl, params, verbose),
                    error = function(e) {
                      if (on_error == "stop") stop(e)
                      warning("Error scanning table ", tbl, ": ", conditionMessage(e), call. = FALSE)
                      NULL
                    })
    if (!is.null(res) && length(res$fields) > 0) results[[tbl]] <- res
  }
  if (length(results) > 0) results <- results[order(names(results))]  # Table.compareTo: by name

  out <- structure(list(
    tables = results,
    params = params,
    source_type = source$source_type,
    db_type = source$db_type,
    delimiter = source$delimiter %||% ",",
    started = started,
    finished = Sys.time()
  ), class = "wr_scan_result")

  if (!is.null(output_file)) {
    write_scan_report(out, output_file, verbose = verbose)
    return(invisible(out))
  }
  out
}

scan_one_table <- function(source, table, params, verbose = TRUE) {
  structure_df <- wr_table_structure(source, table)
  if (nrow(structure_df) == 0) {
    wr_message(verbose, "  no fields found, skipping")
    return(NULL)
  }
  row_count <- wr_table_size(source, table)
  accs <- lapply(seq_len(nrow(structure_df)), function(i) {
    tp <- structure_df$type[i]
    field_acc_new(structure_df$field[i], type = if (is.na(tp)) NULL else tp, params = params)
  })
  names(accs) <- structure_df$field
  n_fields <- length(accs)

  rows_checked <- 0
  if (params$scan_values) {
    callback <- function(chunk) {
      if (ncol(chunk) != n_fields)
        stop("Expected ", n_fields, " columns but received ", ncol(chunk))
      for (i in seq_len(n_fields)) {
        tryCatch(field_acc_update(accs[[i]], chunk[[i]]), error = function(e) {
          warning("Could not process field '", names(accs)[i], "' in table ", table,
                  ": ", conditionMessage(e), "; this chunk is skipped for that field.", call. = FALSE)
        })
      }
      rows_checked <<- rows_checked + nrow(chunk)
      invisible(NULL)
    }
    info <- wr_scan_table_rows(source, table, params$sample_size, params$chunk_size,
                               callback, row_count = row_count)
    if (is.na(row_count) && !is.null(info$total) && !is.na(info$total)) row_count <- info$total
  }
  if (is.na(row_count)) row_count <- -1
  for (acc in accs) acc$row_count <- row_count

  fields <- lapply(accs, field_acc_finalize)
  wr_message(verbose, "  ", format(row_count, big.mark = ",", scientific = FALSE), " rows, ",
             format(rows_checked, big.mark = ",", scientific = FALSE), " scanned, ", n_fields, " fields")
  list(name = table, comment = "", row_count = row_count,
       rows_checked = if (params$scan_values) rows_checked else -1, fields = fields)
}

#' @export
print.wr_scan_result <- function(x, ...) {
  cat("<wr_scan_result> ", length(x$tables), " table(s), source type ", x$source_type,
      if (nzchar(x$db_type)) paste0(" (", x$db_type, ")"), "\n", sep = "")
  for (t in x$tables) {
    cat(sprintf("  %-40s %12s rows %12s checked %5d fields\n", t$name,
                format(t$row_count, big.mark = ",", scientific = FALSE), format(t$rows_checked, big.mark = ",", scientific = FALSE),
                length(t$fields)))
  }
  invisible(x)
}
