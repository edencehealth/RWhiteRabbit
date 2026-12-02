# Scan report writer -----------------------------------------------------------
#
# Reproduces SourceDataScan.generateReport(): sheet names, column headers and
# cell layout are identical so that Rabbit-In-a-Hat can open the result.

# Table.indexTableNameForSheet
wr_index_table_name <- function(name, index0) {
  if (nchar(name) > 31) paste0(index0, "_", name) else name
}

# Table.createSheetNameFromTableName (+ the other characters Excel refuses)
wr_sheet_name <- function(name) {
  if (nchar(name) > 31) name <- substr(name, 1, 31)
  name <- gsub("/", "_", name, fixed = TRUE)
  gsub("[\\\\?*\\[\\]:]", "_", name, perl = TRUE)
}

#' Write a scan result to a WhiteRabbit-format Excel workbook
#'
#' @param result Object returned by [run_scan()].
#' @param file Output path (".xlsx").
#' @param verbose Print a message when done.
#' @export
write_scan_report <- function(result, file, verbose = TRUE) {
  stopifnot(inherits(result, "wr_scan_result"))
  params <- result$params
  scan_values <- params$scan_values
  numeric_stats <- scan_values && params$calculate_numeric_stats
  tables <- result$tables
  indexed <- vapply(seq_along(tables), function(i) wr_index_table_name(tables[[i]]$name, i - 1), character(1))

  wb <- openxlsx::createWorkbook()

  # ---- Field Overview (must be the first sheet, RiaH relies on it) -------------
  headers <- c("Table", "Field", "Description", "Type", "Max length", "N rows")
  if (scan_values) headers <- c(headers, "N rows checked", "Fraction empty", "N unique values", "Fraction unique")
  if (numeric_stats) headers <- c(headers, "Average", "Standard Deviation", "Min", "25%", "Median", "75%", "Max")

  rows <- list()
  for (i in seq_along(tables)) {
    for (f in tables[[i]]$fields) {
      r <- list(indexed[i], f$name, f$label, f$type, f$max_length, f$row_count)
      if (scan_values) {
        uniq <- if (f$values_trimmed) sprintf("<= %d", f$unique_count) else f$unique_count
        frac_uniq <- if (f$values_trimmed) sprintf("<= %.3f", f$fraction_unique) else f$fraction_unique
        r <- c(r, list(f$n_processed, f$fraction_empty, uniq, frac_uniq))
      }
      if (numeric_stats) {
        s <- f$numeric_stats
        r <- c(r, list(s$average, s$stdev, s$minimum, s$q1, s$median, s$q3, s$maximum))
      }
      rows[[length(rows) + 1]] <- r
    }
    rows[[length(rows) + 1]] <- as.list(rep(NA, length(headers)))   # blank separator row
  }
  openxlsx::addWorksheet(wb, "Field Overview")
  n_written <- wr_write_mixed_rows(wb, "Field Overview", rows, headers)
  if (scan_values && n_written > 0) {
    pct <- openxlsx::createStyle(numFmt = "0.0%")
    openxlsx::addStyle(wb, "Field Overview", pct, rows = 1 + seq_len(n_written),
                       cols = c(8, 10), gridExpand = TRUE)
  }
  openxlsx::setColWidths(wb, "Field Overview", cols = 1:4, widths = c(28, 28, 20, 12))

  # ---- Table Overview ----------------------------------------------------------
  to_rows <- lapply(seq_along(tables), function(i) {
    t <- tables[[i]]
    n_empty <- if (scan_values) sum(vapply(t$fields, function(f) f$fraction_empty == 1, logical(1))) else -1
    list(indexed[i], t$comment %||% "", t$row_count, t$rows_checked, length(t$fields), n_empty)
  })
  openxlsx::addWorksheet(wb, "Table Overview")
  wr_write_mixed_rows(wb, "Table Overview", to_rows,
                      c("Table", "Description", "N rows", "N rows checked", "N Fields", "N Fields Empty"))
  openxlsx::setColWidths(wb, "Table Overview", cols = 1, widths = 28)

  # ---- One value sheet per table ------------------------------------------------
  if (scan_values) {
    used <- c("Field Overview", "Table Overview", "_")
    for (i in seq_along(tables)) {
      t <- tables[[i]]
      sheet <- wr_sheet_name(indexed[i])
      k <- 1
      while (tolower(sheet) %in% tolower(used)) { sheet <- wr_sheet_name(paste0(k, "_", indexed[i])); k <- k + 1 }
      used <- c(used, sheet)
      openxlsx::addWorksheet(wb, sheet)
      wr_write_value_sheet(wb, sheet, t$fields)
    }
  }

  # ---- Metadata sheet "_" ------------------------------------------------------
  meta <- rbind(
    c("Version", wr_version_string()),
    c("Scan started at ", wr_timestamp(result$started)),
    c("Scan finished at", wr_timestamp(result$finished)),
    c("MAX_VALUES_IN_MEMORY", as.character(params$max_values_in_memory)),
    c("MIN_CELL_COUNT_FOR_CSV", as.character(params$MIN_CELL_COUNT_FOR_CSV)),
    c("N_FOR_FREE_TEXT_CHECK", as.character(params$N_FOR_FREE_TEXT_CHECK)),
    c("MIN_AVERAGE_LENGTH_FOR_FREE_TEXT", as.character(params$MIN_AVERAGE_LENGTH_FOR_FREE_TEXT)),
    c("sourceType", result$source_type),
    c("dbType", result$db_type %||% ""),
    c("delimiter", result$delimiter %||% ","),
    c("sampleSize", as.character(params$sample_size)),
    c("scanValues", tolower(as.character(params$scan_values))),
    c("minCellCount", as.character(params$min_cell_count)),
    c("maxValues", as.character(params$max_values)),
    c("calculateNumericStats", tolower(as.character(params$calculate_numeric_stats))),
    c("numStatsSamplerSize", as.character(if (params$calculate_numeric_stats) params$num_stats_sampler_size else 0L))
  )
  meta_df <- data.frame(Key = meta[, 1], Value = meta[, 2], stringsAsFactors = FALSE)
  openxlsx::addWorksheet(wb, "_")
  openxlsx::writeData(wb, "_", meta_df)
  openxlsx::setColWidths(wb, "_", cols = 1:2, widths = c(34, 50))

  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  wr_message(verbose, "Scan report written to ", normalizePath(file))
  invisible(file)
}

# Write a list of row-lists as a sheet with per-cell types: a column is written
# as numeric when any of its entries is numeric; the string entries in such a
# column (e.g. "<= 100000", ISO dates in the numeric statistics) are written
# individually afterwards, like WhiteRabbit's cell-by-cell POI output.
wr_write_mixed_rows <- function(wb, sheet, rows, headers, start_row = 1) {
  n <- length(rows)
  if (n == 0) {
    openxlsx::writeData(wb, sheet, matrix(headers, nrow = 1), colNames = FALSE, startRow = start_row)
    return(invisible(0L))
  }
  cols <- vector("list", length(headers))
  overrides <- list()
  for (j in seq_along(headers)) {
    vals <- lapply(rows, function(r) { v <- r[[j]]; if (is.null(v) || length(v) == 0) NA else v })
    is_na <- vapply(vals, function(v) length(v) == 1 && is.na(v), logical(1))
    is_num <- vapply(vals, is.numeric, logical(1)) & !is_na
    is_chr <- !is_na & !is_num
    if (any(is_num)) {
      col <- rep(NA_real_, n)
      col[is_num] <- as.numeric(unlist(vals[is_num]))
      for (i in which(is_chr)) overrides[[length(overrides) + 1]] <- list(row = i, col = j, value = as.character(vals[[i]]))
    } else {
      col <- rep(NA_character_, n)
      col[is_chr] <- vapply(vals[is_chr], as.character, character(1))
    }
    cols[[j]] <- col
  }
  names(cols) <- headers
  df <- as.data.frame(cols, stringsAsFactors = FALSE, check.names = FALSE)
  openxlsx::writeData(wb, sheet, df, startRow = start_row, keepNA = FALSE)
  for (o in overrides) {
    openxlsx::writeData(wb, sheet, o$value, startRow = start_row + o$row, startCol = o$col, colNames = FALSE)
  }
  invisible(n)
}

wr_write_value_sheet <- function(wb, sheet, fields) {
  n_fields <- length(fields)
  header <- character(2 * n_fields)
  value_lists <- vector("list", n_fields)
  for (i in seq_len(n_fields)) {
    f <- fields[[i]]
    header[2 * i - 1] <- f$name
    header[2 * i] <- if (f$is_free_text) "Word count" else "Frequency"
    value_lists[[i]] <- f$values %||% data.frame(value = character(0), count = integer(0))
  }
  openxlsx::writeData(wb, sheet, matrix(header, nrow = 1), colNames = FALSE, startRow = 1)
  max_rows <- max(c(0L, vapply(value_lists, nrow, integer(1))))
  if (max_rows == 0) return(invisible(NULL))
  cols <- vector("list", 2 * n_fields)
  for (i in seq_len(n_fields)) {
    v <- value_lists[[i]]
    pad <- max_rows - nrow(v)
    cols[[2 * i - 1]] <- c(v$value, rep(NA_character_, pad))
    cols[[2 * i]] <- c(v$count, rep(NA_integer_, pad))
  }
  names(cols) <- paste0("c", seq_along(cols))
  df <- as.data.frame(cols, stringsAsFactors = FALSE, check.names = FALSE)
  openxlsx::writeData(wb, sheet, df, colNames = FALSE, startRow = 2, keepNA = FALSE)
  invisible(NULL)
}
