# Source abstraction -----------------------------------------------------------
#
# A "source" is a list with class c("wr_<kind>_source", "wr_source") describing
# where tables come from. Each kind implements the S3 methods below. To add
# support for a new database platform, create a new dialect in source_dbi.R or
# implement these five methods for a new class.

#' List the tables available in a source
#' @param source A source created by [csv_source()], [sql_server_source()] or [dbi_source()].
#' @return Character vector of table names.
#' @export
wr_list_tables <- function(source) UseMethod("wr_list_tables")

#' Describe the fields of a table
#' @return data.frame with columns `field` and `type` (type may be NA for
#'   delimited text files, where the type is inferred from the values).
#' @export
wr_table_structure <- function(source, table) UseMethod("wr_table_structure")

#' Total number of rows in a table (NA if unknown)
#' @export
wr_table_size <- function(source, table) UseMethod("wr_table_size")

#' Stream the rows of a table through a callback
#'
#' Calls `callback(chunk)` for consecutive data.frame chunks until `sample_size`
#' rows have been delivered (or all rows when `sample_size == -1`). Returns the
#' number of rows delivered.
#' @export
wr_scan_table_rows <- function(source, table, sample_size, chunk_size, callback, row_count = NA)
  UseMethod("wr_scan_table_rows")

#' Release resources held by a source (database connections)
#' @export
wr_close <- function(source) UseMethod("wr_close")

#' @export
print.wr_source <- function(x, ...) {
  cat("<", class(x)[1], "> ", x$description %||% "", "\n", sep = "")
  invisible(x)
}
