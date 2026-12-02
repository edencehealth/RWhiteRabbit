# Scan parameters ---------------------------------------------------------------
#
# Mirrors the settings exposed by the WhiteRabbit GUI / ScanParameters interface.

#' Create the parameter set for a source data scan
#'
#' @param sample_size Maximum number of rows per table that are read and scanned.
#'   Use -1 to scan all rows. WhiteRabbit default: 100000.
#' @param scan_values If FALSE only the table/field structure is reported, no
#'   value frequencies or statistics (WhiteRabbit's "Scan field values" option).
#' @param min_cell_count Values that occur fewer than this many times are left out
#'   of the value frequency lists (privacy protection). WhiteRabbit default: 5.
#' @param max_values Maximum number of distinct values reported per field.
#'   WhiteRabbit default: 1000.
#' @param calculate_numeric_stats Add average, standard deviation, min, quartiles
#'   and max for numeric and date fields.
#' @param num_stats_sampler_size Size of the random reservoir used to compute the
#'   numeric statistics. WhiteRabbit default: 100000.
#' @param max_values_in_memory Upper bound on the number of distinct values kept
#'   per field while scanning. Above this the list is trimmed to the most frequent
#'   `max_values` values and the unique count is reported as "<= N".
#'   WhiteRabbit constant MAX_VALUES_IN_MEMORY = 100000.
#' @param chunk_size Number of rows fetched from a database / file per round trip.
#' @param seed Optional random seed, used for reservoir sampling so that a scan is
#'   reproducible.
#' @return A list of class `wr_scan_parameters`.
#' @export
scan_parameters <- function(sample_size = 100000L,
                            scan_values = TRUE,
                            min_cell_count = 5L,
                            max_values = 1000L,
                            calculate_numeric_stats = FALSE,
                            num_stats_sampler_size = 100000L,
                            max_values_in_memory = 100000L,
                            chunk_size = 50000L,
                            seed = NULL) {
  stopifnot(is.numeric(sample_size), length(sample_size) == 1)
  stopifnot(is.logical(scan_values), length(scan_values) == 1)
  stopifnot(is.numeric(min_cell_count), min_cell_count >= 0)
  stopifnot(is.numeric(max_values), max_values > 0)
  stopifnot(is.numeric(chunk_size), chunk_size > 0)
  structure(list(
    sample_size = as.integer(sample_size),
    scan_values = scan_values,
    min_cell_count = as.integer(min_cell_count),
    max_values = as.integer(max_values),
    calculate_numeric_stats = isTRUE(calculate_numeric_stats),
    num_stats_sampler_size = as.integer(num_stats_sampler_size),
    max_values_in_memory = as.integer(max_values_in_memory),
    chunk_size = as.integer(chunk_size),
    seed = seed,
    # Constants from org.ohdsi.databases.ScanParameters
    MIN_CELL_COUNT_FOR_CSV = 1000000L,
    N_FOR_FREE_TEXT_CHECK = 1000L,
    MIN_AVERAGE_LENGTH_FOR_FREE_TEXT = 100L
  ), class = "wr_scan_parameters")
}
