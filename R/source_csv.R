# Delimited text files ---------------------------------------------------------

#' Create a source for delimited text files
#'
#' @param path One or more file paths, or a directory. For a directory every file
#'   matching `pattern` is scanned.
#' @param delimiter Field delimiter, default ",". Use "\t" for tab separated files.
#' @param pattern Regular expression used to select files when `path` is a directory.
#' @param encoding File encoding, e.g. "UTF-8" or "latin1".
#' @param quote Quote character ('"' by default, "" for none).
#' @param sampling "top" takes the first `sample_size` rows like WhiteRabbit does;
#'   "random" reads the whole file and keeps a uniform random sample of
#'   `sample_size` rows (reservoir sampling). Both report the exact total row count.
#' @param reader "auto" uses the readr package when installed, otherwise base R.
#' @export
csv_source <- function(path, delimiter = ",", pattern = "\\.(csv|txt|tsv)$",
                       encoding = "UTF-8", quote = "\"",
                       sampling = c("top", "random"),
                       reader = c("auto", "readr", "base")) {
  sampling <- match.arg(sampling)
  reader <- match.arg(reader)
  tryCatch(iconv("test", from = encoding, to = "UTF-8"),
           error = function(e) stop("Invalid 'encoding': \"", encoding, "\" (",
                                    conditionMessage(e), "). See iconvlist() for valid names, ",
                                    "e.g. \"windows-1252\" or \"latin1\" (no hyphen).", call. = FALSE))
  if (reader == "auto") reader <- if (requireNamespace("readr", quietly = TRUE)) "readr" else "base"
  if (reader == "readr" && !requireNamespace("readr", quietly = TRUE))
    stop("Package 'readr' is not installed; use reader = 'base'.")
  files <- character(0)
  for (p in path) {
    if (dir.exists(p)) {
      files <- c(files, list.files(p, pattern = pattern, full.names = TRUE, ignore.case = TRUE))
    } else if (file.exists(p)) {
      files <- c(files, p)
    } else {
      stop("File or directory not found: ", p)
    }
  }
  if (length(files) == 0) stop("No files found in ", paste(path, collapse = ", "))
  files <- normalizePath(files)
  names(files) <- basename(files)
  if (anyDuplicated(names(files))) stop("Duplicate file names: ",
                                        paste(names(files)[duplicated(names(files))], collapse = ", "))
  structure(list(files = files, delimiter = delimiter, encoding = encoding,
                 quote = quote, sampling = sampling, reader = reader,
                 source_type = "CSV_FILES", db_type = "",
                 description = paste(length(files), "delimited text file(s)")),
            class = c("wr_csv_source", "wr_source"))
}

#' @export
wr_list_tables.wr_csv_source <- function(source) sort(names(source$files))

csv_read_header <- function(source, table) {
  path <- source$files[[table]]
  # No declared encoding here: a connection-level 'encoding' silently stops
  # reading at the first byte it can't decode. Read raw and convert ourselves.
  con <- file(path, open = "r")
  on.exit(close(con))
  line <- readLines(con, n = 1, warn = FALSE)
  if (length(line) == 0) return(character(0))
  line <- wr_fix_encoding(line, source$encoding)
  line <- sub("^\ufeff", "", line)   # strip BOM
  hdr <- scan(text = line, what = "character", sep = source$delimiter,
              quote = source$quote, quiet = TRUE, strip.white = FALSE,
              blank.lines.skip = FALSE, na.strings = character(0))
  hdr
}

#' @export
wr_table_structure.wr_csv_source <- function(source, table) {
  hdr <- csv_read_header(source, table)
  data.frame(field = hdr, type = NA_character_, stringsAsFactors = FALSE)
}

#' @export
wr_table_size.wr_csv_source <- function(source, table) NA_integer_   # determined while reading

#' @export
wr_close.wr_csv_source <- function(source) invisible(NULL)

# Row delivery with optional reservoir sampling. Returns list(delivered, total).
#' @export
wr_scan_table_rows.wr_csv_source <- function(source, table, sample_size, chunk_size,
                                             callback, row_count = NA) {
  path <- source$files[[table]]
  n_fields <- length(csv_read_header(source, table))
  state <- new.env(parent = emptyenv())
  state$total <- 0
  state$delivered <- 0
  state$done <- FALSE
  state$reservoir <- NULL

  deliver <- function(chunk) {
    chunk <- as.data.frame(lapply(chunk, function(col) {
      v <- wr_as_character(col)
      if (source$reader == "readr") {
        # readr was asked to decode as Latin-1 (every byte value is a valid
        # Latin-1 character, so it can never error or drop data); undo that
        # to recover the original bytes, then interpret them for real below.
        v <- iconv(v, from = "UTF-8", to = "ISO-8859-1")
      }
      wr_fix_encoding(v, source$encoding)
    }), stringsAsFactors = FALSE, check.names = FALSE)
    if (ncol(chunk) != n_fields) stop("Column count mismatch while reading ", table)
    n <- nrow(chunk)
    if (n == 0) return(invisible(NULL))
    state$total <- state$total + n
    if (source$sampling == "random" && sample_size != -1) {
      csv_reservoir_add(state, chunk, sample_size)
      return(invisible(NULL))
    }
    if (state$done) return(invisible(NULL))
    if (sample_size != -1) {
      remaining <- sample_size - state$delivered
      if (n > remaining) { chunk <- chunk[seq_len(remaining), , drop = FALSE]; n <- remaining }
    }
    if (n > 0) { callback(chunk); state$delivered <- state$delivered + n }
    if (sample_size != -1 && state$delivered >= sample_size) state$done <- TRUE
    invisible(NULL)
  }

  if (source$reader == "readr") {
    csv_stream_readr(source, path, n_fields, chunk_size, deliver)
  } else {
    csv_stream_base(source, path, n_fields, chunk_size, deliver)
  }

  if (source$sampling == "random" && sample_size != -1 && !is.null(state$reservoir)) {
    res <- state$reservoir[seq_len(min(state$reservoir_n, sample_size)), , drop = FALSE]
    if (nrow(res) > 0) callback(res)
    state$delivered <- nrow(res)
  }
  list(delivered = state$delivered, total = state$total)
}

csv_reservoir_add <- function(state, chunk, k) {
  if (is.null(state$reservoir)) {
    state$reservoir <- chunk[0, , drop = FALSE]
    state$reservoir_n <- 0
    state$seen <- 0
  }
  m <- nrow(chunk)
  if (state$reservoir_n < k) {
    take <- min(k - state$reservoir_n, m)
    state$reservoir <- rbind(state$reservoir, chunk[seq_len(take), , drop = FALSE])
    state$reservoir_n <- state$reservoir_n + take
    state$seen <- state$seen + take
    if (take == m) return(invisible(NULL))
    chunk <- chunk[-seq_len(take), , drop = FALSE]
    m <- nrow(chunk)
  }
  t <- state$seen + seq_len(m)
  j <- floor(stats::runif(m) * t)
  hit <- which(j < k)
  if (length(hit) > 0) {
    # keep the last hit per slot (sequential semantics)
    slot <- j[hit] + 1
    last <- !duplicated(slot, fromLast = TRUE)
    state$reservoir[slot[last], ] <- chunk[hit[last], , drop = FALSE]
  }
  state$seen <- state$seen + m
  invisible(NULL)
}

csv_stream_readr <- function(source, path, n_fields, chunk_size, deliver) {
  # Always decode as Latin-1: every byte value (0-255) is a valid Latin-1
  # character, so this never errors or drops data, unlike asking readr to
  # decode directly as the file's real (possibly wrong, possibly dirty)
  # encoding. deliver() undoes this and applies source$encoding for real.
  loc <- readr::locale(encoding = "ISO-8859-1")
  cb <- readr::SideEffectChunkCallback$new(function(x, pos) deliver(x))
  readr::read_delim_chunked(
    path, callback = cb, chunk_size = chunk_size,
    delim = source$delimiter, quote = source$quote,
    col_names = TRUE, col_types = readr::cols(.default = readr::col_character()),
    na = character(), trim_ws = FALSE, locale = loc, progress = FALSE,
    skip_empty_rows = TRUE, show_col_types = FALSE
  )
  invisible(NULL)
}

csv_stream_base <- function(source, path, n_fields, chunk_size, deliver) {
  # No declared encoding here either (see csv_read_header()) -- deliver()
  # converts raw bytes using source$encoding itself.
  con <- file(path, open = "r")
  on.exit(close(con))
  hdr_line <- readLines(con, n = 1, warn = FALSE)       # skip header
  if (length(hdr_line) == 0) return(invisible(NULL))
  repeat {
    chunk <- tryCatch(
      utils::read.table(con, nrows = chunk_size, header = FALSE, sep = source$delimiter,
                        quote = source$quote, colClasses = "character",
                        na.strings = character(0), comment.char = "", fill = TRUE,
                        strip.white = FALSE, blank.lines.skip = TRUE,
                        col.names = paste0("V", seq_len(n_fields)),
                        stringsAsFactors = FALSE),
      error = function(e) {
        if (grepl("no lines available", conditionMessage(e))) NULL else stop(e)
      })
    if (is.null(chunk) || nrow(chunk) == 0) break
    deliver(chunk)
    if (nrow(chunk) < chunk_size) break
  }
  invisible(NULL)
}
