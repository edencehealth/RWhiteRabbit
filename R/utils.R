# Internal helpers -------------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a)) b else a

# Decode raw bytes read under 'from' into guaranteed-valid UTF-8. Bytes that
# don't actually decode under 'from' (corrupt data, a wrong encoding guess, a
# file with mixed encodings) become a "<XX>" escape instead of making the
# string unusable to downstream sort()/order() calls -- R connections opened
# with a declared 'encoding' silently stop reading at the first such byte,
# which this sidesteps by never declaring an encoding on the connection and
# doing the real conversion here instead.
wr_fix_encoding <- function(x, from) {
  iconv(x, from = from, to = "UTF-8", sub = "byte")
}

wr_message <- function(verbose, ...) {
  if (isTRUE(verbose)) message(format(Sys.time(), "%H:%M:%S"), " ", ...)
}

# Java LocalDateTime.toString() look-alike, e.g. 2026-11-13T15:40:12.123
wr_timestamp <- function(t = Sys.time()) {
  s <- format(t, "%Y-%m-%dT%H:%M:%OS3")
  s
}

wr_version_string <- function() {
  v <- tryCatch(as.character(utils::packageVersion("RWhiteRabbit")),
                error = function(e) "dev")
  paste0("RWhiteRabbit ", v, " (WhiteRabbit scan report format compatible)")
}

# Convert any R column to the character representation WhiteRabbit would have
# seen through JDBC's getString(). NA becomes "" (empty value).
wr_as_character <- function(x) {
  if (is.character(x)) {
    out <- x
  } else if (is.factor(x)) {
    out <- as.character(x)
  } else if (inherits(x, "Date")) {
    out <- format(x, "%Y-%m-%d")
  } else if (inherits(x, "POSIXt")) {
    out <- format(x, "%Y-%m-%d %H:%M:%S")
  } else if (inherits(x, "difftime") || inherits(x, "hms")) {
    out <- format(x)
  } else if (is.logical(x)) {
    out <- ifelse(x, "1", "0")
  } else if (is.integer(x) || inherits(x, "integer64")) {
    out <- as.character(x)
  } else if (is.double(x)) {
    out <- as.character(x)
    whole <- !is.na(x) & is.finite(x) & x == round(x) & abs(x) < 1e15
    out[whole] <- sprintf("%.0f", x[whole])
  } else if (is.list(x)) {
    # blobs and other list columns: hex-ish placeholder, we only need length info
    out <- vapply(x, function(el) if (is.null(el) || length(el) == 0) "" else
      paste(format(el), collapse = ""), character(1))
  } else {
    out <- as.character(x)
  }
  out[is.na(out)] <- ""
  out
}

# Java String.trim() removes chars <= U+0020 (space, tab, newline, controls).
wr_trim <- function(x) {
  gsub("^[\\x01-\\x20]+|[\\x01-\\x20]+$", "", x, perl = TRUE, useBytes = FALSE)
}

# Equivalent of StringUtilities.mapToWords: split on anything that is not a
# letter or digit, keeping a possessive 's attached, dropping empty tokens.
wr_map_to_words <- function(x) {
  x <- gsub("'s(?![[:alnum:]])", "\uE000s", x, perl = TRUE)      # protect 's
  tokens <- strsplit(x, "[^[:alnum:]\uE000]+", perl = TRUE)
  tokens <- unlist(tokens, use.names = FALSE)
  tokens <- gsub("\uE000", "'", tokens, fixed = TRUE)
  tokens[nzchar(tokens)]
}

# Type checks mirroring StringUtilities.isLong / isNumber / isDate -------------

wr_is_long <- function(x) {
  grepl("^[+-]?[0-9]{1,19}$", x, perl = TRUE)
}

wr_is_number <- function(x) {
  # Double.parseDouble accepts decimal, exponent, Infinity, NaN; not hex or
  # thousands separators.
  grepl("^[+-]?(([0-9]+\\.?[0-9]*)|(\\.[0-9]+))([eE][+-]?[0-9]+)?[fFdD]?$", x, perl = TRUE) |
    x %in% c("NaN", "Infinity", "+Infinity", "-Infinity")
}

# WhiteRabbit tries 96 DateTimeFormatter patterns: separators / . - and space,
# years yy or yyyy, month M/MM, day d/dd, in the orders YMD, DMY, MDY. All parts
# must be separated; "20200101" is not a date.
wr_date_regex <- "^([0-9]{1,4})([/. -])([0-9]{1,2})\\2([0-9]{1,4})$"

wr_date_parts <- function(x) {
  ok <- grepl(wr_date_regex, x, perl = TRUE)
  a <- sub(wr_date_regex, "\\1", x, perl = TRUE)
  b <- sub(wr_date_regex, "\\3", x, perl = TRUE)
  c <- sub(wr_date_regex, "\\4", x, perl = TRUE)
  list(ok = ok, a = a, b = b, c = c,
       ai = suppressWarnings(as.integer(ifelse(ok, a, NA))),
       bi = suppressWarnings(as.integer(ifelse(ok, b, NA))),
       ci = suppressWarnings(as.integer(ifelse(ok, c, NA))),
       na = nchar(a), nc = nchar(c))
}

wr_is_date <- function(x) {
  p <- wr_date_parts(x)
  valid_md <- function(m, d) !is.na(m) & !is.na(d) & m >= 1 & m <= 12 & d >= 1 & d <= 31
  ymd <- (p$na == 2 | p$na == 4) & p$nc <= 2 & valid_md(p$bi, p$ci)
  xmy <- (p$nc == 2 | p$nc == 4) & p$na <= 2 & (valid_md(p$bi, p$ai) | valid_md(p$ai, p$bi))
  p$ok & (ymd | xmy)
}

# Parse the date strings accepted by wr_is_date() to days since 1970-01-01.
# Order preference follows WhiteRabbit's pattern generation: YMD, then DMY, then MDY.
wr_date_to_days <- function(x) {
  p <- wr_date_parts(x)
  fix_year <- function(y, n) ifelse(n == 2, 2000 + y, y)
  try_date <- function(y, m, d) {
    out <- rep(NA_real_, length(y))
    cand <- !is.na(y) & !is.na(m) & !is.na(d) & m >= 1 & m <= 12 & d >= 1 & d <= 31
    if (any(cand)) {
      dt <- suppressWarnings(as.Date(sprintf("%04d-%02d-%02d", y[cand], m[cand], d[cand])))
      out[cand] <- as.numeric(dt)
    }
    out
  }
  res <- rep(NA_real_, length(x))
  ymd <- p$ok & (p$na == 2 | p$na == 4)
  res[ymd] <- try_date(fix_year(p$ai[ymd], p$na[ymd]), p$bi[ymd], p$ci[ymd])
  rest <- p$ok & is.na(res) & (p$nc == 2 | p$nc == 4)
  res[rest] <- try_date(fix_year(p$ci[rest], p$nc[rest]), p$bi[rest], p$ai[rest])   # DMY
  rest <- p$ok & is.na(res) & (p$nc == 2 | p$nc == 4)
  res[rest] <- try_date(fix_year(p$ci[rest], p$nc[rest]), p$ai[rest], p$bi[rest])   # MDY
  res
}
