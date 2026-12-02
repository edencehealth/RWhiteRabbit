# Per-field statistics accumulator ---------------------------------------------
#
# R counterpart of org.ohdsi.databases.FieldInfo. One accumulator per column; it
# is fed chunks of character values (wr_as_character() output) and finalised
# once the table has been read.

field_acc_new <- function(name, type = NULL, label = "", params) {
  acc <- new.env(parent = emptyenv())
  acc$name <- name
  acc$type <- type              # database type; NULL for delimited text
  acc$label <- label
  acc$params <- params
  acc$n_processed <- 0
  acc$empty_count <- 0
  acc$sum_length <- 0
  acc$max_length <- 0
  acc$unique_count <- 0
  acc$counts <- integer(0)      # named integer vector: value -> count
  acc$is_integer <- TRUE
  acc$is_real <- TRUE
  acc$is_date <- TRUE
  acc$is_free_text <- FALSE
  acc$free_text_checked <- FALSE
  acc$too_many_values <- FALSE
  acc$row_count <- -1
  # numeric statistics reservoir
  acc$reservoir <- if (params$calculate_numeric_stats) numeric(0) else NULL
  acc$reservoir_seen <- 0
  acc
}

# Merge a vector of raw values into the named count vector.
acc_add_counts <- function(acc, values) {
  if (length(values) == 0) return(invisible(NULL))
  r <- rle(sort(values, method = "radix"))
  new <- r$values
  cnt <- r$lengths
  if (length(acc$counts) == 0) {
    counts <- cnt
    names(counts) <- new
    acc$counts <- counts
    if (!acc$is_free_text) acc$unique_count <- acc$unique_count + length(new)
    return(invisible(NULL))
  }
  idx <- match(new, names(acc$counts))
  known <- !is.na(idx)
  if (any(known)) acc$counts[idx[known]] <- acc$counts[idx[known]] + cnt[known]
  if (any(!known)) {
    add <- cnt[!known]
    names(add) <- new[!known]
    acc$counts <- c(acc$counts, add)
    if (!acc$is_free_text) acc$unique_count <- acc$unique_count + length(add)
  }
  invisible(NULL)
}

# Reservoir sampling (vectorised over a chunk); keeps at most k values.
acc_add_to_reservoir <- function(acc, x) {
  k <- acc$params$num_stats_sampler_size
  x <- x[!is.na(x)]
  m <- length(x)
  if (m == 0) return(invisible(NULL))
  n_have <- length(acc$reservoir)
  if (n_have < k) {
    take <- min(k - n_have, m)
    acc$reservoir <- c(acc$reservoir, x[seq_len(take)])
    acc$reservoir_seen <- acc$reservoir_seen + take
    x <- x[-seq_len(take)]
    m <- length(x)
    if (m == 0) return(invisible(NULL))
  }
  t <- acc$reservoir_seen + seq_len(m)          # global index of each new item
  j <- floor(runif(m) * t)                      # uniform in [0, t)
  hit <- j < k
  if (any(hit)) {
    # sequential assignment semantics: later items overwrite earlier ones
    acc$reservoir[j[hit] + 1] <- x[hit]
  }
  acc$reservoir_seen <- acc$reservoir_seen + m
  invisible(NULL)
}

acc_evaluate_type <- function(acc, trimmed_non_empty) {
  v <- trimmed_non_empty
  if (length(v) == 0) return(invisible(NULL))
  if (acc$is_real && !all(wr_is_number(v))) acc$is_real <- FALSE
  if (acc$is_integer && !all(wr_is_long(v))) acc$is_integer <- FALSE
  if (acc$is_date) {
    # cheap pre-filter before the per-value validation
    if (!all(grepl(wr_date_regex, v, perl = TRUE)) || !all(wr_is_date(v))) acc$is_date <- FALSE
  }
  invisible(NULL)
}

# FieldInfo.doFreeTextCheck(): executed once, when N_FOR_FREE_TEXT_CHECK values
# have been seen and the field is not integer/real/date.
acc_free_text_check <- function(acc) {
  acc$free_text_checked <- TRUE
  if (acc$is_integer || acc$is_real || acc$is_date) return(invisible(NULL))
  non_empty <- acc$n_processed - acc$empty_count
  if (non_empty <= 0) return(invisible(NULL))
  avg_len <- acc$sum_length / non_empty
  if (avg_len >= acc$params$MIN_AVERAGE_LENGTH_FOR_FREE_TEXT) {
    acc$is_free_text <- TRUE
    # convert value counts into word counts, weighted by value frequency
    if (length(acc$counts) > 0) {
      words <- lapply(names(acc$counts), function(v) wr_map_to_words(tolower(v)))
      lens <- lengths(words)
      w <- unlist(words, use.names = FALSE)
      wcount <- rep(unname(acc$counts), lens)
      acc$counts <- integer(0)
      if (length(w) > 0) {
        agg <- tapply(wcount, w, sum)
        counts <- as.integer(agg)
        names(counts) <- names(agg)
        acc$counts <- counts
      }
    }
  }
  invisible(NULL)
}

# FieldInfo.trim(): keep only the top max_values values.
acc_trim <- function(acc) {
  mv <- acc$params$max_values
  if (length(acc$counts) > mv) {
    o <- order(-acc$counts, names(acc$counts), method = "radix")
    acc$counts <- acc$counts[o[seq_len(mv)]]
  }
  invisible(NULL)
}

# Feed one chunk of raw character values.
field_acc_update <- function(acc, values) {
  n <- length(values)
  if (n == 0) return(invisible(NULL))
  params <- acc$params
  lens <- nchar(values, type = "chars", allowNA = TRUE)
  lens[is.na(lens)] <- nchar(values[is.na(lens)], type = "bytes")
  acc$n_processed <- acc$n_processed + n
  acc$sum_length <- acc$sum_length + sum(lens)
  acc$max_length <- max(acc$max_length, max(lens))
  trimmed <- wr_trim(values)
  empty <- !nzchar(trimmed)
  acc$empty_count <- acc$empty_count + sum(empty)
  non_empty_trimmed <- trimmed[!empty]

  if (!acc$is_free_text) {
    acc_add_counts(acc, values)                     # raw values, like WhiteRabbit
    acc_evaluate_type(acc, non_empty_trimmed)
    if (!acc$free_text_checked && acc$n_processed >= params$N_FOR_FREE_TEXT_CHECK) {
      acc_free_text_check(acc)
    }
  } else {
    acc_add_counts(acc, wr_map_to_words(tolower(non_empty_trimmed)))
  }

  if (!acc$too_many_values && length(acc$counts) > params$max_values_in_memory) {
    acc$too_many_values <- TRUE
    acc_trim(acc)
  }

  if (params$calculate_numeric_stats && length(non_empty_trimmed) > 0) {
    if (acc$is_integer || acc$is_real) {
      acc_add_to_reservoir(acc, suppressWarnings(as.numeric(non_empty_trimmed)))
    } else if (acc$is_date) {
      acc_add_to_reservoir(acc, wr_date_to_days(non_empty_trimmed))
    }
  }
  invisible(NULL)
}

# FieldInfo.getTypeDescription()
field_acc_type <- function(acc) {
  if (!is.null(acc$type)) return(acc$type)
  if (!acc$params$scan_values) return("")
  if (acc$n_processed == acc$empty_count) return("EMPTY")
  if (acc$is_free_text) return("TEXT")
  if (acc$is_date) return("DATE")
  if (acc$is_integer) return("INT")
  if (acc$is_real) return("REAL")
  "VARCHAR"
}

field_acc_fraction_empty <- function(acc) {
  if (acc$n_processed == 0) return(1)
  acc$empty_count / acc$n_processed
}

field_acc_fraction_unique <- function(acc) {
  if (acc$n_processed == 0 || acc$unique_count == 1) return(0)
  acc$unique_count / acc$n_processed
}

# FieldInfo.getSortedValuesWithoutSmallValues(): returns a data.frame with
# columns value (character) and count (integer; NA stands for the "" that
# WhiteRabbit writes next to "List truncated...").
field_acc_sorted_values <- function(acc) {
  params <- acc$params
  counts <- acc$counts
  keep <- counts >= params$min_cell_count
  kept <- counts[keep]
  o <- order(-kept, names(kept) %||% character(0), method = "radix")
  kept <- kept[o]
  if (length(kept) > params$max_values) kept <- kept[seq_len(params$max_values)]
  df <- data.frame(value = names(kept) %||% character(0),
                   count = as.integer(unname(kept)),
                   stringsAsFactors = FALSE)
  if (nrow(df) < length(counts)) {
    df <- rbind(df, data.frame(value = "List truncated...", count = NA_integer_,
                               stringsAsFactors = FALSE))
  }
  df
}

# Numeric statistics (computed on the reservoir). Dates are stored as days since
# epoch and reported as ISO dates, except the standard deviation (in days).
field_acc_numeric_stats <- function(acc) {
  empty <- list(average = NA, stdev = NA, minimum = NA, q1 = NA, median = NA,
                q3 = NA, maximum = NA)
  if (!acc$params$calculate_numeric_stats) return(empty)
  if (acc$n_processed == 0 || acc$n_processed == acc$empty_count) return(empty)
  numeric_type <- acc$is_integer || acc$is_real
  date_type <- !numeric_type && acc$is_date
  if (!numeric_type && !date_type) return(empty)
  r <- acc$reservoir
  r <- r[is.finite(r)]
  if (length(r) == 0) return(empty)
  q <- stats::quantile(r, probs = c(0.25, 0.5, 0.75), names = FALSE, type = 7)
  fmt <- function(x) if (date_type) format(as.Date(round(x), origin = "1970-01-01")) else x
  list(average = fmt(mean(r)),
       stdev = if (length(r) > 1) stats::sd(r) else 0,
       minimum = fmt(min(r)),
       q1 = fmt(q[1]), median = fmt(q[2]), q3 = fmt(q[3]),
       maximum = fmt(max(r)))
}

# Finalise an accumulator into a plain list used by the report writer.
field_acc_finalize <- function(acc) {
  acc_trim(acc)
  stats <- field_acc_numeric_stats(acc)
  list(
    name = acc$name,
    label = acc$label %||% "",
    type = field_acc_type(acc),
    max_length = acc$max_length,
    row_count = acc$row_count,
    n_processed = acc$n_processed,
    empty_count = acc$empty_count,
    fraction_empty = field_acc_fraction_empty(acc),
    unique_count = acc$unique_count,
    fraction_unique = field_acc_fraction_unique(acc),
    values_trimmed = acc$too_many_values,
    is_free_text = acc$is_free_text,
    values = if (acc$params$scan_values) field_acc_sorted_values(acc) else NULL,
    numeric_stats = stats
  )
}
