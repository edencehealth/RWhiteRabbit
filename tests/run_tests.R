# Self-contained smoke test: Rscript tests/run_tests.R  (run from the package root)
pkg_dir <- normalizePath(if (file.exists("load_all.R")) "." else "..")
source(file.path(pkg_dir, "load_all.R"))
stopifnot(requireNamespace("openxlsx"), requireNamespace("DBI"), requireNamespace("RSQLite"))
td <- file.path(tempdir(), "rwr_test"); dir.create(td, showWarnings = FALSE, recursive = TRUE)
set.seed(1); n <- 1500
person <- data.frame(person_id = 1:n,
                     gender = sample(c("M", "F", ""), n, TRUE, prob = c(.5, .45, .05)),
                     birth_date = format(as.Date("1950-01-01") + sample(0:20000, n, TRUE), "%d/%m/%Y"),
                     weight = c(round(runif(n - 10, 50, 120), 1), rep(NA, 10)),
                     notes = replicate(n, paste(sample(c("patient", "reported", "mild", "headache", "after"), 25, TRUE), collapse = " ")),
                     stringsAsFactors = FALSE)
write.csv(person, file.path(td, "person.csv"), row.names = FALSE, na = "")
obs <- data.frame(id = 1:10, txt = c("a,b", "line1\nline2", rep("plain", 8)), stringsAsFactors = FALSE)
write.table(obs, file.path(td, "observation.tsv"), sep = "\t", row.names = FALSE, qmethod = "double")
con <- DBI::dbConnect(RSQLite::SQLite(), file.path(td, "t.sqlite"))
DBI::dbWriteTable(con, "person", person, overwrite = TRUE); DBI::dbDisconnect(con)

check <- function(cond, msg) { if (!isTRUE(cond)) stop("FAILED: ", msg); cat("ok  ", msg, "\n") }

for (reader in c("base", if (requireNamespace("readr", quietly = TRUE)) "readr")) {
  out <- file.path(td, paste0("csv_", reader, ".xlsx"))
  r <- run_scan(csv_source(file.path(td, "person.csv"), reader = reader), out,
                params = scan_parameters(sample_size = 1000, calculate_numeric_stats = TRUE, seed = 1), verbose = FALSE)
  sheets <- openxlsx::getSheetNames(out)
  check(identical(sheets, c("Field Overview", "Table Overview", "person.csv", "_")), paste(reader, "sheet names"))
  fo <- openxlsx::read.xlsx(out, "Field Overview", sep.names = " ")
  check(identical(names(fo)[1:10], c("Table", "Field", "Description", "Type", "Max length", "N rows",
                                     "N rows checked", "Fraction empty", "N unique values", "Fraction unique")),
        paste(reader, "field overview headers"))
  check(identical(fo$Type, c("INT", "VARCHAR", "DATE", "REAL", "TEXT")), paste(reader, "inferred types"))
  check(all(fo$`N rows` == 1500) && all(fo$`N rows checked` == 1000), paste(reader, "row counts"))
  check(abs(fo$`Fraction unique`[1] - 1) < 1e-9, paste(reader, "fraction unique (person_id, all distinct)"))
  check(abs(fo$`Fraction empty`[2] - mean(person$gender[1:1000] == "")) < 1e-9, paste(reader, "fraction empty"))
  check(grepl("^\\d{4}-\\d{2}-\\d{2}$", fo$Min[3]), paste(reader, "date minimum as ISO date"))
  vals <- openxlsx::read.xlsx(out, "person.csv", colNames = FALSE)
  check(identical(unname(unlist(vals[1, ])), c("person_id", "Frequency", "gender", "Frequency", "birth_date", "Frequency",
                                       "weight", "Frequency", "notes", "Word count")), paste(reader, "value sheet header"))
  check(vals[2, 1] == "List truncated..." && is.na(vals[2, 2]), paste(reader, "unique ids truncated"))
  check(vals[2, 3] %in% c("M", "F") && as.numeric(vals[2, 4]) == max(table(person$gender[1:1000])), paste(reader, "top gender frequency"))
  meta <- openxlsx::read.xlsx(out, "_")
  check(identical(meta$Key[1:3], c("Version", "Scan started at ", "Scan finished at")), paste(reader, "metadata keys"))
}

out <- file.path(td, "tsv.xlsx")
run_scan(csv_source(file.path(td, "observation.tsv"), delimiter = "\t", sampling = "random", reader = "base"), out,
         params = scan_parameters(sample_size = 5, min_cell_count = 1), verbose = FALSE)
vals <- openxlsx::read.xlsx(out, "observation.tsv", colNames = FALSE)
check(sum(!is.na(vals[-1, 1])) == 5, "random sampling delivered 5 rows")
to <- openxlsx::read.xlsx(out, "Table Overview", sep.names = " ")
check(to$`N rows` == 10 && to$`N rows checked` == 5, "table overview counts with random sampling")

out <- file.path(td, "sqlite.xlsx")
con <- DBI::dbConnect(RSQLite::SQLite(), file.path(td, "t.sqlite"))
run_scan(dbi_source(con, dialect = "sqlite", close_on_finish = TRUE), out,
         params = scan_parameters(sample_size = 500), verbose = FALSE)
fo <- openxlsx::read.xlsx(out, "Field Overview", sep.names = " ")
check(identical(fo$Type, c("integer", "text", "text", "real", "text")), "database types taken from catalog")
check(all(fo$`N rows` == 1500) && all(fo$`N rows checked` == 500), "database sampling counts")
check(!DBI::dbIsValid(con), "connection closed on finish")

## ---- WhiteRabbit's DBRowIterator does value.replace(" 00:00:00", ""), a
## literal, type-agnostic strip (not date-aware) applied to every database
## value -- only when that exact substring is present. ----
out <- file.path(td, "midnight_marker.xlsx")
mcon <- DBI::dbConnect(RSQLite::SQLite(), file.path(td, "midnight.sqlite"))
DBI::dbWriteTable(mcon, "t", data.frame(
  ts = c("2020-01-15 00:00:00", "2020-02-20 00:00:00", "2020-03-01 14:30:00"),
  stringsAsFactors = FALSE), overwrite = TRUE)
run_scan(dbi_source(mcon, dialect = "sqlite", close_on_finish = TRUE), out,
         params = scan_parameters(min_cell_count = 1), verbose = FALSE)
vals <- openxlsx::read.xlsx(out, "t", colNames = FALSE)
check(setequal(vals[-1, 1], c("2020-01-15", "2020-02-20", "2020-03-01 14:30:00")),
      "midnight marker stripped only where present, rest of timestamp left alone")

out <- file.path(td, "structure.xlsx")
run_scan(csv_source(file.path(td, "person.csv")), out, params = scan_parameters(scan_values = FALSE), verbose = FALSE)
check(identical(openxlsx::getSheetNames(out), c("Field Overview", "Table Overview", "_")), "structure-only scan has no value sheets")

## ---- a table with columns but zero rows must not abort the scan ----
out <- file.path(td, "empty_table.xlsx")
econ <- DBI::dbConnect(RSQLite::SQLite(), file.path(td, "empty.sqlite"))
DBI::dbExecute(econ, "CREATE TABLE empty_table (a TEXT, b INTEGER)")
run_scan(dbi_source(econ, dialect = "sqlite", close_on_finish = TRUE), out,
         params = scan_parameters(), verbose = FALSE)
fo <- openxlsx::read.xlsx(out, "Field Overview", sep.names = " ")
check(nrow(fo) == 2 && all(fo$`N rows` == 0) && all(fo$`N unique values` == 0), "zero-row table scans without error")

## ---- when every table in a run contributes zero fields, run_scan() must not crash ----
out <- file.path(td, "all_fail.xlsx")
empty_dir <- file.path(td, "all_empty")
dir.create(empty_dir)
file.create(file.path(empty_dir, "empty1.txt"))
file.create(file.path(empty_dir, "empty2.txt"))
status <- tryCatch({
  run_scan(csv_source(empty_dir), out, params = scan_parameters(), verbose = FALSE)
  "ok"
}, error = function(e) e)
check(identical(status, "ok"), "a run where every table contributes zero fields does not raise an uncaught error")

## ---- a byte that is invalid under the declared encoding must not crash or
## silently truncate the read (R connections opened with a declared encoding
## stop reading at the first undecodable byte) ----
for (reader in c("base", if (requireNamespace("readr", quietly = TRUE)) "readr")) {
  bad_dir <- file.path(td, paste0("bad_encoding_", reader))
  dir.create(bad_dir)
  bcon <- file(file.path(bad_dir, "bad.txt"), open = "wb")
  writeBin(charToRaw("id;val\n"), bcon)
  for (i in 1:20) writeBin(charToRaw(sprintf("%d;ok_%d\n", i, i)), bcon)
  writeBin(c(charToRaw("21;bad_"), as.raw(0x81), charToRaw("_row\n")), bcon)  # 0x81 is undefined in windows-1252
  for (i in 22:40) writeBin(charToRaw(sprintf("%d;ok_%d\n", i, i)), bcon)
  close(bcon)
  out <- file.path(td, paste0("bad_byte_", reader, ".xlsx"))
  run_scan(csv_source(bad_dir, delimiter = ";", encoding = "windows-1252", reader = reader), out,
           params = scan_parameters(sample_size = -1), verbose = FALSE)
  fo <- openxlsx::read.xlsx(out, "Field Overview", sep.names = " ")
  check(all(fo$`N rows` == 40), paste(reader, "a single invalid byte does not truncate the rest of the file"))
}

## ---- csv_source() rejects an unknown encoding name immediately, not deep in a scan ----
err <- tryCatch({ csv_source(td, encoding = "latin-1"); "no error" },
                error = function(e) conditionMessage(e))
check(grepl("Invalid 'encoding'", err), "an invalid encoding name is rejected by csv_source() itself")

## ---- DuckDB: no server needed, runs whenever the 'duckdb' package is installed ----
if (requireNamespace("duckdb", quietly = TRUE)) {
  dpath <- file.path(td, "t.duckdb")
  dcon <- DBI::dbConnect(duckdb::duckdb(), dbdir = dpath)
  DBI::dbWriteTable(dcon, "person", person)
  DBI::dbDisconnect(dcon, shutdown = TRUE)
  for (meth in c("tablesample", "random", "top")) {
    out <- file.path(td, paste0("duckdb_", meth, ".xlsx"))
    src <- duckdb_source(dpath, sampling_method = meth)
    check(identical(src$schema, "main"), paste("duckdb (", meth, ") default schema"))
    run_scan(src, out, params = scan_parameters(sample_size = 500), verbose = FALSE)
    fo <- openxlsx::read.xlsx(out, "Field Overview", sep.names = " ")
    check(all(fo$`N rows` == n) && all(fo$`N rows checked` == 500), paste("duckdb (", meth, ") sampling counts"))
  }
} else {
  cat("skip  duckdb tests (package 'duckdb' not installed)\n")
}

## ---- PostgreSQL / MySQL: opt-in, point these env vars at a disposable test
## server to exercise them (never run against a server holding real data):
##   RWR_TEST_PG_HOST, RWR_TEST_PG_PORT, RWR_TEST_PG_DB, RWR_TEST_PG_USER, RWR_TEST_PG_PASSWORD
##   RWR_TEST_MYSQL_HOST, RWR_TEST_MYSQL_PORT, RWR_TEST_MYSQL_DB, RWR_TEST_MYSQL_USER, RWR_TEST_MYSQL_PASSWORD
if (nzchar(Sys.getenv("RWR_TEST_PG_HOST")) && requireNamespace("RPostgres", quietly = TRUE)) {
  pcon <- DBI::dbConnect(RPostgres::Postgres(), host = Sys.getenv("RWR_TEST_PG_HOST"),
                         port = as.integer(Sys.getenv("RWR_TEST_PG_PORT", "5432")),
                         dbname = Sys.getenv("RWR_TEST_PG_DB"), user = Sys.getenv("RWR_TEST_PG_USER"),
                         password = Sys.getenv("RWR_TEST_PG_PASSWORD"))
  DBI::dbWriteTable(pcon, "person", person, overwrite = TRUE)
  DBI::dbDisconnect(pcon)
  for (meth in c("tablesample", "random", "top")) {
    out <- file.path(td, paste0("pg_", meth, ".xlsx"))
    src <- postgresql_source(host = Sys.getenv("RWR_TEST_PG_HOST"),
                             port = as.integer(Sys.getenv("RWR_TEST_PG_PORT", "5432")),
                             dbname = Sys.getenv("RWR_TEST_PG_DB"), user = Sys.getenv("RWR_TEST_PG_USER"),
                             password = Sys.getenv("RWR_TEST_PG_PASSWORD"), sampling_method = meth)
    run_scan(src, out, params = scan_parameters(sample_size = 500), tables = "person", verbose = FALSE)
    fo <- openxlsx::read.xlsx(out, "Field Overview", sep.names = " ")
    check(all(fo$`N rows` == n) && all(fo$`N rows checked` == 500), paste("postgresql (", meth, ") sampling counts"))
  }
} else {
  cat("skip  postgresql tests (set RWR_TEST_PG_HOST to run against a test server)\n")
}
if (nzchar(Sys.getenv("RWR_TEST_MYSQL_HOST")) && requireNamespace("RMariaDB", quietly = TRUE)) {
  mcon <- DBI::dbConnect(RMariaDB::MariaDB(), host = Sys.getenv("RWR_TEST_MYSQL_HOST"),
                         port = as.integer(Sys.getenv("RWR_TEST_MYSQL_PORT", "3306")),
                         dbname = Sys.getenv("RWR_TEST_MYSQL_DB"), username = Sys.getenv("RWR_TEST_MYSQL_USER"),
                         password = Sys.getenv("RWR_TEST_MYSQL_PASSWORD"))
  DBI::dbWriteTable(mcon, "person", person, overwrite = TRUE)
  DBI::dbDisconnect(mcon)
  for (meth in c("random", "top")) {
    out <- file.path(td, paste0("mysql_", meth, ".xlsx"))
    src <- mysql_source(host = Sys.getenv("RWR_TEST_MYSQL_HOST"),
                        port = as.integer(Sys.getenv("RWR_TEST_MYSQL_PORT", "3306")),
                        dbname = Sys.getenv("RWR_TEST_MYSQL_DB"), user = Sys.getenv("RWR_TEST_MYSQL_USER"),
                        password = Sys.getenv("RWR_TEST_MYSQL_PASSWORD"), sampling_method = meth)
    run_scan(src, out, params = scan_parameters(sample_size = 500), tables = "person", verbose = FALSE)
    fo <- openxlsx::read.xlsx(out, "Field Overview", sep.names = " ")
    check(all(fo$`N rows` == n) && all(fo$`N rows checked` == 500), paste("mysql (", meth, ") sampling counts"))
  }
} else {
  cat("skip  mysql tests (set RWR_TEST_MYSQL_HOST to run against a test server)\n")
}

cat("\nAll tests passed. Reports in", td, "\n")
