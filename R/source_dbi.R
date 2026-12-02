# Database sources via DBI -----------------------------------------------------
#
# Dialects hold the platform specific SQL. Adding a platform = adding a dialect.

wr_dialects <- list(
  sql_server = list(
    db_type = "SQL_SERVER",
    quote = function(x) paste0("[", gsub("]", "]]", x, fixed = TRUE), "]"),
    list_tables = function(schema, include_views) sprintf(
      "SELECT TABLE_NAME FROM INFORMATION_SCHEMA.TABLES WHERE TABLE_SCHEMA = '%s' AND TABLE_TYPE IN (%s) ORDER BY TABLE_NAME",
      schema, if (include_views) "'BASE TABLE','VIEW'" else "'BASE TABLE'"),
    structure = function(schema, table) sprintf(
      "SELECT COLUMN_NAME, DATA_TYPE FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA = '%s' AND TABLE_NAME = '%s' ORDER BY ORDINAL_POSITION",
      schema, table),
    count = function(qt) sprintf("SELECT COUNT_BIG(*) AS n FROM %s", qt),
    sample = function(qt, n, row_count, method) {
      switch(method,
        tablesample = sprintf("SELECT TOP (%d) * FROM %s TABLESAMPLE (%d ROWS)", n, qt, n),
        random = sprintf("SELECT TOP (%d) * FROM %s ORDER BY NEWID()", n, qt),
        top = sprintf("SELECT TOP (%d) * FROM %s", n, qt))
    },
    all = function(qt) sprintf("SELECT * FROM %s", qt)
  ),
  postgresql = list(
    db_type = "POSTGRESQL",
    quote = function(x) paste0('"', gsub('"', '""', x, fixed = TRUE), '"'),
    list_tables = function(schema, include_views) sprintf(
      "SELECT table_name FROM information_schema.tables WHERE table_schema = '%s' AND table_type IN (%s) ORDER BY table_name",
      schema, if (include_views) "'BASE TABLE','VIEW'" else "'BASE TABLE'"),
    structure = function(schema, table) sprintf(
      "SELECT column_name, data_type FROM information_schema.columns WHERE table_schema = '%s' AND table_name = '%s' ORDER BY ordinal_position",
      schema, table),
    count = function(qt) sprintf("SELECT COUNT(*) AS n FROM %s", qt),
    sample = function(qt, n, row_count, method) {
      switch(method,
        tablesample = sprintf("SELECT * FROM %s TABLESAMPLE SYSTEM (%s) LIMIT %d", qt,
                              format(min(100, 100 * n / max(row_count, 1) * 1.5), digits = 6), n),
        random = sprintf("SELECT * FROM %s ORDER BY RANDOM() LIMIT %d", qt, n),
        top = sprintf("SELECT * FROM %s LIMIT %d", qt, n))
    },
    all = function(qt) sprintf("SELECT * FROM %s", qt)
  ),
  mysql = list(
    db_type = "MYSQL",
    quote = function(x) paste0("`", gsub("`", "``", x, fixed = TRUE), "`"),
    list_tables = function(schema, include_views) sprintf(
      "SELECT TABLE_NAME FROM INFORMATION_SCHEMA.TABLES WHERE TABLE_SCHEMA = '%s' AND TABLE_TYPE IN (%s) ORDER BY TABLE_NAME",
      schema, if (include_views) "'BASE TABLE','VIEW'" else "'BASE TABLE'"),
    structure = function(schema, table) sprintf(
      "SELECT COLUMN_NAME, DATA_TYPE FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_SCHEMA = '%s' AND TABLE_NAME = '%s' ORDER BY ORDINAL_POSITION",
      schema, table),
    count = function(qt) sprintf("SELECT COUNT(*) AS n FROM %s", qt),
    sample = function(qt, n, row_count, method) {
      switch(method,
        top = sprintf("SELECT * FROM %s LIMIT %d", qt, n),
        sprintf("SELECT * FROM %s ORDER BY RAND() LIMIT %d", qt, n))
    },
    all = function(qt) sprintf("SELECT * FROM %s", qt)
  ),
  oracle = list(
    db_type = "ORACLE",
    quote = function(x) paste0('"', x, '"'),
    list_tables = function(schema, include_views) sprintf(
      "SELECT TABLE_NAME FROM ALL_TABLES WHERE OWNER = '%s' %s ORDER BY TABLE_NAME", toupper(schema),
      if (include_views) sprintf("UNION ALL SELECT VIEW_NAME FROM ALL_VIEWS WHERE OWNER = '%s'", toupper(schema)) else ""),
    structure = function(schema, table) sprintf(
      "SELECT COLUMN_NAME, DATA_TYPE FROM ALL_TAB_COLUMNS WHERE OWNER = '%s' AND TABLE_NAME = '%s' ORDER BY COLUMN_ID",
      toupper(schema), table),
    count = function(qt) sprintf("SELECT COUNT(*) AS n FROM %s", qt),
    sample = function(qt, n, row_count, method) {
      if (method == "top") return(sprintf("SELECT * FROM %s WHERE ROWNUM <= %d", qt, n))
      pct <- if (!is.na(row_count) && row_count > 0) min(99.999, 100 * n / row_count * 1.2) else 10
      sprintf("SELECT * FROM %s SAMPLE(%s)", qt, format(pct, digits = 6))
    },
    all = function(qt) sprintf("SELECT * FROM %s", qt)
  ),
  sqlite = list(
    db_type = "SQLITE",
    quote = function(x) paste0('"', gsub('"', '""', x, fixed = TRUE), '"'),
    list_tables = function(schema, include_views) sprintf(
      "SELECT name FROM sqlite_master WHERE type IN (%s) AND name NOT LIKE 'sqlite_%%' ORDER BY name",
      if (include_views) "'table','view'" else "'table'"),
    structure = function(schema, table) sprintf("PRAGMA table_info(\"%s\")", gsub('"', '""', table)),
    count = function(qt) sprintf("SELECT COUNT(*) AS n FROM %s", qt),
    sample = function(qt, n, row_count, method) {
      switch(method,
        top = sprintf("SELECT * FROM %s LIMIT %d", qt, n),
        sprintf("SELECT * FROM %s ORDER BY RANDOM() LIMIT %d", qt, n))
    },
    all = function(qt) sprintf("SELECT * FROM %s", qt)
  )
)
wr_dialects$redshift <- modifyList(wr_dialects$postgresql, list(
  db_type = "REDSHIFT",
  sample = function(qt, n, row_count, method) {
    if (method == "top") sprintf("SELECT * FROM %s LIMIT %d", qt, n)
    else sprintf("SELECT * FROM %s ORDER BY RANDOM() LIMIT %d", qt, n)
  }))
wr_dialects$azure <- modifyList(wr_dialects$sql_server, list(db_type = "AZURE"))
wr_dialects$pdw <- modifyList(wr_dialects$sql_server, list(
  db_type = "PDW",
  sample = function(qt, n, row_count, method) {
    if (method == "top") sprintf("SELECT TOP %d * FROM %s", n, qt)
    else sprintf("SELECT TOP %d * FROM %s ORDER BY RAND()", n, qt)
  }))

# DuckDB is not one of WhiteRabbit's supported platforms, but it is an
# attractive all-R analytics engine (embedded, no server, CRAN package
# 'duckdb'), so it gets a dialect of its own. DuckDB has a native reservoir
# sampling clause, which is both exact and fast, so that is the default
# "tablesample"-equivalent method here.
wr_dialects$duckdb <- list(
  db_type = "DUCKDB",
  quote = function(x) paste0('"', gsub('"', '""', x, fixed = TRUE), '"'),
  list_tables = function(schema, include_views) sprintf(
    "SELECT table_name FROM information_schema.tables WHERE table_schema = '%s' AND table_type IN (%s) ORDER BY table_name",
    schema, if (include_views) "'BASE TABLE','VIEW'" else "'BASE TABLE'"),
  structure = function(schema, table) sprintf(
    "SELECT column_name, data_type FROM information_schema.columns WHERE table_schema = '%s' AND table_name = '%s' ORDER BY ordinal_position",
    schema, table),
  count = function(qt) sprintf("SELECT COUNT(*) AS n FROM %s", qt),
  sample = function(qt, n, row_count, method) {
    switch(method,
      tablesample = sprintf("SELECT * FROM %s USING SAMPLE %d ROWS (reservoir)", qt, n),
      random = sprintf("SELECT * FROM %s USING SAMPLE %d ROWS (reservoir)", qt, n),
      top = sprintf("SELECT * FROM %s LIMIT %d", qt, n))
  },
  all = function(qt) sprintf("SELECT * FROM %s", qt)
)

# Microsoft Access, via odbc + the Microsoft Access Database Engine driver.
# Windows only; the driver is not available on macOS/Linux, so this cannot be
# tested in this environment. SQL mirrors WhiteRabbit's DBConnection: TOP N for
# both the unrestricted and the sampled case (Access has no random-order TOP).
wr_dialects$ms_access <- list(
  db_type = "MS_ACCESS",
  quote = function(x) paste0("[", gsub("]", "]]", x, fixed = TRUE), "]"),
  list_tables = NULL,     # ODBC catalog functions, not a system table; use DBI::dbListTables()
  structure = NULL,       # falls back to fetching zero rows (dbColumnInfo)
  count = function(qt) sprintf("SELECT COUNT(*) AS n FROM %s", qt),
  sample = function(qt, n, row_count, method) sprintf("SELECT TOP %d * FROM %s", n, qt),
  all = function(qt) sprintf("SELECT * FROM %s", qt)
)

# Teradata, via odbc + the proprietary Teradata ODBC driver (no CRAN package
# provides it; it must be installed separately from Teradata). Not available to
# test in this environment. SQL mirrors WhiteRabbit's DBConnection.
wr_dialects$teradata <- list(
  db_type = "TERADATA",
  quote = function(x) paste0('"', x, '"'),
  list_tables = function(schema, include_views) sprintf(
    "SELECT TableName FROM dbc.tables WHERE DatabaseName = '%s' AND TableKind IN (%s) ORDER BY TableName",
    schema, if (include_views) "'T','V'" else "'T'"),
  structure = function(schema, table) sprintf(
    "SELECT ColumnName, ColumnType FROM dbc.columns WHERE DatabaseName = '%s' AND TableName = '%s' ORDER BY ColumnId",
    schema, table),
  count = function(qt) sprintf("SELECT COUNT(*) AS n FROM %s", qt),
  sample = function(qt, n, row_count, method) {
    if (method == "top") sprintf("SELECT TOP %d * FROM %s", n, qt)
    else sprintf("SELECT TOP %d * FROM %s ORDER BY RANDOM(1,1000000)", n, qt)
  },
  all = function(qt) sprintf("SELECT * FROM %s", qt)
)

# BigQuery, via the CRAN package 'bigrquery' (implements DBI). dataset = schema,
# project.dataset.table addressing. Needs a live GCP project with billing, so
# not testable in this environment. SQL mirrors WhiteRabbit's DBConnection
# (COUNT(*), ORDER BY RAND() LIMIT N; no TABLESAMPLE support there).
wr_dialects$bigquery <- list(
  db_type = "BIGQUERY",
  quote = function(x) paste0("`", gsub("`", "", x, fixed = TRUE), "`"),
  list_tables = function(schema, include_views) sprintf(
    "SELECT table_name FROM %s.INFORMATION_SCHEMA.TABLES ORDER BY table_name", schema),
  structure = function(schema, table) sprintf(
    "SELECT column_name AS COLUMN_NAME, data_type AS DATA_TYPE FROM %s.INFORMATION_SCHEMA.COLUMNS WHERE table_name = '%s'",
    schema, table),
  count = function(qt) sprintf("SELECT COUNT(*) AS n FROM %s", qt),
  sample = function(qt, n, row_count, method) {
    if (method == "top") sprintf("SELECT * FROM %s LIMIT %d", qt, n)
    else sprintf("SELECT * FROM %s ORDER BY RAND() LIMIT %d", qt, n)
  },
  all = function(qt) sprintf("SELECT * FROM %s", qt)
)

wr_dialects$generic <- list(
  db_type = "GENERIC",
  quote = function(x) DBI::dbQuoteIdentifier(DBI::ANSI(), x),
  list_tables = NULL,      # falls back to DBI::dbListTables()
  structure = NULL,        # falls back to fetching zero rows
  count = function(qt) sprintf("SELECT COUNT(*) AS n FROM %s", qt),
  sample = function(qt, n, row_count, method) sprintf("SELECT * FROM %s", qt),  # capped client-side
  all = function(qt) sprintf("SELECT * FROM %s", qt)
)

# Schemas that have a sensible, near-universal default, used when the caller
# (or a convenience *_source() function) does not supply one.
wr_default_schema <- list(sql_server = "dbo", azure = "dbo", pdw = "dbo",
                          postgresql = "public", redshift = "public", duckdb = "main")

wr_effective_schema <- function(source) {
  source$schema %||% wr_default_schema[[source$dialect]]
}

#' Create a source from an existing DBI connection
#'
#' @param con A `DBIConnection` (e.g. from `odbc::dbConnect()`, `RPostgres`, `RSQLite`).
#' @param schema Schema whose tables are scanned (SQL Server/Azure/PDW: "dbo";
#'   PostgreSQL/Redshift: "public"; DuckDB: "main" -- these four default
#'   automatically when left NULL. MySQL needs the database name, Oracle the
#'   schema/owner name, Teradata the database name, BigQuery the dataset name;
#'   these have no safe default and should be supplied explicitly).
#' @param dialect One of "sql_server", "azure", "pdw", "postgresql", "redshift",
#'   "mysql", "oracle", "sqlite", "duckdb", "ms_access", "teradata", "bigquery",
#'   "generic". Determines the SQL used for listing tables, counting rows and
#'   sampling. "ms_access", "teradata" and "bigquery" mirror WhiteRabbit's SQL
#'   but have not been exercised against a live instance of those platforms.
#' @param sampling_method How rows are sampled when a table has more rows than
#'   `sample_size`: "tablesample" (SQL Server TABLESAMPLE, as WhiteRabbit does;
#'   fast, page based, approximately random), "random" (ORDER BY NEWID()/RANDOM(),
#'   truly random but slow on large tables) or "top" (first N rows).
#' @param include_views Also scan views.
#' @param close_on_finish Close the connection when the scan finishes.
#' @param description Free text shown in messages.
#' @export
dbi_source <- function(con, schema = NULL, dialect = "generic",
                       sampling_method = c("tablesample", "random", "top"),
                       include_views = TRUE, close_on_finish = FALSE,
                       description = NULL) {
  stopifnot(inherits(con, "DBIConnection"))
  dialect <- match.arg(dialect, names(wr_dialects))
  sampling_method <- match.arg(sampling_method)
  structure(list(con = con, schema = schema, dialect = dialect,
                 dialect_def = wr_dialects[[dialect]],
                 sampling_method = sampling_method, include_views = include_views,
                 close_on_finish = close_on_finish,
                 source_type = "DATABASE", db_type = wr_dialects[[dialect]]$db_type,
                 description = description %||% paste0(dialect, " database",
                                                      if (!is.null(schema)) paste0(", schema ", schema))),
            class = c("wr_dbi_source", "wr_source"))
}

#' Create a PostgreSQL source
#'
#' Uses the `RPostgres` package (CRAN), the modern DBI-compliant PostgreSQL
#' driver (no system library beyond `libpq`, which the package bundles on
#' Windows/macOS binary installs).
#'
#' @param host,port,dbname,user,password Standard connection parameters.
#'   `password` left NULL falls back to `~/.pgpass` / the `PGPASSWORD`
#'   environment variable / `.pg_service.conf`, like `psql`.
#' @param schema Schema to scan, default "public".
#' @param sampling_method "tablesample" uses `TABLESAMPLE SYSTEM`, like
#'   WhiteRabbit (fast, page based, only approximately random -- small tables
#'   can come back empty, this package then falls back to the first N rows).
#'   "random" uses `ORDER BY RANDOM()` (truly random, slow on large tables).
#'   "top" takes the first N rows.
#' @param ... Further arguments passed to `RPostgres::dbConnect()`, e.g. `sslmode`.
#' @inheritParams dbi_source
#' @export
postgresql_source <- function(host = "localhost", port = 5432L, dbname, schema = "public",
                              user = NULL, password = NULL,
                              sampling_method = c("tablesample", "random", "top"),
                              include_views = TRUE, ...) {
  if (!requireNamespace("RPostgres", quietly = TRUE))
    stop("Package 'RPostgres' is required for PostgreSQL. Install it with install.packages('RPostgres').")
  sampling_method <- match.arg(sampling_method)
  args <- list(RPostgres::Postgres(), host = host, port = port, dbname = dbname, ...)
  if (!is.null(user)) args$user <- user
  if (!is.null(password)) args$password <- password
  con <- do.call(DBI::dbConnect, args)
  dbi_source(con, schema = schema, dialect = "postgresql", sampling_method = sampling_method,
             include_views = include_views, close_on_finish = TRUE,
             description = paste0("PostgreSQL ", host, "/", dbname, " schema ", schema))
}

#' Create a MySQL or MariaDB source
#'
#' Uses the `RMariaDB` package (CRAN), which is DBI-compliant and speaks both
#' MySQL's and MariaDB's wire protocol.
#'
#' @param host,port,dbname,user,password Standard connection parameters. Use
#'   "127.0.0.1" rather than "localhost" if connecting fails with a Unix socket
#'   error -- the MariaDB client library treats "localhost" as "use the local
#'   socket file", which does not exist when the server is, e.g., in a Docker
#'   container reached through a published port.
#' @param sampling_method MySQL/MariaDB has no TABLESAMPLE clause, so the choice
#'   is "random" (`ORDER BY RAND() LIMIT n`, slow on large tables) or "top"
#'   (first N rows, fast).
#' @param ... Further arguments passed to `RMariaDB::dbConnect()`, e.g. `ssl.ca`.
#' @inheritParams dbi_source
#' @export
mysql_source <- function(host = "localhost", port = 3306L, dbname,
                         user = NULL, password = NULL,
                         sampling_method = c("random", "top"),
                         include_views = TRUE, ...) {
  if (!requireNamespace("RMariaDB", quietly = TRUE))
    stop("Package 'RMariaDB' is required for MySQL/MariaDB. Install it with install.packages('RMariaDB').")
  sampling_method <- match.arg(sampling_method)
  args <- list(RMariaDB::MariaDB(), host = host, port = port, dbname = dbname, ...)
  if (!is.null(user)) args$username <- user
  if (!is.null(password)) args$password <- password
  con <- do.call(DBI::dbConnect, args)
  dbi_source(con, schema = dbname, dialect = "mysql", sampling_method = sampling_method,
             include_views = include_views, close_on_finish = TRUE,
             description = paste0("MySQL/MariaDB ", host, "/", dbname))
}

#' Create an Oracle source through ODBC
#'
#' Uses the `odbc` package (CRAN) with an Oracle ODBC driver installed on the
#' machine (e.g. Oracle Instant Client's driver, or a third-party one). This
#' path has not been exercised against a live Oracle instance; the SQL mirrors
#' WhiteRabbit's own Oracle queries (`ALL_TAB_COLUMNS`, `SAMPLE()`). An
#' alternative is the CRAN package `ROracle`, which needs the Oracle OCI headers
#' at install time and is not used here for that reason.
#'
#' @param host,port Database host and listener port (default 1521).
#' @param service_name Oracle service name (as in `host:port/service_name`).
#'   Use `dsn` instead for a `tnsnames.ora` alias or configured ODBC DSN.
#' @param schema Schema/owner whose tables are scanned (Oracle has no safe
#'   default; this is usually the same as `user` in uppercase).
#' @param user,password Credentials.
#' @param driver ODBC driver name as installed on the machine, e.g.
#'   "Oracle in instantclient_19_8".
#' @param dsn Optional ODBC data source name/TNS alias; when given, `host`/
#'   `port`/`service_name`/`driver` may be omitted.
#' @param sampling_method "tablesample" and "random" both use Oracle's
#'   `SAMPLE(pct)` clause (an approximate percentage sample, not exact-N);
#'   "top" uses `WHERE ROWNUM <= n`.
#' @param ... Further connection string key-value pairs passed to `odbc::dbConnect()`.
#' @inheritParams dbi_source
#' @export
oracle_source <- function(host = NULL, port = 1521L, service_name = NULL, schema,
                          user = NULL, password = NULL, driver = "Oracle in instantclient_19_8",
                          dsn = NULL, sampling_method = c("tablesample", "random", "top"),
                          include_views = TRUE, ...) {
  if (!requireNamespace("odbc", quietly = TRUE))
    stop("Package 'odbc' is required for Oracle. Install it with install.packages('odbc').")
  sampling_method <- match.arg(sampling_method)
  args <- list(odbc::odbc(), ...)
  if (!is.null(dsn)) {
    args$dsn <- dsn
  } else {
    args$driver <- driver
    args$DBQ <- sprintf("%s:%d/%s", host, port, service_name)
  }
  if (!is.null(user)) args$uid <- user
  if (!is.null(password)) args$pwd <- password
  con <- do.call(DBI::dbConnect, args)
  dbi_source(con, schema = schema, dialect = "oracle", sampling_method = sampling_method,
             include_views = include_views, close_on_finish = TRUE,
             description = paste0("Oracle ", host %||% dsn, "/", service_name %||% "", " schema ", schema))
}

#' Create a DuckDB source
#'
#' Uses the `duckdb` package (CRAN), an embedded analytical database -- no
#' server to install or connect to. Useful for scanning a `.duckdb` file, or
#' for staging CSV/Parquet files and scanning them with DuckDB's fast native
#' readers before converting to OMOP. Not one of WhiteRabbit's supported
#' platforms; added here because it fits an all-R, no-Java toolchain well.
#'
#' @param path Path to a DuckDB database file, or ":memory:" for a transient,
#'   in-memory database (only useful if you then create tables on `con` yourself
#'   before calling [run_scan()]).
#' @param schema Schema to scan, default "main".
#' @param sampling_method DuckDB has a native reservoir sample clause
#'   (`USING SAMPLE n ROWS (reservoir)`), which is both exact and fast; "random"
#'   is an alias for the same clause here. "top" takes the first N rows.
#' @param read_only Open the database file read-only (recommended when scanning
#'   a file also used elsewhere, e.g. by an ETL process).
#' @inheritParams dbi_source
#' @export
duckdb_source <- function(path, schema = "main",
                          sampling_method = c("tablesample", "random", "top"),
                          include_views = TRUE, read_only = TRUE) {
  if (!requireNamespace("duckdb", quietly = TRUE))
    stop("Package 'duckdb' is required for DuckDB. Install it with install.packages('duckdb').")
  sampling_method <- match.arg(sampling_method)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = path, read_only = read_only)
  dbi_source(con, schema = schema, dialect = "duckdb", sampling_method = sampling_method,
             include_views = include_views, close_on_finish = TRUE,
             description = paste0("DuckDB ", path))
}

#' Create a Microsoft SQL Server source through ODBC
#'
#' Uses the `odbc` package (CRAN). On Windows the "SQL Server" ODBC driver ships
#' with the operating system; the newer "ODBC Driver 17/18 for SQL Server" is
#' recommended when available.
#'
#' @param server Host name, optionally with instance or port ("host\\instance",
#'   "host,1433").
#' @param database Database name.
#' @param schema Schema to scan (default "dbo").
#' @param user,password Credentials for SQL authentication. Leave NULL to use
#'   Windows integrated authentication (`Trusted_Connection=yes`).
#' @param driver ODBC driver name as installed on the machine.
#' @param dsn Optional ODBC data source name; when given, `server`/`database`/
#'   `driver` may be omitted.
#' @param encrypt,trust_server_certificate Passed to the ODBC driver; the defaults
#'   work with driver 18 self-signed server certificates.
#' @param ... Further connection string key-value pairs passed to `odbc::dbConnect()`.
#' @inheritParams dbi_source
#' @export
sql_server_source <- function(server = NULL, database = NULL, schema = "dbo",
                              user = NULL, password = NULL,
                              driver = "ODBC Driver 17 for SQL Server", dsn = NULL,
                              encrypt = "yes", trust_server_certificate = "yes",
                              sampling_method = c("tablesample", "random", "top"),
                              include_views = TRUE, ...) {
  if (!requireNamespace("odbc", quietly = TRUE))
    stop("Package 'odbc' is required for SQL Server. Install it with install.packages('odbc').")
  sampling_method <- match.arg(sampling_method)
  args <- list(odbc::odbc(), bigint = "character", ...)
  if (!is.null(dsn)) {
    args$dsn <- dsn
    if (!is.null(database)) args$database <- database
  } else {
    args$driver <- driver
    args$server <- server
    args$database <- database
    args$Encrypt <- encrypt
    args$TrustServerCertificate <- trust_server_certificate
  }
  if (is.null(user)) {
    args$Trusted_Connection <- "yes"
  } else {
    args$uid <- user
    args$pwd <- password
  }
  con <- do.call(DBI::dbConnect, args)
  dbi_source(con, schema = schema, dialect = "sql_server",
             sampling_method = sampling_method, include_views = include_views,
             close_on_finish = TRUE,
             description = paste0("SQL Server ", server %||% dsn, "/", database %||% "", " schema ", schema))
}

dbi_qualified <- function(source, table) {
  q <- source$dialect_def$quote
  schema <- wr_effective_schema(source)
  if (is.null(schema) || !nzchar(schema)) q(table) else paste0(q(schema), ".", q(table))
}

#' @export
wr_list_tables.wr_dbi_source <- function(source) {
  d <- source$dialect_def
  schema <- wr_effective_schema(source)
  if (is.null(d$list_tables) || (is.null(schema) && source$dialect != "sqlite")) {
    tabs <- DBI::dbListTables(source$con)
    return(sort(tabs[!grepl("^sqlite_", tabs)]))
  }
  res <- DBI::dbGetQuery(source$con, d$list_tables(schema, source$include_views))
  sort(as.character(res[[1]]))
}

#' @export
wr_table_structure.wr_dbi_source <- function(source, table) {
  d <- source$dialect_def
  schema <- wr_effective_schema(source)
  if (source$dialect == "sqlite") {
    info <- DBI::dbGetQuery(source$con, d$structure(NULL, table))
    return(data.frame(field = info$name, type = tolower(info$type), stringsAsFactors = FALSE))
  }
  if (!is.null(d$structure) && !is.null(schema)) {
    res <- DBI::dbGetQuery(source$con, d$structure(schema, table))
    if (nrow(res) > 0)
      return(data.frame(field = as.character(res[[1]]), type = as.character(res[[2]]),
                        stringsAsFactors = FALSE))
  }
  # Fallback: ask the driver for column metadata on an empty result
  rs <- DBI::dbSendQuery(source$con, paste0("SELECT * FROM ", dbi_qualified(source, table), " WHERE 1 = 0"))
  on.exit(DBI::dbClearResult(rs))
  ci <- DBI::dbColumnInfo(rs)
  data.frame(field = ci$name, type = as.character(ci$type), stringsAsFactors = FALSE)
}

#' @export
wr_table_size.wr_dbi_source <- function(source, table) {
  sql <- source$dialect_def$count(dbi_qualified(source, table))
  res <- tryCatch(DBI::dbGetQuery(source$con, sql), error = function(e) NULL)
  if (is.null(res)) return(NA_real_)
  as.numeric(res[[1]][1])
}

#' @export
wr_close.wr_dbi_source <- function(source) {
  if (isTRUE(source$close_on_finish) && DBI::dbIsValid(source$con)) DBI::dbDisconnect(source$con)
  invisible(NULL)
}

dbi_stream <- function(con, sql, chunk_size, max_rows, callback) {
  rs <- DBI::dbSendQuery(con, sql)
  on.exit(DBI::dbClearResult(rs))
  delivered <- 0
  while (!DBI::dbHasCompleted(rs)) {
    n <- if (max_rows == -1) chunk_size else min(chunk_size, max_rows - delivered)
    if (n <= 0) break
    chunk <- DBI::dbFetch(rs, n = n)
    if (nrow(chunk) == 0) break
    callback(chunk)
    delivered <- delivered + nrow(chunk)
    if (max_rows != -1 && delivered >= max_rows) break
  }
  delivered
}

#' @export
wr_scan_table_rows.wr_dbi_source <- function(source, table, sample_size, chunk_size,
                                             callback, row_count = NA) {
  d <- source$dialect_def
  qt <- dbi_qualified(source, table)
  # Converted column by column, not via a single lapply(chunk, wr_as_character):
  # an R/database type wr_as_character() cannot handle should not lose every
  # other column in the table, just that one field's values.
  wrap <- function(chunk) {
    cols <- lapply(names(chunk), function(nm) {
      v <- tryCatch(wr_as_character(chunk[[nm]]), error = function(e) {
        warning("Could not read column '", nm, "' in table ", table, " (R class ",
                paste(class(chunk[[nm]]), collapse = "/"), "): ", conditionMessage(e),
                "; its values are reported as empty for this chunk.", call. = FALSE)
        rep(NA_character_, nrow(chunk))
      })
      # DBRowIterator.next() does this exact, type-agnostic String.replace() on
      # every getString() value -- not a date-aware truncation, just dropping
      # every literal midnight marker the string happens to contain.
      gsub(" 00:00:00", "", v, fixed = TRUE)
    })
    names(cols) <- names(chunk)
    callback(as.data.frame(cols, stringsAsFactors = FALSE, check.names = FALSE))
  }
  if (sample_size == -1 || (!is.na(row_count) && row_count <= sample_size)) {
    delivered <- dbi_stream(source$con, d$all(qt), chunk_size, sample_size, wrap)
    return(list(delivered = delivered, total = row_count))
  }
  sql <- d$sample(qt, sample_size, row_count, source$sampling_method)
  delivered <- tryCatch(
    dbi_stream(source$con, sql, chunk_size, sample_size, wrap),
    error = function(e) {
      if (source$sampling_method == "top") stop(e)
      # TABLESAMPLE is not allowed on views and some other objects; fall back to TOP n
      warning("Sampling query failed for ", table, " (", conditionMessage(e),
              "); falling back to the first ", sample_size, " rows.", call. = FALSE)
      dbi_stream(source$con, d$sample(qt, sample_size, row_count, "top"), chunk_size, sample_size, wrap)
    })
  list(delivered = delivered, total = row_count)
}
