# Any database with a DBI driver works through dbi_source(), which picks the
# SQL for listing tables, counting rows and sampling via its `dialect`.
#
# Dedicated connector functions (handle driver loading and connection details)
# exist for the common cases -- see the other example scripts:
#   sql_server_source()   scan_sql_server.R
#   postgresql_source()   scan_postgresql.R   (dialect also covers "redshift")
#   mysql_source()        scan_mysql.R
#   oracle_source()       scan_oracle.R
#   duckdb_source()       scan_duckdb.R
#
# This file covers the rest: an existing connection you built yourself, and the
# platforms that only have a dialect (no dedicated connector, and no local
# instance was available to test them against -- SQL verified against
# WhiteRabbit's own source, not against a live server).
library(RWhiteRabbit)

# SQL Server via an existing odbc connection (e.g. a DSN managed by IT)
con <- DBI::dbConnect(odbc::odbc(), dsn = "SourceDSN", bigint = "character")
run_scan(dbi_source(con, schema = "dbo", dialect = "sql_server"), "ScanReport_mssql.xlsx")

# SQLite
con <- DBI::dbConnect(RSQLite::SQLite(), "local.sqlite")
run_scan(dbi_source(con, dialect = "sqlite", close_on_finish = TRUE), "ScanReport_sqlite.xlsx")

# Azure Synapse / Parallel Data Warehouse: same dialect family as SQL Server
con <- DBI::dbConnect(odbc::odbc(), driver = "ODBC Driver 18 for SQL Server",
                      server = "mysynapse.sql.azuresynapse.net", database = "cdm",
                      uid = "reader", pwd = Sys.getenv("PDW_PWD"))
run_scan(dbi_source(con, schema = "dbo", dialect = "pdw", close_on_finish = TRUE),
         "ScanReport_pdw.xlsx")

# Microsoft Access (Windows only; needs the Access Database Engine driver)
con <- DBI::dbConnect(odbc::odbc(),
                      .connection_string = "Driver={Microsoft Access Driver (*.mdb, *.accdb)};DBQ=C:/data/source.accdb;")
run_scan(dbi_source(con, dialect = "ms_access", close_on_finish = TRUE), "ScanReport_access.xlsx")

# Teradata (needs the proprietary Teradata ODBC driver, not on CRAN)
con <- DBI::dbConnect(odbc::odbc(), driver = "Teradata", DBCName = "my-teradata-host",
                      uid = "reader", pwd = Sys.getenv("TD_PWD"))
run_scan(dbi_source(con, schema = "MyDatabase", dialect = "teradata", close_on_finish = TRUE),
         "ScanReport_teradata.xlsx")

# BigQuery (package 'bigrquery'; project.dataset.table addressing, needs a
# billed GCP project)
con <- DBI::dbConnect(bigrquery::bigquery(), project = "my-gcp-project", dataset = "cdm")
run_scan(dbi_source(con, schema = "my-gcp-project.cdm", dialect = "bigquery", close_on_finish = TRUE),
         "ScanReport_bigquery.xlsx")

# Anything else: dialect = "generic" uses DBI::dbListTables() for the table
# list and plain SELECT * for sampling (rows are capped client-side, so this
# always works but reads more than it needs to on a huge table).
con <- DBI::dbConnect(someDriver::someDriver(), ...)
run_scan(dbi_source(con, dialect = "generic", close_on_finish = TRUE), "ScanReport_other.xlsx")
