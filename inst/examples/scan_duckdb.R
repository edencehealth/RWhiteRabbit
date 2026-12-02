# Scan a DuckDB file. DuckDB is not one of WhiteRabbit's supported platforms,
# but it is a convenient embedded engine for an all-R workflow: no server, no
# Java, and a native reservoir-sampling clause that WhiteRabbit itself lacks.
#
# Prerequisites: install.packages(c("DBI", "duckdb", "openxlsx"))
library(RWhiteRabbit)

source <- duckdb_source("C:/data/cdm.duckdb", read_only = TRUE)
result <- run_scan(source, "ScanReport.xlsx", params = scan_parameters(sample_size = 100000))
print(result)

# DuckDB can also query CSV/Parquet files directly and scan the result, which
# is often faster than RWhiteRabbit's own CSV reader for very large files:
#   con <- DBI::dbConnect(duckdb::duckdb())
#   DBI::dbExecute(con, "CREATE VIEW person AS SELECT * FROM read_csv_auto('C:/data/person.csv')")
#   run_scan(dbi_source(con, schema = "main", dialect = "duckdb", close_on_finish = TRUE),
#            "ScanReport.xlsx")
