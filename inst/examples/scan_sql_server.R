# Scan a SQL Server schema and write a WhiteRabbit-compatible scan report.
#
# Prerequisites: install.packages(c("DBI", "odbc", "openxlsx"))
# An ODBC driver for SQL Server must be present on the machine. On Windows the
# built-in "SQL Server" driver always exists; "ODBC Driver 17 for SQL Server" or
# "ODBC Driver 18 for SQL Server" are preferred when installed.
# List the drivers you have with:   odbc::odbcListDrivers()

library(RWhiteRabbit)          # or: source("path/to/RWhiteRabbit/load_all.R")

source <- sql_server_source(
  server   = "myserver\\myinstance",   # or "myserver,1433"
  database = "SourceDb",
  schema   = "dbo",
  user     = NULL,                     # NULL = Windows integrated authentication
  password = NULL,                     # or user = "sa", password = Sys.getenv("WR_PASSWORD")
  driver   = "ODBC Driver 17 for SQL Server",
  sampling_method = "tablesample"      # as WhiteRabbit; "random" = ORDER BY NEWID(), "top" = first rows
)

params <- scan_parameters(
  sample_size = 100000,                # rows per table; -1 = all rows
  min_cell_count = 5,                  # hide values seen fewer than 5 times
  max_values = 1000,                   # distinct values reported per field
  calculate_numeric_stats = FALSE
)

result <- run_scan(source, output_file = "ScanReport.xlsx", params = params)
print(result)

# Restrict to particular tables:
# run_scan(source, "ScanReport_person.xlsx", params, tables = c("person", "visit_occurrence"))
