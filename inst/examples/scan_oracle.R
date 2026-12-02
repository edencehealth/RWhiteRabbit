# Scan an Oracle schema through ODBC.
#
# Prerequisites: install.packages(c("DBI", "odbc", "openxlsx")), plus an Oracle
# ODBC driver installed on the machine (e.g. Oracle Instant Client's driver).
# List installed drivers with odbc::odbcListDrivers().
#
# NOTE: this connector has not been exercised against a live Oracle instance;
# the SQL mirrors WhiteRabbit's own (ALL_TAB_COLUMNS, SAMPLE()). Verify the
# connection with a trivial query before scanning a large schema.
library(RWhiteRabbit)

source <- oracle_source(
  host = "oracle.example.org", port = 1521, service_name = "ORCLPDB1",
  schema = "CDM_OWNER",                 # usually the owning user, upper case
  user = "reader", password = Sys.getenv("ORA_PWD"),
  driver = "Oracle in instantclient_19_8"
)
result <- run_scan(source, "ScanReport.xlsx", params = scan_parameters(sample_size = 100000))
print(result)
