# Scan a MySQL or MariaDB database.
#
# Prerequisites: install.packages(c("DBI", "RMariaDB", "openxlsx"))
library(RWhiteRabbit)

source <- mysql_source(
  host = "127.0.0.1",    # use the IP, not "localhost" -- see ?mysql_source
  port = 3306, dbname = "cdm",
  user = "reader", password = Sys.getenv("MYSQL_PWD"),
  sampling_method = "random"   # MySQL has no TABLESAMPLE; "top" is faster but not random
)
result <- run_scan(source, "ScanReport.xlsx", params = scan_parameters(sample_size = 100000))
print(result)
