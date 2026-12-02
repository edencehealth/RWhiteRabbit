# Scan a PostgreSQL (or Redshift) schema.
#
# Prerequisites: install.packages(c("DBI", "RPostgres", "openxlsx"))
library(RWhiteRabbit)

source <- postgresql_source(
  host = "localhost", port = 5432, dbname = "cdm", schema = "public",
  user = "reader", password = Sys.getenv("PGPASSWORD"),   # or NULL to use ~/.pgpass
  sampling_method = "tablesample"   # "random" for a slower but truly random sample
)
result <- run_scan(source, "ScanReport.xlsx", params = scan_parameters(sample_size = 100000))
print(result)

# Redshift: same driver, a different dialect (no TABLESAMPLE support there)
con <- DBI::dbConnect(RPostgres::Postgres(), host = "my-cluster.redshift.amazonaws.com",
                      port = 5439, dbname = "cdm", user = "reader", password = Sys.getenv("PGPASSWORD"))
run_scan(dbi_source(con, schema = "public", dialect = "redshift", sampling_method = "random",
                    close_on_finish = TRUE),
         "ScanReport_redshift.xlsx")
