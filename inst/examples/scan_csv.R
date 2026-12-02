# Scan a folder of delimited text files.
library(RWhiteRabbit)          # or: source("path/to/RWhiteRabbit/load_all.R")

source <- csv_source(
  path      = "C:/data/extract",       # directory, or a character vector of files
  delimiter = ",",                     # "\t" for tab separated, ";" for semicolon
  pattern   = "\\.csv$",
  encoding  = "UTF-8",
  sampling  = "top"                    # "top" = first N rows like WhiteRabbit; "random" = reservoir sample
)

result <- run_scan(source, "ScanReport.xlsx",
                   params = scan_parameters(sample_size = 100000, min_cell_count = 5))
print(result)
