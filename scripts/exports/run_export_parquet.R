# ==============================================================================
# Productive Parquet export — run from the project root
# ==============================================================================
source("R/data_access/connection.R")
source("R/exports/export_parquet.R")

print(export_parquet(), row.names = FALSE)
cat("PASS: PostgreSQL results exported and verified in Parquet\n")
