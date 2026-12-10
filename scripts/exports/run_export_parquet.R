# ==============================================================================
# Productive Parquet export — run from the project root
# ==============================================================================
source("R/C04_persistencia_resultados.R")
source("R/exports/export_parquet.R")

print(export_parquet(), row.names = FALSE)
cat("PASS: PostgreSQL results exported and verified in Parquet\n")
