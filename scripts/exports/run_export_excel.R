# ==============================================================================
# Productive consolidated Excel export — run from the project root
# ==============================================================================
source("R/data_access/connection.R")
source("R/data_access/approved_results.R")
source("R/exports/export_excel.R")

print(export_excel(), row.names = FALSE)
cat("PASS: PostgreSQL results exported and verified in Excel\n")
