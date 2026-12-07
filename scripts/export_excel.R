# ==============================================================================
# Productive consolidated Excel export — run from the project root
# ==============================================================================
source("R/C04_persistencia_resultados.R")
source("R/approved_results.R")
source("R/export_excel.R")

print(export_excel(), row.names = FALSE)
cat("PASS: PostgreSQL results exported and verified in Excel\n")
