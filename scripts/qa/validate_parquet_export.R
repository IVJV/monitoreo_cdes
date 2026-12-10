# ==============================================================================
# Parquet export QA — run against an unchanged database during this test
# ==============================================================================
source("R/C04_persistencia_resultados.R")
source("R/exports/export_parquet.R")

validate_export <- function() {
  stopifnot(identical(formals(export_parquet)$output_dir, "output/publications/parquet"))
  cat("PASS: Productive publication path\n")
  root <- tempfile("parquet_qa_")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  output_dir <- file.path(root, "parquet")

  reference <- read_parquet_source()
  validate_parquet_records(reference)
  cat("PASS: PostgreSQL snapshot and record integrity\n")

  first <- export_parquet(output_dir)
  stopifnot(nrow(first) == 2L, all(file.exists(first$file)))
  verify_parquet_files(reference, output_dir)
  cat("PASS: Parquet schema and exact readback\n")

  second <- export_parquet(output_dir)
  stopifnot(identical(first, second), length(list.files(output_dir)) == 2L)
  verify_parquet_files(reference, output_dir)
  cat("PASS: repeated export does not duplicate records\n")

  stopifnot(identical(reference, read_parquet_source()))
  cat("PASS: PostgreSQL results unchanged\n")
  print(second[c("table", "records")], row.names = FALSE)
  cat("PARQUET EXPORT QA: ALL CHECKS PASSED\n")
}

validate_export()
