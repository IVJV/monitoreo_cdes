# ==============================================================================
# Productive RAP runner — one ENEMDU period, no reporting or QA side effects
# ==============================================================================
# Run from the project root:
# Rscript scripts/run_rap.R data/raw/ENEMDU_YYYY_MM.sav

rap_main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 1L)
    stop("Uso: Rscript scripts/run_rap.R data/raw/ENEMDU_YYYY_MM.sav")

  source("scripts/load_rap.R")
  source("R/data_access/connection.R")
  source("R/C04_persistencia_resultados.R")

  # Reuse the existing A01–C04 computation and its independent verification.
  # The persistence function opens a connection only after approval.
  context <- build_report_context(args[[1L]])
  persisted <- persist_stage_c_results(context)
  print(persisted)
  cat("PASS: RAP — approved results persisted in PostgreSQL\n")
  invisible(persisted)
}

rap_main()
