# ==============================================================================
# Stage C04 — PostgreSQL persistence integration check (real ENEMDU input)
# Run from the project root: Rscript scripts/qa/validate_stage_c_persistence.R
# Writes the approved period once; repeats without overwriting or duplicating.
# ==============================================================================

main <- function() {
  source("scripts/load_rap.R")
  source("R/data_access/connection.R")
  source("R/C04_persistencia_resultados.R")

  context <- build_report_context("data/raw/ENEMDU_2008_12.sav")
  stopifnot(isTRUE(context$stage_C04$verification_approved),
            isTRUE(context$stage_C04$stage_passed))

  # Negative checks must reject invalid input before any connection is used.
  rejected <- context
  rejected$stage_C04$verification_approved <- FALSE
  outcome <- tryCatch(persist_stage_c_results(rejected, NULL), error = identity)
  stopifnot(inherits(outcome, "error"),
            grepl("Persistencia no autorizada", conditionMessage(outcome), fixed = TRUE))
  cat("PASS: Persistence blocked without C04 approval\n")

  altered <- context
  altered$stage_C02$population_distribution_table_num$Population[1] <-
    altered$stage_C02$population_distribution_table_num$Population[1] + 1
  outcome <- tryCatch(persist_stage_c_results(altered, NULL), error = identity)
  stopifnot(inherits(outcome, "error"),
            grepl("no corresponden a los verificados en C04", conditionMessage(outcome), fixed = TRUE))
  cat("PASS: Values altered after verification are rejected\n")

  con <- connect_stage_c_postgresql()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  first <- persist_stage_c_results(context, con)
  print(first)
  stopifnot(first$indicators_verified == 16L, first$results_verified == 704L)
  cat("PASS: Transactional persistence and exact readback\n")

  repeated <- persist_stage_c_results(context, con)
  print(repeated)
  stopifnot(repeated$indicators_inserted == 0L, repeated$results_inserted == 0L,
            repeated$indicators_verified == 16L, repeated$results_verified == 704L)
  cat("PASS: Repeated persistence does not duplicate records\n")
  cat("STAGE C PERSISTENCE QA: ALL CHECKS PASSED\n")
}

main()
