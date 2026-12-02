# ==============================================================================
# Stage C04 — PostgreSQL persistence integration check (real ENEMDU input)
# Run from the project root: Rscript scripts/qa/validate_stage_c_persistence.R
# Writes the approved period once; repeats without overwriting or duplicating.
# ==============================================================================

main <- function() {
  files <- c(
    "validation_errors.R",
    "A01_ingesta_enemdu.R",
    "A02_identificadores_enemdu.R",
    "A03_tratamiento_ingpc.R",
    "A04_deciles_ingpc.R",
    "A05_diseno_muestral_enemdu.R",
    "A06_media_ingpc_por_decil_ajustada_por_diseno_muestral.R",
    "B01_validacion_exploracion_condactn.R",
    "B02_clasificacion_poblacion.R",
    "C01_recepcion_entrada.R",
    "C02_distribucion_poblacion_por_decil.R",
    "C03_concentracion_ingreso_por_decil.R",
    "C04_verificacion_tablas.R",
    "control_catalog.R",
    "report_context.R",
    "C04_persistencia_resultados.R"
  )
  invisible(lapply(file.path("R", files), source))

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

  vars <- c("PGHOST", "PGPORT", "PGDATABASE", "PGUSER", "PGPASSWORD",
            "PGSSLMODE", "PGCHANNELBINDING")
  stopifnot(all(nzchar(Sys.getenv(vars))),
            identical(Sys.getenv("PGDATABASE"), "monitoreo_cdes"),
            identical(Sys.getenv("PGSSLMODE"), "require"),
            identical(Sys.getenv("PGCHANNELBINDING"), "require"))
  con <- DBI::dbConnect(RPostgres::Postgres(),
                        dbname = Sys.getenv("PGDATABASE"), connect_timeout = 15)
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
