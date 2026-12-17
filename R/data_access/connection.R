# ==============================================================================
# Shared PostgreSQL connection for production, exports and application access
# ==============================================================================

# One connection configuration for production and integration QA.
connect_stage_c_postgresql <- function() {
  vars <- c("PGHOST", "PGPORT", "PGDATABASE", "PGUSER", "PGPASSWORD",
            "PGSSLMODE", "PGCHANNELBINDING")
  if (!all(nzchar(Sys.getenv(vars))) ||
      !identical(Sys.getenv("PGDATABASE"), "monitoreo_cdes") ||
      !identical(Sys.getenv("PGSSLMODE"), "require") ||
      !identical(Sys.getenv("PGCHANNELBINDING"), "require"))
    stop("Configuración PostgreSQL incompleta o incompatible con monitoreo_cdes.")

  DBI::dbConnect(RPostgres::Postgres(),
                 dbname = Sys.getenv("PGDATABASE"), connect_timeout = 15)
}
