# ==============================================================================
# Complementary Parquet export of approved PostgreSQL results
# ==============================================================================
# PostgreSQL remains the authoritative source; no statistical recalculation.

read_parquet_source <- function() {
  con <- connect_stage_c_postgresql()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, paste(
      "SET TRANSACTION ISOLATION LEVEL REPEATABLE READ, READ ONLY"
    ))
    list(
      indicators = DBI::dbGetQuery(con, paste(
        "SELECT indicator_code, indicator_label, indicator_order",
        "FROM monitoreo_cdes.indicators ORDER BY indicator_order"
      )),
      distribution_concentration_ingpc = DBI::dbGetQuery(con, paste(
        "SELECT period_code, indicator_code, decile, measure, value",
        "FROM monitoreo_cdes.distribution_concentration_ingpc",
        "ORDER BY period_code, indicator_code COLLATE \"C\", decile, measure COLLATE \"C\""
      ))
    )
  })
}

validate_parquet_records <- function(records) {
  indicators <- records$indicators
  results <- records$distribution_concentration_ingpc
  stopifnot(
    identical(names(indicators), c("indicator_code", "indicator_label", "indicator_order")),
    identical(names(results), c("period_code", "indicator_code", "decile", "measure", "value")),
    nrow(indicators) > 0L, nrow(results) > 0L,
    !anyNA(indicators), !anyNA(results),
    is.character(indicators$indicator_code),
    is.character(indicators$indicator_label),
    is.integer(indicators$indicator_order),
    is.character(results$period_code),
    is.character(results$indicator_code),
    is.integer(results$decile), is.character(results$measure),
    is.double(results$value), all(is.finite(results$value)),
    !anyDuplicated(indicators$indicator_code),
    !anyDuplicated(indicators$indicator_order),
    !anyDuplicated(results[c("period_code", "indicator_code", "decile", "measure")]),
    all(results$indicator_code %in% indicators$indicator_code),
    all(grepl("^[0-9]{4}_(0[1-9]|1[0-2])$", results$period_code)),
    all(results$decile %in% 0:10),
    all(results$measure %in% c("Population", "Percentage", "Income_Millions", "Participation")),
    all(as.numeric(table(results$period_code)) == nrow(indicators) * 11L * 4L)
  )
  invisible(TRUE)
}

verify_parquet_files <- function(records, output_dir) {
  for (name in names(records)) {
    restored <- arrow::read_parquet(file.path(output_dir, paste0(name, ".parquet")))
    original <- records[[name]]
    if (!identical(names(restored), names(original)) ||
        nrow(restored) != nrow(original) ||
        !all(vapply(names(original), function(column) {
          identical(restored[[column]], original[[column]], num.eq = FALSE)
        }, logical(1)))) {
      stop("La lectura Parquet no coincide exactamente con PostgreSQL: ", name)
    }
  }
  invisible(TRUE)
}

export_parquet <- function(output_dir = "output/parquet") {
  records <- read_parquet_source()
  validate_parquet_records(records)
  parent <- dirname(output_dir)
  dir.create(parent, recursive = TRUE, showWarnings = FALSE)
  staging <- tempfile(".parquet_stage_", tmpdir = parent)
  if (!dir.create(staging)) stop("No se pudo crear el directorio temporal.")
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)

  # Validate both temporary files before replacing the previous export.
  for (name in names(records)) {
    arrow::write_parquet(records[[name]], file.path(staging, paste0(name, ".parquet")))
  }
  verify_parquet_files(records, staging)

  # Preserve the previous pair if a filesystem rename fails. The directory
  # is dedicated to this export; refuse to remove any unrelated files.
  backup <- NULL
  if (dir.exists(output_dir)) {
    expected <- paste0(names(records), ".parquet")
    existing <- list.files(output_dir, all.files = TRUE, no.. = TRUE)
    if (!all(existing %in% expected) || any(dir.exists(file.path(output_dir, existing))))
      stop("El directorio de exportación contiene archivos ajenos al procedimiento.")
    backup <- tempfile(".parquet_previous_", tmpdir = parent)
    if (!file.rename(output_dir, backup)) stop("No se pudo preservar la exportación anterior.")
  }
  if (!file.rename(staging, output_dir)) {
    if (!is.null(backup) && !file.rename(backup, output_dir))
      stop("No se pudo restaurar la exportación anterior. Se conserva en: ", backup)
    stop("No se pudo publicar la exportación Parquet.")
  }
  if (!is.null(backup)) unlink(backup, recursive = TRUE)

  invisible(data.frame(
    table = names(records),
    records = vapply(records, nrow, integer(1)),
    file = file.path(output_dir, paste0(names(records), ".parquet")),
    row.names = NULL
  ))
}
