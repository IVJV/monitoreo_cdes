# ==============================================================================
# Complementary Parquet export of approved PostgreSQL results
# ==============================================================================
# PostgreSQL remains the authoritative source; no statistical recalculation.

source("R/data_access/approved_results.R")

# Preserve the existing Parquet entry points for its runner and QA.
read_parquet_source <- read_approved_results
validate_parquet_records <- validate_approved_results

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

export_parquet <- function(output_dir = "output/publications/parquet") {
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
