# ==============================================================================
# Reporting runner
# ==============================================================================
# Transitional development runner used until pipeline orchestration is migrated
# to targets. It builds one reporting context and passes it to the requested
# report(s) without moving processing logic into the QMD files.


# ==============================================================================
# 1. Read command-line arguments
# ==============================================================================
reporting_main <- function() {
args <- commandArgs(trailingOnly = TRUE)

if (length(args) < 1L || length(args) > 2L)
  stop(
    paste(
      "Uso:",
      "Rscript scripts/reporting/render_reports.R",
      "data/raw/ENEMDU_YYYY_MM.sav [technical|audit|both]"
    )
  )

input_file <- args[[1]]
report_set <- if (length(args) == 2L) args[[2]] else "technical"

report_config <- list(
  technical = list(
    input = "reporting/reporte_tecnico_resultados.qmd",
    profile = "technical"
  ),
  audit = list(
    input = "reporting/reporte_controles_internos.qmd",
    profile = "audit"
  )
)

if (!(report_set %in% c(names(report_config), "both")))
  stop(
    paste(
      "Tipo de reporte no disponible:",
      report_set,
      "— use technical, audit o both."
    )
  )

selected_reports <- if (identical(report_set, "both"))
  c("technical", "audit") else report_set


# ==============================================================================
# 2. Load current production and reporting-context dependencies
# ==============================================================================
source("scripts/load_rap.R")


# ==============================================================================
# 3. Build one reusable reporting context
# ==============================================================================
report_context <- build_report_context(input_file)

c04_rejected <- !isTRUE(report_context$stage_C04$stage_passed) ||
  !isTRUE(report_context$stage_C04$verification_approved)

if (c04_rejected) {
  # Render the rejection in RA, but never refresh RT.
  # A non-zero final exit status prevents the QA gate from reporting success.
  cat("C04 NO APROBADO: no se genera RT.\n")
  selected_reports <- "audit"
}

context_file <- tempfile(
  pattern = "report_context_",
  fileext = ".rds"
)

saveRDS(
  report_context,
  context_file
)

on.exit(
  unlink(context_file),
  add = TRUE
)


# ==============================================================================
# 4. Prepare transient Quarto parameters
# ==============================================================================
params_file <- tempfile(
  pattern = "report_params_",
  fileext = ".yml"
)

on.exit(
  unlink(params_file),
  add = TRUE
)

context_file_quarto <- normalizePath(
  context_file,
  winslash = "/",
  mustWork = TRUE
)

writeLines(
  c(
    paste0(
      'context_file: "',
      context_file_quarto,
      '"'
    ),
    paste0(
      'review_date: "',
      format(Sys.Date(), "%d/%m/%Y"),
      '"'
    )
  ),
  params_file
)


# ==============================================================================
# 5. Render requested report
# ==============================================================================
quarto_bin <- Sys.which("quarto")

if (!nzchar(quarto_bin))
  stop("No se encontró Quarto en PATH.")

for (selected_set in selected_reports) {
  selected_report <- report_config[[selected_set]]

  render_status <- system2(
    quarto_bin,
    args = c(
      "render",
      selected_report$input,
      "--profile",
      selected_report$profile,
      "--execute-params",
      params_file
    )
  )

  if (!identical(render_status, 0L))
    stop(
      paste(
        "Quarto finalizó con código de salida para",
        selected_set, ":", render_status
      )
    )
}

if (c04_rejected)
  stop("C04 no aprobado. Se generó el RA con el diagnóstico; RT bloqueado.")
}

reporting_main()
